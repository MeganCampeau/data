# Performance de BirdNET, 2021-2022 ----
# Compare trois methodes de detection : ecoute manuelle (reference), BirdNET brut et BirdNET
# verifie (detections BirdNET validees a l'ecoute), sur les enregistrements communs aux trois.
# Un enregistrement de 3 min est positif si au moins un clip de 3 s contient l'espece : VP, FP,
# VN, FN, precision et rappel sont donc calcules par enregistrement, et non par clip.
# PSCRUbase (modele de base) et PSCRUentraine (modele personnalise) sont evalues separement.
# Entrees : Donnees_detections_manuelles.xlsx, fichiers de sortie de BirdNET (.txt),
#           Donnees_fusionnees_BirdNET_2021_2022_meteo_Performance_BirdNET.xlsx
# Sortie  : birdnet_brut_extraction.RData (lecture des fichiers BirdNET : etape lente)

library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(tibble)
library(readxl)

setwd("C:/Users/megan/Desktop/Maitrise/Jeux_de_donnees")   # a adapter

# Parametres ----
cles    <- c("Site", "Year", "Month", "Day", "Time24H")   # identifie un enregistrement
especes <- c("ANAME", "DRVER", "LICLA", "LICAT", "LIPIP", "LISYL", "PSCRUbase", "PSCRUentraine")

# Anciens -> nouveaux noms de stations ("D-tres_loin" s'ecrit avec un trait de soulignement)
correspondance_stations <- tribble(
  ~Station_ancien,  ~Station_nouveau,
  "C-foret",        "A-loin",
  "C-lisiere",      "A-pres",
  "E-foret",        "B-loin",
  "E-lisiere",      "B-pres",
  "F-foret",        "C-loin",
  "F-lisiere",      "C-pres",
  "Francine-3",     "D-loin",
  "G-foret",        "E-loin",
  "G-lisiere",      "D-pres",
  "H-lisiere",      "E-pres",
  "J-foret",        "A-tres_loin",
  "J-lisiere",      "F-loin",
  "K-foret",        "B-tres_loin",
  "K-lisiere",      "G-loin",
  "L-foret",        "H-loin",
  "L-lisiere",      "I-loin",
  "M-foret",        "J-loin",
  "M-lisiere",      "F-pres",
  "N-lisiere",      "K-loin",
  "P-lisiere",      "L-loin",
  "Q-lisiere",      "M-loin",
  "W-lisiere",      "D-tres_loin",
  "X-foret",        "E-tres_loin",
  "Y-lisiere",      "F-tres_loin",
  "Z-lisiere",      "G-pres"
)

# Stations exclues des analyses (N-foret : milieu humide peu representatif)
sites_exclus <- c("N-foret", "C-tres_loin")

# Detections manuelles (reference) ----
manuel <- read_excel("Donnees_detections_manuelles.xlsx") %>%
  filter(Year %in% c(2021, 2022), !Site %in% sites_exclus) %>%
  left_join(correspondance_stations, by = c("Site" = "Station_ancien")) %>%
  mutate(Site = coalesce(Station_nouveau, Site),
         across(c(ANAME, DRVER, LICLA, LICAT, LIPIP, LISYL), ~ as.integer(.x > 0), .names = "Manual_{.col}"),
         Manual_PSCRUbase     = as.integer(PSCRU > 0),
         Manual_PSCRUentraine = Manual_PSCRUbase,
         Time24H = as.character(as.integer(Time24H))) %>%   # heures sans zero initial : "100", "1500", "2100"
  select(all_of(cles), RecordingQuality, starts_with("Manual_"))

# BirdNET brut : lecture des fichiers de sortie ----
# Motifs recherches dans les fichiers, par espece. PSCRU et LIPIP : modele personnalise.
motifs_base <- c(ANAME = "American\\s+Toad", DRVER = "Gray\\s+Treefrog", LICLA = "Green\\s+Frog",
                 LICAT = "American\\s+Bullfrog", LISYL = "Wood\\s+Frog", PSCRUbase = "Spring\\s+Peeper")
motifs_entraine <- c(LIPIP = "NorthernLeopardFrog|Northern\\s+Leopard\\s+Frog",
                     PSCRUentraine = "SpringPeeper")

extraire_station <- function(fichier) {
  dossiers <- strsplit(fichier, "/")[[1]]
  if ("Enregistrements_PikeRiver" %in% dossiers) {
    station <- dossiers[which(dossiers == "Enregistrements_PikeRiver") + 1]
  } else {
    station <- dossiers[which(dossiers == "oiseaux_anoures_2022") + 1]
    station <- str_replace(station, "\\s+2022.*$", "")
  }
  station %>%
    str_replace_all("ô", "o") %>% str_replace_all("è", "e") %>%
    str_replace_all("é", "e") %>% str_replace_all("ê", "e") %>%
    str_replace_all("\\s+", "-") %>% str_trim()
}

# Un fichier = un enregistrement de 3 min. Detection = 1 si un des motifs apparait dans le
# fichier ; fichier vide ou contenant "nocall" = aucune detection.
extraire_detections <- function(fichier, motifs) {
  contenu <- tryCatch(readLines(fichier, warn = FALSE), error = function(e) NULL)
  vide    <- is.null(contenu) || length(contenu) == 0 || any(str_detect(contenu, "nocall"))
  texte   <- paste(contenu, collapse = " ")
  detections <- map_int(motifs, ~ if (vide) 0L else as.integer(str_detect(texte, regex(.x, ignore_case = TRUE))))
  names(detections) <- paste0("BirdNET_Brut_", names(motifs))
  bind_cols(tibble(Filename = str_replace(basename(fichier), "\\.BirdNET\\.selection\\.table\\.txt$", ""),
                   Station_ancien = extraire_station(fichier)),
            as_tibble_row(detections))
}

# Une ligne par enregistrement, avec date et heure extraites du nom de fichier
lire_birdnet <- function(fichiers, motifs) {
  map_dfr(fichiers, extraire_detections, motifs = motifs, .progress = TRUE) %>%
    left_join(correspondance_stations, by = "Station_ancien") %>%
    mutate(Site    = coalesce(Station_nouveau, Station_ancien),
           Year    = as.integer(str_extract(Filename, "(?<=_)\\d{4}(?=\\d{4})")),
           Month   = as.integer(str_extract(Filename, "(?<=_\\d{4})\\d{2}(?=\\d{2})")),
           Day     = as.integer(str_extract(Filename, "(?<=_\\d{6})\\d{2}(?=_)")),
           Time24H = str_sub(str_extract(Filename, "\\d{6}$"), 1, 4)) %>%
    group_by(across(all_of(cles))) %>%
    summarise(across(starts_with("BirdNET_Brut_"), ~ as.integer(any(. == 1))), .groups = "drop")
}

# Etape lente : calculee une seule fois puis rechargee.
# Pour recalculer, supprimer birdnet_brut_extraction.RData.
if (file.exists("birdnet_brut_extraction.RData")) {
  load("birdnet_brut_extraction.RData")
} else {
  fichiers <- c(
    list.files("D:/Données, entrainement et résultats/oiseaux_anoures_2021/Enregistrements_PikeRiver",
               pattern = "\\.txt$", recursive = TRUE, full.names = TRUE),
    list.files("D:/Données, entrainement et résultats/oiseaux_anoures_2022",
               pattern = "\\.txt$", recursive = TRUE, full.names = TRUE))
  fichiers <- fichiers[!str_detect(fichiers, "_Summary\\.txt$|segments_mauvaises_date")]
  
  fichiers_entraine <- fichiers[str_detect(fichiers, "LIPIP_PSCRU")]   # modele personnalise
  fichiers_base     <- fichiers[str_detect(fichiers, "Others")]        # modele de base
  if (length(fichiers_entraine) == 0 || length(fichiers_base) == 0)
    stop("Aucun fichier BirdNET trouve : verifier que le disque D: est branche.")
  
  birdnet_brut_visite <- full_join(lire_birdnet(fichiers_entraine, motifs_entraine),
                                   lire_birdnet(fichiers_base, motifs_base), by = cles) %>%
    mutate(across(starts_with("BirdNET_Brut_"), ~ replace_na(., 0L)))
  save(birdnet_brut_visite, file = "birdnet_brut_extraction.RData")
}

birdnet_brut_visite <- birdnet_brut_visite %>%
  filter(!Site %in% sites_exclus) %>%
  mutate(Time24H = as.character(as.integer(Time24H)))   # "0100" -> "100", comme dans les fichiers Excel

# Arret si l'extraction en cache contient un ancien nom de station
stations_inconnues <- setdiff(birdnet_brut_visite$Site, correspondance_stations$Station_nouveau)
if (length(stations_inconnues) > 0)
  stop("Stations inconnues dans l'extraction : supprimer birdnet_brut_extraction.RData et relancer.")

# BirdNET verifie ----
# Presente = detection BirdNET (colonne de l'espece) ou espece ajoutee a la validation ("...extra")
birdnet_import <- read_excel("Donnees_fusionnees_BirdNET_2021_2022_meteo_Performance_BirdNET.xlsx",
                             sheet = "Fusion") %>%
  filter(Year %in% c(2021, 2022))

birdnet_verifie <- birdnet_import %>%
  mutate(Time24H = as.character(as.integer(Time24H))) %>%
  select(all_of(cles))
for (sp in especes) {
  extra <- birdnet_import[[paste0(sub("base|entraine", "", sp), "extra")]]
  birdnet_verifie[[paste0("BirdNET_Verifie_", sp)]] <-
    as.integer((birdnet_import[[sp]] > 0) | (!is.na(extra) & extra > 0))
}

# Fusion : enregistrements communs aux trois methodes ----
comparaison <- manuel %>%
  inner_join(birdnet_verifie, by = cles) %>%
  inner_join(birdnet_brut_visite, by = cles)

cat("Enregistrements communs :", nrow(comparaison), "\n")
print(table(comparaison$Year))

# Precision et rappel ----
# VP : detecte par BirdNET et present en ecoute manuelle ; FP : detecte a tort ; FN : manque.
# Precision = VP / (VP + FP) ; rappel = VP / (VP + FN). NA si le denominateur est 0.
rapport <- function(a, b) if_else(b == 0, NA_real_, round(a / b, 3))

metriques <- function(sp, methode) {
  ref <- comparaison[[paste0("Manual_", sp)]]
  bn  <- comparaison[[paste0("BirdNET_", methode, "_", sp)]]
  vp <- sum(ref == 1 & bn == 1); fp <- sum(ref == 0 & bn == 1)
  vn <- sum(ref == 0 & bn == 0); fn <- sum(ref == 1 & bn == 0)
  tibble(VP = vp, FP = fp, VN = vn, FN = fn,
         Precision = rapport(vp, vp + fp), Rappel = rapport(vp, vp + fn))
}

resume <- map_dfr(especes, function(sp) {
  bind_cols(
    tibble(Espece          = if (sp == "LIPIP") "LIPIPentraine" else sp,
           Manuel          = sum(comparaison[[paste0("Manual_", sp)]]),
           BirdNET_Verifie = sum(comparaison[[paste0("BirdNET_Verifie_", sp)]]),
           BirdNET_Brut    = sum(comparaison[[paste0("BirdNET_Brut_", sp)]])),
    rename_with(metriques(sp, "Brut"),    ~ paste0(.x, "_Brut")),
    rename_with(metriques(sp, "Verifie"), ~ paste0(.x, "_Verifie")))
})
print(resume, width = Inf)