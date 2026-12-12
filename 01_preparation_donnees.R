# Preparation des donnees d'occupation ----
# Transforme les detections acoustiques (1 ligne = 1 enregistrement de 3 min) en objets
# "unmarked" pour les modeles d'occupation, et affiche les tableaux 2, 3 et 4 ainsi que
# l'etendue des variables du paysage (annexe C).
# Entrees : Donnees_fusionnees_BirdNET_meteo.xlsx, Donnees_descriptives_stations.xlsx
# Sortie  : donnees_occupation.RData

rm(list = ls())   # repart d'une memoire vide

library(openxlsx); library(dplyr); library(tidyr); library(tibble)
library(lubridate); library(unmarked)

setwd("C:/Users/megan/Desktop/Maitrise/Jeux_de_donnees")   # a adapter

# Parametres ----
especes_toutes <- c("PSCRU", "DRVER", "LICLA", "LISYL", "LIPIP", "ANAME", "LICAT")
especes_modele <- c("LIPIP", "ANAME", "DRVER", "LICLA")   # especes avec assez de detections
annees_modele  <- c(2022, 2024, 2025)   # 2021 exclue : l'enregistrement commence a la fin de mai

# Noms francais, dans l'ordre (alphabetique) des tableaux 3 et 4
noms_fr <- c(ANAME = "Crapaud d'Am\u00e9rique", LISYL = "Grenouille des bois",
             LIPIP = "Grenouille l\u00e9opard",  LICLA = "Grenouille verte",
             LICAT = "Ouaouaron",                PSCRU = "Rainette crucif\u00e8re",
             DRVER = "Rainette versicolore")

# Importation ----
anoures           <- read.xlsx("Donnees_fusionnees_BirdNET_meteo.xlsx", sheet = 1)
covariables_sites <- read.xlsx("Donnees_descriptives_stations.xlsx", sheet = 1)
names(covariables_sites) <- trimws(names(covariables_sites))

# Presence (1) / absence (0) ----
# Presente = detectee par BirdNET ou entendue lors de la validation manuelle ("<espece>extra")
for (sp in especes_toutes) {
  brut <- as.numeric(anoures[[sp]] >= 1)
  anoures[[sp]] <- as.numeric(pmax(brut, anoures[[paste0(sp, "extra")]], na.rm = TRUE) >= 1)
}

# Variables d'observation ----
anoures <- anoures %>%
  mutate(QualiteEnregistrement = case_when(QualiteEnregistrement == "good" ~ 1,   # bonne = 1
                                           QualiteEnregistrement %in% c("moderate", "bad") ~ 0),
         Time24H       = as.integer(Time24H),
         MomentJournee = paste0("h", sprintf("%02d", Time24H %/% 100)),   # h01, h15, h21
         JourJulien    = yday(make_date(Year, Month, Day)))

# Tableau 2 : periode de chant ----
# Premiere et derniere date de detection de chaque espece (2022, 2024 et 2025). Seules les
# visites de cette periode sont utilisees dans les modeles.
periodes <- sapply(especes_toutes, function(sp) {
  d <- anoures %>%
    filter(Year %in% annees_modele, .data[[sp]] == 1) %>%
    mutate(mmdd = sprintf("%02d-%02d", Month, Day))
  c(debut = min(d$mmdd), fin = max(d$mmdd))
}, simplify = FALSE)
print(do.call(rbind, periodes))

# Tableau 3 : % de stations avec au moins une detection ----
# Annees des modeles seulement (2022, 2024, 2025) ; especes dans l'ordre de noms_fr.
tableau3 <- anoures %>%
  filter(Year %in% annees_modele) %>%
  group_by(Site, Year) %>%
  summarise(across(all_of(especes_toutes), ~ as.integer(any(. == 1))), .groups = "drop") %>%
  pivot_longer(all_of(especes_toutes), names_to = "Espece", values_to = "Det") %>%
  group_by(Espece, Year) %>%
  summarise(Pourcentage = round(100 * mean(Det)), .groups = "drop") %>%
  pivot_wider(names_from = Year, values_from = Pourcentage) %>%
  mutate(Espece = unname(noms_fr[Espece])) %>%
  arrange(match(Espece, noms_fr))
print(tableau3)

# Tableau 4 : repartition (%) des detections de chaque espece entre 01 h, 15 h et 21 h ----
# Memes annees et meme ordre des especes que le tableau 3 ; decimales avec virgule.
tableau4 <- anoures %>%
  filter(Year %in% annees_modele) %>%
  group_by(MomentJournee) %>%
  summarise(across(all_of(especes_toutes), ~ sum(. == 1)), .groups = "drop") %>%
  pivot_longer(all_of(especes_toutes), names_to = "Espece", values_to = "n") %>%
  group_by(Espece) %>%
  mutate(Pourcentage = 100 * n / sum(n)) %>%
  ungroup() %>%
  select(-n) %>%
  mutate(MomentJournee = unname(c(h01 = "1h00", h15 = "15h00", h21 = "21h00")[MomentJournee])) %>%
  pivot_wider(names_from = MomentJournee, values_from = Pourcentage) %>%
  mutate(Espece = unname(noms_fr[Espece])) %>%
  arrange(match(Espece, noms_fr)) %>%
  mutate(across(-Espece, ~ formatC(., format = "f", digits = 1, decimal.mark = ",")))
print(tableau4)

# Annexe C : etendue des variables du paysage ----
# Calculee pour les 34 stations. Superficies en hectares et densite routiere en km/km2
# (conversion de m2 et de m/m2). Zone de 1 km de rayon = 314,2 ha.
# Etendue = maximum - minimum ; CV = ecart-type / moyenne x 100.
aire_zone <- pi * 1000^2   # aire de la zone de 1 km de rayon (m2)

variables_paysage <- data.frame(
  col       = c("SupMF", "SupMH", "SupMFH", "SupMA", "DensiteRoutesAvant", "DensiteRoutesPendant"),
  Variable  = c("Milieux forestiers, SupMF (ha)",
                "Milieux humides, SupMH (ha)",
                "Milieux forestiers humides, SupMFH (ha)",
                "Milieux agricoles, SupMA (ha)",
                "Densit\u00e9 routi\u00e8re avant les travaux (km/km\u00b2)",
                "Densit\u00e9 routi\u00e8re pendant les travaux (km/km\u00b2)"),
  facteur   = c(1e-4, 1e-4, 1e-4, 1e-4, 1000, 1000),   # m2 -> ha ; m/m2 -> km/km2
  decimales = c(1, 1, 1, 1, 2, 2),
  stringsAsFactors = FALSE)

virgule <- function(x, d) formatC(x, format = "f", digits = d, decimal.mark = ",")

tableau_c <- do.call(rbind, lapply(seq_len(nrow(variables_paysage)), function(i) {
  x <- covariables_sites[[variables_paysage$col[i]]]
  v <- x * variables_paysage$facteur[i]
  d <- variables_paysage$decimales[i]
  superficie <- startsWith(variables_paysage$col[i], "Sup")
  data.frame(Variable   = variables_paysage$Variable[i],
             Minimum    = virgule(min(v), d),
             Maximum    = virgule(max(v), d),
             Etendue    = virgule(max(v) - min(v), d),
             Moyenne    = virgule(mean(v), d),
             Ecart_type = virgule(sd(v), d),
             CV_pct     = virgule(100 * sd(v) / mean(v), 0),
             Pct_zone   = if (superficie) paste0(virgule(100 * min(x) / aire_zone, 0), " \u00e0 ",
                                                 virgule(100 * max(x) / aire_zone, 0)) else "-")
}))
print(tableau_c, row.names = FALSE)   # Pct_zone : minimum a maximum, en % de la zone de 1 km

# Objets unmarked ----
# Unite d'echantillonnage = station-annee ; ses visites (enregistrements de 3 min) forment
# une ligne de la matrice de detection. Variables continues standardisees (moyenne 0, ecart-type 1).
preparer_umf <- function(sp) {
  
  d <- anoures %>%
    filter(Year %in% annees_modele) %>%
    left_join(covariables_sites, by = "Site") %>%
    mutate(site_year = paste(Site, Year, sep = "_"),
           mmdd      = sprintf("%02d-%02d", Month, Day)) %>%
    filter(mmdd >= periodes[[sp]]["debut"], mmdd <= periodes[[sp]]["fin"]) %>%
    arrange(site_year, Month, Day, Time24H) %>%
    group_by(site_year) %>% mutate(visite = row_number()) %>% ungroup()
  
  # matrice station-annee x visite pour une variable
  matrice <- function(col)
    d %>% select(site_year, visite, all_of(col)) %>%
    pivot_wider(names_from = visite, values_from = all_of(col), names_prefix = "V") %>%
    column_to_rownames("site_year") %>% as.matrix()
  
  standardiser <- function(m) (m - mean(m, na.rm = TRUE)) / sd(as.vector(m), na.rm = TRUE)
  
  # covariables de site (paysage dans un rayon de 1 km)
  siteCovs <- d %>%
    distinct(site_year, .keep_all = TRUE) %>%
    mutate(TypeMH        = as.factor(TypeMH),
           Periode       = factor(ifelse(Year == 2022, "Avant", "Pendant"), levels = c("Avant", "Pendant")),
           Pres_Chantier = factor(PresChantier, levels = c("N", "O")),
           DensiteRoutes = ifelse(Year == 2022, DensiteRoutesAvant, DensiteRoutesPendant),
           across(c(SupMH, SupMF, SupMFH, SupMA, DensiteRoutes), ~ as.vector(scale(.)), .names = "{.col}_std")) %>%
    select(site_year, TypeMH, Periode, Pres_Chantier, DensiteRoutes = DensiteRoutes_std,
           SupMH_std, SupMF_std, SupMFH_std, SupMA_std) %>%
    column_to_rownames("site_year")
  
  # jour julien : moyenne et ecart-type conserves pour revenir aux vrais jours (figure)
  jj_brut <- matrice("JourJulien")
  jj_std  <- standardiser(jj_brut)
  
  obsCovs <- list(Temperature           = standardiser(matrice("Temperature")),
                  Precipitations        = standardiser(matrice("Precipitations")),
                  QualiteEnregistrement = matrice("QualiteEnregistrement"),
                  JourJulien            = jj_std,
                  JourJulien2           = jj_std^2,   # terme quadratique
                  MomentJournee         = matrice("MomentJournee"))
  
  umf <- unmarkedFrameOccu(y = matrice(sp), siteCovs = siteCovs, obsCovs = obsCovs)
  umf@siteCovs$Site <- as.factor(sub("_[0-9]{4}$", "", rownames(umf@y)))   # effet aleatoire
  
  list(umf = umf,
       jj  = c(moy = mean(jj_brut, na.rm = TRUE), sd = sd(as.vector(jj_brut), na.rm = TRUE)))
}

resultats <- sapply(especes_modele, preparer_umf, simplify = FALSE)
umf_list  <- lapply(resultats, `[[`, "umf")
jj_params <- lapply(resultats, `[[`, "jj")

save(umf_list, jj_params, periodes, file = "donnees_occupation.RData")