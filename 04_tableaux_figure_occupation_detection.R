# Tableaux 5 et 6, Annexe C et figure : detection selon le jour julien ----
# Grenouille leopard (LIPIP) et Crapaud d'Amerique (ANAME), meilleur modele de chaque espece.
# Entrees : donnees_occupation.RData (01), LIPIP_modeles.RData, ANAME_modeles.RData,
#           Donnees_descriptives_stations.xlsx (Annexe C)
# Sorties : Figure_detection_jour_julien.png et Annexe_C_etendue_variables_paysage.docx
#           (les tableaux 5 et 6 et l'Annexe C sont affiches dans la console ; l'Annexe C est aussi exportee en Word)

rm(list = ls())   # evite de reutiliser des objets restes en memoire (ex. ceux d'une autre espece)

library(unmarked)
library(AICcmodavg)
library(dplyr)
library(ggplot2)
library(lubridate)
library(openxlsx)   # lecture du fichier des stations (Annexe C)

setwd("C:/Users/megan/Desktop/Maitrise/Jeux_de_donnees")   # a adapter

load("donnees_occupation.RData")   # umf_list, jj_params, periodes

especes        <- c(LIPIP = "Grenouille l\u00e9opard", ANAME = "Crapaud d\u2019Am\u00e9rique")
cov_occupation <- c(LIPIP = "SupMH_std", ANAME = "SupMF_std")   # covariable d'occupation du meilleur modele

# Chargement des resultats de chaque espece ----
# Verifications : les objets attendus sont presents et le meilleur modele provient bien du
# jeu de donnees de l'espece (umf_lipip pour LIPIP, umf_aname pour ANAME).
res <- sapply(names(especes), function(sp) {
  e <- new.env()
  load(paste0(sp, "_modeles.RData"), envir = e)
  
  manquants <- setdiff(c("modeles", "classement", "gagnant", "gof"), ls(e))
  if (length(manquants) > 0)
    stop(sp, " : objets manquants (", paste(manquants, collapse = ", "), "). Supprimer ",
         sp, "_modeles.RData et relancer le script de ", sp, ".")
  
  jeu <- deparse(e$gagnant@call$data)
  if (jeu != paste0("umf_", tolower(sp)))
    stop(sp, " : le meilleur modele provient de '", jeu, "'. Supprimer ",
         sp, "_modeles.RData et relancer le script de ", sp, ".")
  
  as.list(e)
}, simplify = FALSE)

# Tableau 5 : test d'ajustement du meilleur modele ----
tableau5 <- do.call(rbind, lapply(names(especes), function(sp) {
  g <- res[[sp]]$gof
  data.frame(Espece   = especes[[sp]],
             Chi2     = round(g$chi.square, 2),
             Valeur_p = round(g$p.value, 3),
             c_hat    = round(g$c.hat.est, 2))
}))
print(tableau5, row.names = FALSE)

# Tableau 6 : coefficients moyens ponderes (inference multimodele) ----
# Moyenne ponderee par les poids AICc sur les modeles retenus ; la covariable vaut 0 dans les
# modeles ou elle est absente ("shrinkage"). Le jour julien est quadratique : terme lineaire
# (Jour julien) et terme au carre (Jour julien^2).
moyenne <- function(sp, parm, type) {
  m <- res[[sp]]$modeles
  suppressWarnings(modavgShrink(m, names(m), parm = parm, parm.type = type))
}

ligne <- function(sp, parametre, covariable, a)
  data.frame(Espece = especes[[sp]], Parametre = parametre, Covariable = covariable,
             Beta        = round(a$Mod.avg.beta, 2),
             Erreur_type = round(a$Uncond.SE, 2),
             IC95_inf    = round(a$Lower.CL, 2),
             IC95_sup    = round(a$Upper.CL, 2))

tableau6 <- do.call(rbind, lapply(names(especes), function(sp)
  rbind(ligne(sp, "Occupation (\u03c8)", cov_occupation[[sp]], moyenne(sp, cov_occupation[[sp]], "psi")),
        ligne(sp, "D\u00e9tection (p)",  "Jour julien",         moyenne(sp, "JourJulien",  "detect")),
        ligne(sp, "D\u00e9tection (p)",  "Jour julien^2",       moyenne(sp, "JourJulien2", "detect")))))
print(tableau6, row.names = FALSE)

# Annexe C : etendue des variables du paysage ----
# Calculee pour les 34 stations. Superficies en hectares (conversion de m2) et densite routiere
# en m/m2 (unite d'origine). Zone de 1 km de rayon = 314,2 ha.
# Etendue = maximum - minimum ; CV = ecart-type / moyenne x 100 ;
# Zone (%) = minimum a maximum, en % de la zone de 1 km de rayon (superficies seulement).
# Le tableau est affiche dans la console (tableau_c) et exporte en Word.
covariables_sites <- read.xlsx("Donnees_descriptives_stations.xlsx", sheet = 1)
names(covariables_sites) <- trimws(names(covariables_sites))

aire_zone <- pi * 1000^2   # aire de la zone de 1 km de rayon (m2)

variables_paysage <- data.frame(
  col       = c("SupMF", "SupMH", "SupMFH", "SupMA", "DensiteRoutesAvant", "DensiteRoutesPendant"),
  Variable  = c("Superficie de milieux forestiers (SupMF, ha)",
                "Superficie de milieux humides (SupMH, ha)",
                "Superficie de milieux forestiers humides (SupMFH, ha)",
                "Superficie de milieux agricoles (SupMA, ha)",
                "Densit\u00e9 du r\u00e9seau routier avant les travaux (m/m\u00b2)",
                "Densit\u00e9 du r\u00e9seau routier pendant les travaux (m/m\u00b2)"),
  facteur   = c(1e-4, 1e-4, 1e-4, 1e-4, 1, 1),   # m2 -> ha ; densite routiere inchangee (m/m2)
  decimales = c(1, 1, 1, 1, 5, 5),
  stringsAsFactors = FALSE)

virgule <- function(x, d) formatC(x, format = "f", digits = d, decimal.mark = ",")

tableau_c <- do.call(rbind, lapply(seq_len(nrow(variables_paysage)), function(i) {
  x <- covariables_sites[[variables_paysage$col[i]]]
  v <- x * variables_paysage$facteur[i]
  d <- variables_paysage$decimales[i]
  superficie <- startsWith(variables_paysage$col[i], "Sup")
  data.frame(Variable      = variables_paysage$Variable[i],
             Minimum       = virgule(min(v), d),
             Maximum       = virgule(max(v), d),
             Etendue       = virgule(max(v) - min(v), d),
             Moyenne       = virgule(mean(v), d),
             Ecart_type    = virgule(sd(v), d),
             CV_pct        = virgule(100 * sd(v) / mean(v), 0),
             Pct_zone      = if (superficie) paste0(virgule(100 * min(x) / aire_zone, 0), "\u2013",
                                                    virgule(100 * max(x) / aire_zone, 0)) else "\u2014",
             stringsAsFactors = FALSE)
}))
print(tableau_c, row.names = FALSE)   # Pct_zone : minimum a maximum, en % de la zone de 1 km

# Export Word (necessite les paquets officer et flextable)
if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
  library(flextable)
  library(officer)
  tableau_c_word <- flextable(tableau_c) %>%
    set_header_labels(Variable = "Variable", Minimum = "Minimum", Maximum = "Maximum",
                      Etendue = "\u00c9tendue", Moyenne = "Moyenne",
                      Ecart_type = "\u00c9cart-type", CV_pct = "CV (%)",
                      Pct_zone = "Zone de 314,2 ha (%)") %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 9, part = "all") %>%
    bold(part = "header") %>%
    align(j = 2:8, align = "center", part = "all") %>%
    border_outer(border = fp_border(width = 1)) %>%
    border_inner(border = fp_border(width = 0.5)) %>%
    width(j = 1, width = 2.4) %>%
    width(j = 2:7, width = 0.7) %>%
    width(j = 8, width = 1.1)
  
  note <- paste0("Note : \u00e9tendue = maximum \u2212 minimum ; CV = \u00e9cart-type / moyenne \u00d7 100. ",
                 "Les superficies sont calcul\u00e9es dans un rayon de 1 km autour de chaque station ",
                 "(zone de 314,2 ha) et la densit\u00e9 du r\u00e9seau routier est exprim\u00e9e en m de routes par m\u00b2. ",
                 "La derni\u00e8re colonne indique la proportion de la zone occup\u00e9e par chaque type de milieu, ",
                 "du minimum au maximum observ\u00e9s. Les valeurs proviennent des 34 stations.")
  
  doc <- read_docx() %>%
    body_add_par("Tableau C1. \u00c9tendue des variables du paysage dans un rayon de 1 km autour des 34 stations",
                 style = "Normal") %>%
    body_add_flextable(tableau_c_word) %>%
    body_add_par(note, style = "Normal")
  print(doc, target = "Annexe_C_etendue_variables_paysage.docx")
} else {
  message("Paquets 'officer' et 'flextable' absents : tableau_c n'a pas ete exporte en Word. ",
          "Installer avec install.packages(c('officer', 'flextable')).")
}

# Figure ----
# Probabilite de detection d'un enregistrement de 3 min selon le jour julien (axe du bas ;
# les mois sont indiques dans chaque panneau), d'apres le meilleur modele de chaque espece, avec son intervalle
# de confiance a 95 %. La bande grise est la periode de chant observee.
courbe <- function(sp) {
  m  <- res[[sp]]$gagnant
  cf <- coef(m, type = "det")
  if (!identical(names(cf), c("p(Int)", "p(JourJulien)", "p(JourJulien2)")))
    stop(sp, " : le meilleur modele n'a pas la forme p(jour julien quadratique).")
  V  <- vcov(m, type = "det")
  
  jj  <- umf_list[[sp]]@obsCovs$JourJulien                      # jour julien standardise
  z   <- seq(min(jj, na.rm = TRUE), max(jj, na.rm = TRUE), length.out = 200)
  X   <- cbind(1, z, z^2)
  eta <- as.vector(X %*% cf)
  se  <- sqrt(rowSums((X %*% V) * X))                            # methode delta (echelle logit)
  
  data.frame(Espece = especes[[sp]],
             jour = z * unname(jj_params[[sp]]["sd"]) + unname(jj_params[[sp]]["moy"]),
             p = plogis(eta), inf = plogis(eta - 1.96 * se), sup = plogis(eta + 1.96 * se))
}
courbes <- do.call(rbind, lapply(names(especes), courbe))
courbes$Espece <- factor(courbes$Espece, levels = unname(especes))   # ordre des panneaux

# Mois : limites et etiquettes, par panneau (annee de reference 2022, non bissextile).
# Un trait pointille marque le 1er jour de chaque mois ; le nom du mois est centre sur la
# partie du mois visible dans le panneau.
debuts_mois <- yday(as.Date(paste0("2022-", 4:8, "-01")))        # 1er avril ... 1er aout
mois <- data.frame(nom = c("avr.", "mai", "juin", "juil."),
                   debut = debuts_mois[1:4], fin = debuts_mois[2:5])
etendue <- courbes %>% group_by(Espece) %>%
  summarise(xmin = min(jour), xmax = max(jour), .groups = "drop")
mois_panneaux <- merge(etendue, mois) %>%                         # tous les mois x tous les panneaux
  mutate(a = pmax(debut, xmin), b = pmin(fin, xmax))
limites_mois   <- mois_panneaux %>% filter(debut > xmin, debut < xmax)
etiquettes_mois <- mois_panneaux %>% filter(b - a >= 4) %>% mutate(milieu = (a + b) / 2)

periode_chant <- do.call(rbind, lapply(names(especes), function(sp)
  data.frame(Espece = especes[[sp]],
             debut = yday(as.Date(paste0("2022-", periodes[[sp]]["debut"]))),
             fin   = yday(as.Date(paste0("2022-", periodes[[sp]]["fin"]))))))

couleurs <- setNames(c("#2a6f97", "#b5651d"), unname(especes))

figure <- ggplot(courbes, aes(jour, p)) +
  geom_rect(data = periode_chant, aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey92") +
  geom_vline(data = limites_mois, aes(xintercept = debut),
             linetype = "dotted", colour = "grey45") +
  geom_ribbon(aes(ymin = inf, ymax = sup, fill = Espece), alpha = 0.25) +
  geom_line(aes(colour = Espece), linewidth = 1.1) +
  geom_text(data = etiquettes_mois, aes(x = milieu, y = Inf, label = nom),
            inherit.aes = FALSE, vjust = 1.5, size = 3.6, colour = "grey30") +
  facet_wrap(~ Espece, scales = "free_x") +
  scale_colour_manual(values = couleurs) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(breaks = seq(90, 170, 10)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.15)),
                     labels = function(x) format(x, decimal.mark = ",")) +   # virgule decimale
  labs(x = "Jour julien", y = "Probabilit\u00e9 de d\u00e9tection estim\u00e9e") +
  theme_classic(base_size = 12) +
  theme(legend.position = "none",
        strip.background = element_blank(),
        strip.text = element_text(face = "bold", size = 13),
        panel.spacing = unit(1.5, "lines"),
        plot.margin = margin(8, 16, 8, 8))

print(figure)
ggsave("Figure_detection_jour_julien.png", figure, width = 9, height = 4.2, dpi = 300)
# Pour un JPEG : ggsave("Figure_detection_jour_julien.jpg", figure, width = 9, height = 4.2, dpi = 300)