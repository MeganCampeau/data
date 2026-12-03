# Occupation : Rainette versicolore (DRVER), espece exclue ----
# Meme demarche que pour les especes retenues (29 modeles candidats), pour montrer que le
# meilleur modele s'ajuste mal aux donnees (Annexe A). Aucun tableau ni figure.
# Entree : donnees_occupation.RData (script 01)
# Sortie : DRVER_modeles.RData (modeles et test d'ajustement : longs a calculer)

library(unmarked)
library(AICcmodavg)

setwd("C:/Users/megan/Desktop/Maitrise/Jeux_de_donnees")   # a adapter

load("donnees_occupation.RData")
umf_drver <- umf_list[["DRVER"]]

# Modeles et test d'ajustement ----
# Calcules une seule fois (plusieurs dizaines de minutes) puis recharges.
# Pour tout recalculer, supprimer DRVER_modeles.RData.
if (file.exists("DRVER_modeles.RData")) {
  load("DRVER_modeles.RData")
} else {
  
  # Formule : occu(~ detection ~ occupation + (1 | Site)) ; (1 | Site) = effet aleatoire de la station
  modeles <- list(
    "Nul" = occu(~ 1 ~ 1 + (1 | Site), umf_drver),
    
    # psi(Nul)
    "p(Temperature) psi(Nul)" = occu(~ Temperature ~ 1 + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Nul)" = occu(~ QualiteEnregistrement ~ 1 + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Nul)" = occu(~ JourJulien + JourJulien2 ~ 1 + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Nul)" = occu(~ MomentJournee ~ 1 + (1 | Site), umf_drver),
    
    # psi(Superficie de milieux humides)
    "p(Temperature) psi(Superficie de milieux humides)" = occu(~ Temperature ~ SupMH_std + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux humides)" = occu(~ QualiteEnregistrement ~ SupMH_std + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Superficie de milieux humides)" = occu(~ JourJulien + JourJulien2 ~ SupMH_std + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Superficie de milieux humides)" = occu(~ MomentJournee ~ SupMH_std + (1 | Site), umf_drver),
    
    # psi(Superficie de milieux forestiers)
    "p(Temperature) psi(Superficie de milieux forestiers)" = occu(~ Temperature ~ SupMF_std + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux forestiers)" = occu(~ QualiteEnregistrement ~ SupMF_std + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Superficie de milieux forestiers)" = occu(~ JourJulien + JourJulien2 ~ SupMF_std + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Superficie de milieux forestiers)" = occu(~ MomentJournee ~ SupMF_std + (1 | Site), umf_drver),
    
    # psi(Superficie de milieux forestiers humides)
    "p(Temperature) psi(Superficie de milieux forestiers humides)" = occu(~ Temperature ~ SupMFH_std + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux forestiers humides)" = occu(~ QualiteEnregistrement ~ SupMFH_std + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Superficie de milieux forestiers humides)" = occu(~ JourJulien + JourJulien2 ~ SupMFH_std + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Superficie de milieux forestiers humides)" = occu(~ MomentJournee ~ SupMFH_std + (1 | Site), umf_drver),
    
    # psi(Superficie de milieux agricoles)
    "p(Temperature) psi(Superficie de milieux agricoles)" = occu(~ Temperature ~ SupMA_std + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux agricoles)" = occu(~ QualiteEnregistrement ~ SupMA_std + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Superficie de milieux agricoles)" = occu(~ JourJulien + JourJulien2 ~ SupMA_std + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Superficie de milieux agricoles)" = occu(~ MomentJournee ~ SupMA_std + (1 | Site), umf_drver),
    
    # psi(Densite routiere)
    "p(Temperature) psi(Densite routiere)" = occu(~ Temperature ~ Periode * DensiteRoutes + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Densite routiere)" = occu(~ QualiteEnregistrement ~ Periode * DensiteRoutes + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Densite routiere)" = occu(~ JourJulien + JourJulien2 ~ Periode * DensiteRoutes + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Densite routiere)" = occu(~ MomentJournee ~ Periode * DensiteRoutes + (1 | Site), umf_drver),
    
    # psi(Proximite du chantier)
    "p(Temperature) psi(Proximite du chantier)" = occu(~ Temperature ~ Periode * Pres_Chantier + (1 | Site), umf_drver),
    "p(Qualite de l'enregistrement) psi(Proximite du chantier)" = occu(~ QualiteEnregistrement ~ Periode * Pres_Chantier + (1 | Site), umf_drver),
    "p(Jour julien quadratique) psi(Proximite du chantier)" = occu(~ JourJulien + JourJulien2 ~ Periode * Pres_Chantier + (1 | Site), umf_drver),
    "p(Moment de la journee) psi(Proximite du chantier)" = occu(~ MomentJournee ~ Periode * Pres_Chantier + (1 | Site), umf_drver)
  )
  
  # Exclusion des modeles aux erreurs-types aberrantes (NaN ou > 1000)
  mauvais <- sapply(modeles, function(m) {
    se <- suppressWarnings(tryCatch(
      c(sqrt(diag(vcov(m, type = "state"))), sqrt(diag(vcov(m, type = "det")))),
      error = function(e) NaN))
    any(is.nan(se)) || max(se) > 1000
  })
  exclus  <- names(modeles)[mauvais]
  modeles <- modeles[!mauvais]
  
  classement <- aictab(modeles, names(modeles))
  gagnant    <- modeles[[as.character(classement$Modnames[1])]]
  
  # Test d'ajustement de MacKenzie-Bailey (bootstrap parametrique)
  set.seed(2026)
  gof <- mb.gof.test(gagnant, nsim = 1000, plot.hist = FALSE)
  
  save(modeles, exclus, classement, gagnant, gof, file = "DRVER_modeles.RData")
}

# Resultats ----
print(summary(gagnant))

# Ajustement adequat si p > 0.05 et c-hat < 3
adequat <- gof$p.value > 0.05 && gof$c.hat.est < 3
print(data.frame(Meilleur_modele = as.character(classement$Modnames[1]),
                 Modeles_retenus = length(modeles),
                 Modeles_exclus  = length(exclus),
                 Chi2            = signif(gof$chi.square, 4),
                 Valeur_p        = round(gof$p.value, 3),
                 c_hat           = round(gof$c.hat.est, 2),
                 Ajustement      = if (adequat) "adequat" else "insuffisant : espece exclue"),
      row.names = FALSE)