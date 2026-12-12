# Occupation : Grenouille leopard (LIPIP) ----
# 29 modeles candidats : 1 modele nul + 4 scenarios de detection (p) x 7 scenarios d'occupation (psi, dont psi nul),
# tous avec un effet aleatoire de la station. Classement AICc, test d'ajustement du meilleur modele.
# Entree : donnees_occupation.RData (script 01)
# Sortie : LIPIP_modeles.RData (modeles et test d'ajustement : longs a calculer)

rm(list = ls())   # evite de reutiliser des objets restes en memoire (ex. le gagnant d'une autre espece)

library(unmarked)
library(AICcmodavg)

setwd("C:/Users/megan/Desktop/Maitrise/Jeux_de_donnees")   # a adapter

load("donnees_occupation.RData")
umf_lipip <- umf_list[["LIPIP"]]

# Modeles et test d'ajustement ----
# Calcules une seule fois (plusieurs dizaines de minutes) puis recharges.
# Le fichier en cache n'est reutilise que s'il est complet, issu des donnees de LIPIP
# ET s'il contient bien les 29 modeles candidats (modeles retenus + exclus) ;
# sinon tout est recalcule. Pour forcer un recalcul : supprimer LIPIP_modeles.RData.
cache_valide <- function(fichier) {
  if (!file.exists(fichier)) return(FALSE)
  e <- new.env()
  load(fichier, envir = e)
  all(c("modeles", "exclus", "classement", "gagnant", "gof") %in% ls(e)) &&
    deparse(e$gagnant@call$data) == "umf_lipip" &&
    length(e$modeles) + length(e$exclus) == 29
}

if (cache_valide("LIPIP_modeles.RData")) {
  load("LIPIP_modeles.RData")
} else {
  
  # Formule : occu(~ detection ~ occupation + (1 | Site)) ; (1 | Site) = effet aleatoire de la station
  modeles <- list(
    "Nul" = occu(~ 1 ~ 1 + (1 | Site), umf_lipip),
    
    # psi(Nul)
    "p(Temperature) psi(Nul)" = occu(~ Temperature ~ 1 + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Nul)" = occu(~ QualiteEnregistrement ~ 1 + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Nul)" = occu(~ JourJulien + JourJulien2 ~ 1 + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Nul)" = occu(~ MomentJournee ~ 1 + (1 | Site), umf_lipip),
    
    # psi(Superficie de milieux humides)
    "p(Temperature) psi(Superficie de milieux humides)" = occu(~ Temperature ~ SupMH_std + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux humides)" = occu(~ QualiteEnregistrement ~ SupMH_std + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Superficie de milieux humides)" = occu(~ JourJulien + JourJulien2 ~ SupMH_std + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Superficie de milieux humides)" = occu(~ MomentJournee ~ SupMH_std + (1 | Site), umf_lipip),
    
    # psi(Superficie de milieux forestiers)
    "p(Temperature) psi(Superficie de milieux forestiers)" = occu(~ Temperature ~ SupMF_std + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux forestiers)" = occu(~ QualiteEnregistrement ~ SupMF_std + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Superficie de milieux forestiers)" = occu(~ JourJulien + JourJulien2 ~ SupMF_std + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Superficie de milieux forestiers)" = occu(~ MomentJournee ~ SupMF_std + (1 | Site), umf_lipip),
    
    # psi(Superficie de milieux agricoles)
    "p(Temperature) psi(Superficie de milieux agricoles)" = occu(~ Temperature ~ SupMA_std + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Superficie de milieux agricoles)" = occu(~ QualiteEnregistrement ~ SupMA_std + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Superficie de milieux agricoles)" = occu(~ JourJulien + JourJulien2 ~ SupMA_std + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Superficie de milieux agricoles)" = occu(~ MomentJournee ~ SupMA_std + (1 | Site), umf_lipip),
    
    # psi(Densite routiere)
    "p(Temperature) psi(Densite routiere)" = occu(~ Temperature ~ Periode * DensiteRoutes + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Densite routiere)" = occu(~ QualiteEnregistrement ~ Periode * DensiteRoutes + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Densite routiere)" = occu(~ JourJulien + JourJulien2 ~ Periode * DensiteRoutes + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Densite routiere)" = occu(~ MomentJournee ~ Periode * DensiteRoutes + (1 | Site), umf_lipip),
    
    # psi(Proximite du chantier)
    "p(Temperature) psi(Proximite du chantier)" = occu(~ Temperature ~ Periode * Pres_Chantier + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Proximite du chantier)" = occu(~ QualiteEnregistrement ~ Periode * Pres_Chantier + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Proximite du chantier)" = occu(~ JourJulien + JourJulien2 ~ Periode * Pres_Chantier + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Proximite du chantier)" = occu(~ MomentJournee ~ Periode * Pres_Chantier + (1 | Site), umf_lipip),
    
    # psi(Type de milieu humide)
    "p(Temperature) psi(Type de milieu humide)" = occu(~ Temperature ~ TypeMH + (1 | Site), umf_lipip),
    "p(Qualite de l'enregistrement) psi(Type de milieu humide)" = occu(~ QualiteEnregistrement ~ TypeMH + (1 | Site), umf_lipip),
    "p(Jour julien quadratique) psi(Type de milieu humide)" = occu(~ JourJulien + JourJulien2 ~ TypeMH + (1 | Site), umf_lipip),
    "p(Moment de la journee) psi(Type de milieu humide)" = occu(~ MomentJournee ~ TypeMH + (1 | Site), umf_lipip)
  )
  stopifnot(length(modeles) == 29)
  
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
  
  save(modeles, exclus, classement, gagnant, gof, file = "LIPIP_modeles.RData")
}

# Resultats ----
print(classement)
cat("Modeles exclus (erreurs-types aberrantes) :", length(exclus), "\n")
print(exclus)
cat("Jeu de donnees du meilleur modele :", deparse(gagnant@call$data), "(doit etre umf_lipip)\n")
print(summary(gagnant))
cat(sprintf("MacKenzie-Bailey : chi2 = %.0f ; p = %.3f ; c-hat = %.2f\n",
            gof$chi.square, gof$p.value, gof$c.hat.est))