# Formules et définitions des agrégats financiers de l'OFGL : référentiel du
# moteur R/agregats_ofgl_moteur.R (mode citoyen, rubrique Recettes & dépenses).
#
# Source : portail data.ofgl.fr
#  - methodologie-ofgl-formules-des-agregats-financiers : une formule par
#    agrégat × type de collectivité × exercice × nomenclature (et variantes :
#    Ville de Paris, communes de la Métropole du Grand Paris, EPT, Métropole de
#    Lyon, Île-de-France, CTU de Guyane et de Martinique, Collectivité de Corse) ;
#  - methodologie-ofgl-definitions-agregats-financiers : hiérarchie (chemin)
#    et définition littérale de chaque agrégat.
#
# On ne garde que les agrégats bruts calculés sur les budgets principaux
# (« Agrégat brut », budgets « Budgets principaux… ») des types utiles à
# l'application : communes, groupements à fiscalité propre, départements,
# régions (dont CTU et Corse).
#
# Régénérer à chaque nouveau millésime :
#   Rscript data-raw/02_formules_ofgl.R

source(file.path("R", "utils_opendatasoft.R"), encoding = "UTF-8")

TYPES_UTILES <- c("Communes", "Groupements à fiscalité propre", "Départements", "Régions")

formules <- ods_csv(PORTAIL_OFGL, "methodologie-ofgl-formules-des-agregats-financiers")
formules <- formules[formules$type_calcul == "Agrégat brut" &
                       startsWith(formules$budgets, "Budgets principaux") &
                       formules$type_collectivite %in% TYPES_UTILES, ]
formules <- data.frame(
  agregat = trimws(formules$agregat),
  type = formules$type_collectivite,
  annee = as.integer(formules$annee),
  nomenclature = formules$nomenclatures,
  remarque = formules$remarques,
  formule = formules$formule,
  stringsAsFactors = FALSE
)
formules <- formules[order(formules$type, formules$annee, formules$nomenclature, formules$agregat), ]
rownames(formules) <- NULL

definitions <- ods_csv(PORTAIL_OFGL, "methodologie-ofgl-definitions-agregats-financiers")
definitions <- data.frame(
  agregat = trimws(definitions$agregat),
  chemin = trimws(definitions$chemin),
  definition = definitions$commentaire,
  stringsAsFactors = FALSE
)

stopifnot(nrow(formules) > 5000, all(TYPES_UTILES %in% formules$type))
saveRDS(list(formules = formules, definitions = definitions, telechargement = Sys.Date()),
        file.path("data-raw", "formules_ofgl.rds"))
message(sprintf("%d formules (%d–%d), %d définitions", nrow(formules),
                min(formules$annee), max(formules$annee), nrow(definitions)))
