# Référentiel des collectivités (communes, intercommunalités, départements,
# régions), identifiées par leur SIREN — clé des balances comptables DGFiP.
#
# Source : portail data.ofgl.fr (Observatoire des finances et de la gestion
# publique locales) :
#  - listes carto_liste_regions / _departements / _gfps / _communes : SIREN,
#    nom, code INSEE et rattachements ;
#  - populations-ofgl-* : population totale du millésime (classement des
#    résultats de recherche).
# Les règles de construction sont dans R/referentiel_collectivites.R.
#
# Régénérer à chaque nouveau millésime :
#   Rscript data-raw/01_collectivites_reference.R

MILLESIME_POPULATION <- 2025

source(file.path("R", "referentiel_collectivites.R"), encoding = "UTF-8")
source(file.path("R", "utils_opendatasoft.R"), encoding = "UTF-8")

ofgl <- function(jeu, select = NULL, where = NULL) {
  ods_csv(PORTAIL_OFGL, jeu, select = select, where = where)
}

regions <- ofgl("carto_liste_regions")
departements <- ofgl("carto_liste_departements")
gfps <- ofgl("carto_liste_gfps")
communes <- ofgl("carto_liste_communes")

populations <- do.call(rbind, lapply(
  c("populations-ofgl-regions", "populations-ofgl-departements",
    "populations-ofgl-gfp", "populations-ofgl-communes"),
  ofgl,
  select = "siren,ptot",
  where = sprintf("year(annee)=%d", MILLESIME_POPULATION)
))

collectivites_reference <- construire_referentiel_collectivites(
  regions, departements, gfps, communes, populations
)

saveRDS(collectivites_reference, file.path("data-raw", "collectivites_reference.rds"))

cat(nrow(collectivites_reference), "collectivités enregistrées :\n")
print(table(collectivites_reference$strate))
cat("Sans population", MILLESIME_POPULATION, ":", sum(is.na(collectivites_reference$population)), "\n")
