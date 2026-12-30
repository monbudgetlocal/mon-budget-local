# Déploiement sur shinyapps.io (compte et application déjà enregistrés dans
# rsconnect/). Voir DEPLOIEMENT.md avant la première mise en ligne.
#
#   Rscript deployer.R          # vérifie, puis déploie
#   Rscript deployer.R --essai  # vérifie seulement (liste et poids des fichiers)

essai <- "--essai" %in% commandArgs(trailingOnly = TRUE)

# 1. Tests : on ne publie pas une version qui échoue
r <- as.data.frame(testthat::test_dir("tests/testthat", reporter = "silent", stop_on_failure = FALSE))
if (sum(r$failed) > 0 || any(r$error)) stop("Des tests échouent : déploiement annulé.")
message(sprintf("%d tests réussis.", sum(r$nb)))

# Mentions légales et contact : obligatoires pour un site public
source(file.path("R", "editeur.R"), encoding = "UTF-8")
manquants <- champs_editeur_manquants()
if (length(manquants) > 0) {
  texte <- paste("Mentions légales incomplètes, à remplir dans R/editeur.R :", paste(manquants, collapse = ", "))
  if (essai) message(texte) else stop(texte)
}

# Bouton « Bêta test » : configuré par .Renviron, envoyé avec l'application
source(file.path("R", "beta_test.R"), encoding = "UTF-8")
message(if (beta_active()) sprintf("Bêta test : bouton affiché jusqu'au %s.", beta_date_fin())
        else "Bêta test : bouton masqué (.Renviron à remplir, ou date dépassée).")

# 2. Fichiers envoyés (exclusions : .rscignore de chaque dossier). Le cache
#    est ignoré par git : son .rscignore est recréé ici.
writeLines(c("# Source de data-raw/08_banatic.R, inutile à l'application déployée",
             "banatic_france.xlsx",
             "# Journal de data-raw/09_prechauffer_cache.R", "prechauffage.txt"),
           file.path("cache", ".rscignore"))
# Un cache prérempli compte près de 18 000 fichiers ; rsconnect s'arrête à
# 10 000 par défaut
options(rsconnect.max.bundle.files = 30000)
fichiers <- rsconnect::listDeploymentFiles(".")
taille <- sum(file.info(fichiers)$size) / 1e6
message(sprintf("%d fichiers, %.0f Mo, dont %d fichiers de cache.",
                length(fichiers), taille, sum(startsWith(fichiers, "cache/"))))
if (!file.exists(file.path("data-raw", "collectivites_reference.rds"))) {
  stop("Référentiel absent : lancer Rscript data-raw/01_collectivites_reference.R")
}

# 3. Fraîcheur du cache OFGL (aucune date d'expiration, sauf les agrégats
#    publiés) : à vider après la publication annuelle des comptes par l'OFGL
ofgl <- list.files(file.path("cache", "ofgl"), full.names = TRUE)
if (length(ofgl) > 0) {
  age <- as.numeric(difftime(Sys.time(), min(file.mtime(ofgl)), units = "days"))
  message(sprintf("Cache OFGL : fichier le plus ancien de %.0f jours.", age))
}

if (essai) {
  message("Essai : rien n'est envoyé.")
} else {
  rsconnect::deployApp(".", appName = "Mon_budget_local", account = "lavaud-vavasseur",
                       server = "shinyapps.io", appFiles = fichiers, forceUpdate = TRUE,
                       launch.browser = FALSE)
}
