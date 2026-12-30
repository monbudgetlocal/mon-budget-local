# Libellés officiels des comptes d'impôts et taxes (chapitre 73), par
# nomenclature et par exercice : référentiel de R/fiscalite_blocs.R (tuile
# « D'où viennent ses impôts ? » et sa fenêtre « Nomenclature »).
#
# Source : plans de comptes publiés par la DGFiP et la DGCL pour les
# applications budgétaires (ODM, odm-budgetaire.org), un fichier XML par
# exercice et par nomenclature :
#   https://odm-budgetaire.org/composants/normes/<exercice>/<famille>/<déclinaison>/planDeCompte.xml
# Déclinaisons retenues : M14 des communes de 3 500 habitants et plus (plan le
# plus détaillé), M52, M71, M57 (« M57 » jusqu'en 2021, puis « M57_D », plan
# développé).
#
# On garde le chapitre 73, plus deux comptes que l'OFGL rattache à la
# fiscalité du Grand Paris : 65561 (contribution des communes au fonds de
# compensation des charges territoriales) et 74752 (dotation d'équilibre
# versée par la Métropole aux établissements publics territoriaux).
#
# Régénérer à chaque nouvel exercice :
#   Rscript data-raw/03_plans_comptes_73.R

BASE_ODM <- "https://odm-budgetaire.org/composants/normes"
DECLINAISONS <- c(M14 = "M14/M14_COM_SUP3500", M52 = "M52/M52", M71 = "M71/M71",
                  M57 = "M57/M57", M57 = "M57/M57_D")
EXERCICES <- 2012:as.integer(format(Sys.Date(), "%Y"))
MOTIF_COMPTES <- "^(73|65561|74752)"

lire_plan <- function(exercice, nomenclature, chemin) {
  url <- sprintf("%s/%d/%s/planDeCompte.xml", BASE_ODM, exercice, chemin)
  fichier <- tempfile(fileext = ".xml")
  ok <- tryCatch(utils::download.file(url, fichier, quiet = TRUE, mode = "wb") == 0,
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) return(NULL)
  lignes <- iconv(readLines(fichier, encoding = "latin1", warn = FALSE), "latin1", "UTF-8")
  m <- regmatches(lignes, regexec('<Compte Code="([0-9]+)" Libelle="([^"]*)"', lignes))
  m <- m[lengths(m) == 3]
  if (length(m) == 0) return(NULL)
  d <- data.frame(annee = exercice, nomenclature = nomenclature,
                  compte = vapply(m, `[`, "", 2), libelle = vapply(m, `[`, "", 3), stringsAsFactors = FALSE)
  d <- d[grepl(MOTIF_COMPTES, d$compte), ]
  # Entités XML restées dans les libellés (apostrophe typographique)
  d$libelle <- trimws(gsub("&#x92;|&apos;|''", "'", d$libelle))
  d
}

morceaux <- list()
for (exercice in EXERCICES) {
  for (i in seq_along(DECLINAISONS)) {
    d <- lire_plan(exercice, names(DECLINAISONS)[i], DECLINAISONS[[i]])
    if (!is.null(d)) morceaux[[length(morceaux) + 1]] <- d
  }
}
plans <- do.call(rbind, morceaux)
plans <- plans[!duplicated(plans[c("annee", "nomenclature", "compte")]), ]
plans <- plans[order(plans$nomenclature, plans$annee, plans$compte), ]
rownames(plans) <- NULL

saveRDS(list(plans = plans, telechargement = Sys.Date()), file.path("data-raw", "plans_comptes_73.rds"))
message(sprintf("%d libellés, %s", nrow(plans),
                paste(sprintf("%s %d-%d", unique(plans$nomenclature),
                              tapply(plans$annee, plans$nomenclature, min)[unique(plans$nomenclature)],
                              tapply(plans$annee, plans$nomenclature, max)[unique(plans$nomenclature)]),
                      collapse = ", ")))
