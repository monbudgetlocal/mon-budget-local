# Population de chaque exercice, pour les montants par habitant : chaque
# année est divisée par sa propre population, jamais par la plus récente.
#
# Sources, dans l'ordre :
#   1. bases consolidées OFGL (champ ptot, population totale en vigueur),
#      2018 → aujourd'hui pour les communes et groupements, 2012 → pour les
#      départements et régions ;
#   2. comptes individuels DGFiP (data.economie.gouv.fr) pour les années
#      antérieures : pop1 (communes), mpoid (groupements), mpoid_bp
#      (départements) ;
#   3. à défaut (régions avant 2012, redécoupées en 2016), l'année connue la
#      plus proche, signalée comme estimée.

# Jeux « comptes individuels » antérieurs à 2018, par famille DGFiP
JEUX_COMPTES_INDIVIDUELS <- list(
  communes = list(
    jeux = c("comptes-individuels-des-communes-fichier-global-2010",
             "comptes-individuels-des-communes-fichier-global-2011-2015",
             "comptes-individuels-des-communes-fichier-global-2016",
             "comptes-individuels-des-communes-fichier-global-2017"),
    annee = "an", population = "pop1"),
  gfp = list(
    jeux = c("comptes-individuels-des-groupements-a-fiscalite-propre-fichier-global-2010",
             "comptes-individuels-des-groupements-a-fiscalite-propre-fichier-global-2011-2015",
             "comptes-individuels-des-groupements-a-fiscalite-propre-fichier-global-2016",
             "comptes-individuels-des-groupements-a-fiscalite-propre-fichier-global-2017"),
    annee = "exer", population = "mpoid"),
  departements = list(
    jeux = c("comptes-individuels-des-departements-fichier-global-2010",
             "comptes-individuels-des-departements-fichier-global-2011-2012"),
    annee = "exer", population = "mpoid_bp")
)

PORTAIL_DGFIP_CI <- "https://data.economie.gouv.fr"

#' Filtre « comptes individuels » d'une collectivité
#'
#' Communes : département sur trois caractères et numéro de commune
#' (13055 → dep 013, icom 055 ; outre-mer 97411 → dep 974, icom 11) ;
#' groupements : SIREN ; départements : numéro (33 → 033).
#' @keywords internal
filtre_comptes_individuels <- function(famille, siren, code_insee = NA_character_) {
  code <- as.character(code_insee)
  switch(famille,
    communes = {
      if (is.na(code) || nchar(code) != 5) return(NULL)
      dep <- if (startsWith(code, "97")) substr(code, 1, 3) else paste0("0", substr(code, 1, 2))
      icom <- if (startsWith(code, "97")) substr(code, 4, 5) else substr(code, 3, 5)
      sprintf("dep='%s' and icom='%s'", dep, icom)
    },
    gfp = sprintf("siren=%s", siren),
    departements = if (is.na(code)) NULL else sprintf("dep='%s%s'", strrep("0", max(3 - nchar(code), 0)), code),
    NULL)
}

#' Populations publiées par l'OFGL (budget principal), par exercice
#' @keywords internal
populations_ofgl <- function(siren, famille) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def)) return(NULL)
  lignes <- ods_csv(PORTAIL_OFGL, def$jeu, select = "exer,ptot",
                    where = sprintf("siren='%s' and type_de_budget='Budget principal'", siren),
                    group_by = "exer,ptot")
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  p <- data.frame(exercice = as.integer(substr(lignes$exer, 1, 4)),
                  population = suppressWarnings(as.numeric(lignes$ptot)))
  p <- p[!is.na(p$population) & p$population > 0, ]
  stats::aggregate(population ~ exercice, p, max)
}

#' Populations des comptes individuels DGFiP (années antérieures à l'OFGL)
#' @keywords internal
populations_comptes_individuels <- function(siren, famille, code_insee = NA_character_) {
  def <- JEUX_COMPTES_INDIVIDUELS[[famille]]
  filtre <- filtre_comptes_individuels(famille, siren, code_insee)
  if (is.null(def) || is.null(filtre)) return(NULL)
  urls <- vapply(def$jeux, function(j) {
    ods_url_csv(PORTAIL_DGFIP_CI, j, select = paste(def$annee, def$population, sep = ","), where = filtre)
  }, "")
  lignes <- do.call(rbind, lapply(ods_csv_simultanes(unname(urls)), function(x) {
    if (is.null(x) || nrow(x) == 0 || !all(c(def$annee, def$population) %in% names(x))) return(NULL)
    data.frame(exercice = as.integer(substr(as.character(x[[def$annee]]), 1, 4)),
               population = suppressWarnings(as.numeric(x[[def$population]])))
  }))
  if (is.null(lignes)) return(NULL)
  lignes <- lignes[!is.na(lignes$population) & lignes$population > 0, ]
  if (nrow(lignes) == 0) return(NULL)
  stats::aggregate(population ~ exercice, lignes, max)
}

#' Population de chaque exercice d'une collectivité, avec cache disque
#'
#' @param siren,famille collectivité (famille DGFiP)
#' @param code_insee code INSEE (communes, départements) ; lu dans le
#'   référentiel s'il n'est pas fourni
#' @return data.frame(exercice, population, source) ; NULL si rien n'est
#'   publié
populations_annuelles <- function(siren, famille, code_insee = NULL, dossier_cache = file.path("cache", "ofgl")) {
  fichier <- file.path(dossier_cache, sprintf("populations_%s.rds", siren))
  if (file.exists(fichier)) return(readRDS(fichier))
  if (is.null(code_insee)) {
    ref <- tryCatch(collectivites_reference(), error = function(e) NULL)
    code_insee <- if (!is.null(ref)) ref$code_insee[match(siren, ref$siren)] else NA_character_
  }
  ofgl <- tryCatch(populations_ofgl(siren, famille), error = function(e) NULL)
  ci <- tryCatch(populations_comptes_individuels(siren, famille, code_insee), error = function(e) NULL)
  if (!is.null(ofgl)) ofgl$source <- "OFGL"
  if (!is.null(ci)) {
    ci$source <- "comptes individuels DGFiP"
    if (!is.null(ofgl)) ci <- ci[!ci$exercice %in% ofgl$exercice, ]
  }
  res <- rbind(ofgl, ci)
  if (is.null(res) || nrow(res) == 0) return(NULL)
  res <- res[order(res$exercice), ]
  row.names(res) <- NULL
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Ajoute aux indicateurs la population de chaque exercice
#'
#' Une année sans population publiée reprend celle de l'année connue la plus
#' proche (colonne population_estimee à TRUE).
#' @param ind indicateurs (une ligne par exercice)
#' @param pops résultat de populations_annuelles(), ou NULL
#' @param repli population à retenir si aucune n'est connue (référentiel)
ajouter_populations <- function(ind, pops, repli = NA_real_) {
  if (is.null(ind) || nrow(ind) == 0) return(ind)
  connue <- if (!is.null(pops) && nrow(pops) > 0) pops$population[match(ind$exercice, pops$exercice)] else rep(NA_real_, nrow(ind))
  ind$population_estimee <- is.na(connue)
  if (any(is.na(connue))) {
    if (!is.null(pops) && nrow(pops) > 0) {
      plus_proche <- vapply(ind$exercice, function(a) pops$population[which.min(abs(pops$exercice - a))], 0)
      connue[is.na(connue)] <- plus_proche[is.na(connue)]
    } else {
      connue[is.na(connue)] <- repli
    }
  }
  ind$population <- connue
  ind
}

#' Population de chaque ligne des indicateurs (repli : population du
#' référentiel, pour les historiques qui n'ont pas de colonne population)
#' @keywords internal
population_de <- function(ind, col) {
  p <- if ("population" %in% names(ind)) ind$population else rep(NA_real_, nrow(ind))
  repli <- col$population %||% NA_real_
  p[is.na(p) | p <= 0] <- repli
  p
}

#' x / population, NA si la population manque
#' @keywords internal
par_habitant <- function(x, pop) ifelse(!is.na(pop) & pop > 0, x / pop, NA_real_)
