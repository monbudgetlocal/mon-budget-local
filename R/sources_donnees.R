# Sources citées dans « À propos et méthode » : producteur, usage, licence et
# date de mise à jour (mentions demandées par la Licence Ouverte 2.0). Les
# licences sont celles affichées par les portails le 29 décembre 2026.

LICENCE_OUVERTE <- "Licence Ouverte 2.0"

# jeux : identifiants dont on demande la date au portail ; date : date connue
# pour les fichiers préparés à l'avance (data-raw/). Une fonction, car les
# adresses des portails sont définies dans un fichier chargé ensuite.
sources_donnees <- function() list(
  list(nom = "Balances comptables", producteur = "DGFiP", portail = PORTAIL_DGFIP,
       jeux = c("balances-comptables-des-communes-en-2025",
                "balances-comptables-des-groupements-a-fiscalite-propre-depuis-2010",
                "balances-comptables-des-departements", "balances-comptables-des-regions-"),
       usage = "Montants par compte et par politique publique",
       lien = "https://data.economie.gouv.fr/explore/?q=balances+comptables", licence = LICENCE_OUVERTE),
  list(nom = "Bases consolidées des collectivités", producteur = "OFGL, d'après la DGFiP", portail = PORTAIL_OFGL,
       jeux = c("ofgl-base-communes", "ofgl-base-gfp", "ofgl-base-departements", "ofgl-base-regions"),
       usage = "Indicateurs, population et comparaisons entre collectivités",
       lien = "https://data.ofgl.fr/explore/dataset/ofgl-base-communes/", licence = LICENCE_OUVERTE),
  list(nom = "Formules et définitions des agrégats", producteur = "OFGL", portail = PORTAIL_OFGL,
       jeux = "methodologie-ofgl-formules-des-agregats-financiers",
       usage = "Regroupement des comptes en grands postes",
       lien = "https://data.ofgl.fr/explore/dataset/methodologie-ofgl-formules-des-agregats-financiers/",
       licence = LICENCE_OUVERTE),
  list(nom = "Fiscalité directe locale (REI)", producteur = "DGFiP, diffusion OFGL", portail = PORTAIL_OFGL,
       jeux = c("rei", "base-fiscale-simplifiee"), usage = "Taux, bases et produits des impôts locaux",
       lien = "https://data.ofgl.fr/explore/dataset/rei/", licence = "Non précisée par le portail"),
  list(nom = "BANATIC", producteur = "DGCL", date = "banatic",
       usage = "Intercommunalités, syndicats et compétences",
       lien = "https://www.banatic.interieur.gouv.fr/", licence = LICENCE_OUVERTE),
  list(nom = "Guide statistique de la fiscalité directe locale", producteur = "DGCL",
       date = "Éditions 2019 à 2024", usage = "Part des entreprises dans la taxe foncière",
       lien = "https://www.collectivites-locales.gouv.fr/", licence = "Conditions du site"),
  list(nom = "Plans de comptes", producteur = "DGFiP et DGCL",
       date = "Décembre 2026", usage = "Libellés des comptes",
       lien = "https://odm-budgetaire.org/", licence = "Conditions du site"),
  list(nom = "API Découpage administratif", producteur = "État (geo.api.gouv.fr)", date = "En direct",
       usage = "Recherche des collectivités autour de soi",
       lien = "https://geo.api.gouv.fr/", licence = "Conditions du site")
)

.dates_jeux <- new.env(parent = emptyenv())

#' Date de dernière mise à jour des jeux de données d'un portail
#'
#' Gardée un jour en mémoire. Un portail qui ne répond pas donne un vecteur
#' vide : la page s'affiche sans la date.
#' @return vecteur nommé jeu = "AAAA-MM-JJ"
dates_jeux_portail <- function(portail, jeux, lire = lire_dates_jeux) {
  garde <- .dates_jeux[[portail]]
  if (!is.null(garde) && difftime(Sys.time(), garde$lu, units = "hours") < 24) return(garde$dates)
  dates <- tryCatch(lire(portail, jeux), error = function(e) character())
  if (length(dates) > 0) .dates_jeux[[portail]] <- list(lu = Sys.time(), dates = dates)
  dates
}

#' @keywords internal
lire_dates_jeux <- function(portail, jeux) {
  parametres <- c(select = "dataset_id,default.modified", limit = "100",
                  where = sprintf("dataset_id in (%s)", paste0('"', jeux, '"', collapse = ",")))
  url <- paste0(portail, "/api/explore/v2.1/catalog/datasets?",
                paste0(names(parametres), "=", vapply(parametres, utils::URLencode, "", reserved = TRUE), collapse = "&"))
  # Délai court : une date manquante gêne moins qu'une page bloquée
  r <- curl::curl_fetch_memory(url, curl::new_handle(timeout = 8, connecttimeout = 5, http_version = 2L))
  if (r$status_code != 200) return(character())
  texte <- rawToChar(r$content)
  extraire <- function(motif) {
    m <- regmatches(texte, gregexpr(motif, texte, perl = TRUE))[[1]]
    sub('.*"([^"]*)"$', "\\1", m)
  }
  ids <- extraire('"dataset_id":\\s*"[^"]*"')
  dates <- extraire('"default.modified":\\s*"[^"]*"')
  if (length(ids) != length(dates)) return(character())
  stats::setNames(substr(dates, 1, 10), ids)
}

MOIS_FR <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août",
             "septembre", "octobre", "novembre", "décembre")

#' « 11 décembre 2026 » (sans dépendre de la langue du serveur)
date_longue <- function(date) {
  d <- as.POSIXlt(as.Date(date))
  paste0(if (d$mday == 1) "1er" else d$mday, " ", MOIS_FR[d$mon + 1], " ", d$year + 1900)
}

#' Date affichée pour une source
#' @keywords internal
date_source <- function(source) {
  if (identical(source$date, "banatic")) {
    return(date_longue(banatic_donnees()$date_export))
  }
  if (!is.null(source$date)) return(source$date)
  tous <- unlist(lapply(Filter(function(s) identical(s$portail, source$portail), sources_donnees()), `[[`, "jeux"))
  dates <- dates_jeux_portail(source$portail, tous)
  dates <- dates[intersect(source$jeux, names(dates))]
  if (length(dates) == 0) "Non disponible pour le moment" else date_longue(max(dates))
}
