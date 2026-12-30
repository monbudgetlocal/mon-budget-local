# Téléchargement depuis les portails Opendatasoft (OFGL, DGFiP) : export CSV
# complet d'un jeu, filtré côté serveur (on ne télécharge jamais les
# fichiers nationaux entiers).

PORTAIL_OFGL <- "https://data.ofgl.fr"
PORTAIL_DGFIP <- "https://data.economie.gouv.fr"

#' URL d'export CSV d'un jeu Opendatasoft
#'
#' @param portail URL du portail (PORTAIL_OFGL, PORTAIL_DGFIP)
#' @param jeu identifiant du jeu de données
#' @param select,where,group_by clauses ODSQL facultatives
ods_url_csv <- function(portail, jeu, select = NULL, where = NULL, group_by = NULL) {
  parametres <- c(delimiter = ";", select = select, where = where, group_by = group_by)
  requete <- paste0(
    names(parametres), "=", vapply(parametres, utils::URLencode, "", reserved = TRUE),
    collapse = "&"
  )
  paste0(portail, "/api/explore/v2.1/catalog/datasets/", jeu, "/exports/csv?", requete)
}

# Les champs vides restent des chaînes vides ("") : c'est à l'appelant de
# les interpréter.
lire_csv_ods <- function(fichier) {
  utils::read.csv(fichier, sep = ";", colClasses = "character", fileEncoding = "UTF-8-BOM",
                  check.names = FALSE, na.strings = character())
}

# Délai maximal d'une requête (secondes). L'application tourne dans un seul
# processus R : une requête bloquée bloquerait tous les visiteurs.
DELAI_REQUETE_ODS <- 45

# Pannes des portails, partagées par toutes les sessions du processus : un
# message dit au visiteur que la source ne répond pas (message_indisponible).
.etat_sources <- new.env(parent = emptyenv())

#' Note qu'un portail n'a pas répondu (erreur réseau, quota, erreur serveur)
#' @keywords internal
signaler_panne_source <- function(url) {
  .etat_sources$panne <- Sys.time()
  .etat_sources$portail <- sub("^(https?://[^/]+).*$", "\\1", url)
}

#' Une source a-t-elle été en panne dans les dernières minutes ?
#' @keywords internal
panne_source_recente <- function(minutes = 5) {
  p <- .etat_sources$panne
  !is.null(p) && difftime(Sys.time(), p, units = "mins") < minutes
}

#' Réponse HTTP passagère : quota dépassé ou serveur indisponible
#' @keywords internal
statut_passager <- function(code) code %in% c(0L, 408L, 429L, 500L, 502L, 503L, 504L)

#' Exporte un jeu Opendatasoft en CSV (toutes colonnes en caractères)
#'
#' Une seconde tentative est faite après une erreur passagère (réseau, quota,
#' serveur) ; un second échec est signalé (signaler_panne_source) puis remonté.
#' @inheritParams ods_url_csv
#' @return data.frame, colonnes en caractères (les nombres gardent le point
#'   décimal de l'API ; à convertir par l'appelant)
ods_csv <- function(portail, jeu, select = NULL, where = NULL, group_by = NULL) {
  url <- ods_url_csv(portail, jeu, select, where, group_by)
  fichier <- tempfile(fileext = ".csv")
  on.exit(unlink(fichier))
  for (tentative in 1:2) {
    r <- tryCatch(curl::curl_fetch_disk(url, fichier, handle = poignee_ods()),
                  error = function(e) list(status_code = 0L))
    if (identical(as.integer(r$status_code), 200L)) return(lire_csv_ods(fichier))
    if (!statut_passager(as.integer(r$status_code))) break
    if (tentative == 1) Sys.sleep(1)
  }
  if (statut_passager(as.integer(r$status_code))) signaler_panne_source(url)
  stop(sprintf("Portail %s : réponse %s pour le jeu %s", portail, r$status_code, jeu), call. = FALSE)
}

#' Réglages communs des requêtes : délai maximal, HTTP/1.1 (en HTTP/2, curl
#' rejette un en-tête mal formé du portail DGFiP)
#' @keywords internal
poignee_ods <- function() {
  curl::new_handle(timeout = DELAI_REQUETE_ODS, connecttimeout = 15, http_version = 2L)
}

#' Table lue dans le cache, ou téléchargée puis gardée
#'
#' Passé le délai de validité, la table est redemandée ; si le portail ne
#' répond pas, la copie gardée sert encore. Une table vide n'est pas gardée.
#' @param fichier fichier .rds du cache
#' @param telecharger fonction sans argument renvoyant un data.frame
#' @param jours durée de validité de la copie
table_gardee <- function(fichier, telecharger, jours = 30) {
  copie <- if (file.exists(fichier)) readRDS(fichier)
  if (!is.null(copie) && difftime(Sys.time(), file.mtime(fichier), units = "days") < jours) return(copie)
  res <- tryCatch(telecharger(), error = function(e) if (is.null(copie)) stop(e) else NULL)
  if (is.null(res) || nrow(res) == 0) return(copie %||% res)
  dir.create(dirname(fichier), recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Absence de données confirmée par le portail (réponse vide, sans erreur)
#'
#' Notée à côté du fichier de cache attendu pour ne pas redemander à chaque
#' consultation des données qui n'existent pas (comptes antérieurs à la
#' création d'une collectivité). Revérifiée après 90 jours.
#' @keywords internal
absence_notee <- function(fichier, jours = 90) {
  age <- as.numeric(difftime(Sys.time(), file.mtime(paste0(fichier, ".vide")), units = "days"))
  !is.na(age) & age < jours
}

#' @keywords internal
noter_absence <- function(fichier) {
  dir.create(dirname(fichier), recursive = TRUE, showWarnings = FALSE)
  writeLines("Aucune donnée publiée", paste0(fichier, ".vide"))
}

#' Plusieurs exports CSV téléchargés simultanément
#'
#' @param urls URL construites par ods_url_csv()
#' @return liste de data.frame dans l'ordre des URL ; NULL pour un
#'   téléchargement en échec
#' @param par_lot nombre maximal de téléchargements simultanés (au-delà, le
#'   portail DGFiP rejette les requêtes)
ods_csv_simultanes <- function(urls, par_lot = 5) {
  fichiers <- vapply(seq_along(urls), function(i) tempfile(fileext = ".csv"), "")
  on.exit(unlink(fichiers))
  telecharger <- function(i) {
    lots <- split(i, ceiling(seq_along(i) / par_lot))
    do.call(rbind, lapply(lots, function(j) {
      curl::multi_download(urls[j], fichiers[j], progress = FALSE, http_version = 2L,
                           timeout = DELAI_REQUETE_ODS, connecttimeout = 15)
    }))
  }
  reussi <- function(e) isTRUE(e$success) && identical(as.integer(e$status_code), 200L)
  etat <- telecharger(seq_along(urls))
  # Seconde tentative pour les échecs passagers (quota, réseau, serveur)
  code <- function(e) if (is.na(e$status_code)) 0L else as.integer(e$status_code)
  a_refaire <- which(vapply(seq_along(urls), function(i) {
    !reussi(etat[i, ]) && statut_passager(code(etat[i, ]))
  }, logical(1)))
  if (length(a_refaire) > 0) {
    Sys.sleep(1)
    unlink(fichiers[a_refaire])
    etat[a_refaire, ] <- telecharger(a_refaire)
    encore <- a_refaire[!vapply(a_refaire, function(i) reussi(etat[i, ]), logical(1))]
    if (length(encore) > 0) signaler_panne_source(urls[encore[1]])
  }
  lapply(seq_along(urls), function(i) if (reussi(etat[i, ])) lire_csv_ods(fichiers[i]))
}
