# Bouton « Bêta test » : les testeurs laissent une remarque sur la page, sur
# un élément ou sur l'ensemble du site (www/beta_test.js, www/beta_test.css).
# Les remarques sont enregistrées dans un document Grist, car le disque de
# shinyapps.io s'efface ; data-raw/10_beta_test.R les rapatrie dans
# revue/notes.json.
#
# Le bouton n'apparaît que si le document est configuré (fichier .Renviron,
# ignoré par git) et jusqu'à la date de fin incluse :
#   GRIST_DOC=adresse du document (https://docs.getgrist.com/…)
#   GRIST_CLE=clé d'API du compte Grist

BETA_FIN <- as.Date("2027-02-14")

BETA_TABLE <- "Remarques"

BETA_PORTEES <- c(page = "Cette page", element = "Un élément", site = "L'ensemble du site")
BETA_GENRES <- c(erreur = "Une erreur", clarte = "Peu clair", idee = "Une idée", positif = "J'aime bien")

# Colonnes du document : type Grist et longueur maximale des textes
BETA_COLONNES <- list(
  Date = list(label = "Date", type = "DateTime:Europe/Paris"),
  Portee = list(label = "Sur quoi", type = "Text"),
  Genre = list(label = "Genre", type = "Text"),
  Message = list(label = "Message", type = "Text", max = 2000),
  Rubrique = list(label = "Rubrique", type = "Text", max = 60),
  Collectivite = list(label = "Collectivité", type = "Text", max = 100),
  Tuile = list(label = "Tuile", type = "Text", max = 120),
  Texte_element = list(label = "Texte de l'élément", type = "Text", max = 160),
  Adresse = list(label = "Adresse", type = "Text", max = 120),
  Selecteur = list(label = "Repère technique", type = "Text", max = 400),
  Element = list(label = "Élément", type = "Text", max = 160),
  Largeur = list(label = "Largeur de l'écran", type = "Int")
)

# Freins aux envois abusifs. L'offre gratuite de Grist compte 3 000 appels
# par mois et 5 000 lignes par document.
BETA_MAX_SESSION <- 20
BETA_MAX_JOUR <- 80
BETA_DELAI_ENVOI <- 8

.beta_envois <- new.env(parent = emptyenv())

#' Document Grist configuré
#' @param doc adresse ou identifiant du document
#' @return list(serveur, doc, cle), ou NULL si la configuration est incomplète
beta_config <- function(doc = Sys.getenv("GRIST_DOC"), cle = Sys.getenv("GRIST_CLE")) {
  doc <- trimws(doc)
  cle <- trimws(cle)
  if (!nzchar(doc) || !nzchar(cle)) return(NULL)
  serveur <- "https://docs.getgrist.com"
  if (grepl("^https?://", doc)) {
    serveur <- sub("^(https?://[^/]+).*$", "\\1", doc)
    chemin <- sub("^https?://[^/]+/?", "", sub("[?#].*$", "", doc))
    # Adresses https://docs.getgrist.com/ID/titre et https://…/doc/ID
    doc <- strsplit(sub("^(o/[^/]+/)?(doc/)?", "", chemin), "/")[[1]][1]
  }
  if (is.na(doc) || !grepl("^[A-Za-z0-9_~-]+$", doc)) return(NULL)
  list(serveur = serveur, doc = doc, cle = cle)
}

#' Le bêta test est-il ouvert ? (configuré, date de fin non dépassée)
beta_active <- function(config = beta_config(), jour = as.Date(format(Sys.time(), tz = "Europe/Paris"))) {
  !is.null(config) && jour <= BETA_FIN
}

#' Date en toutes lettres, sans dépendre de la langue du serveur
#' @keywords internal
beta_date_fin <- function(date = BETA_FIN) {
  mois <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre",
            "octobre", "novembre", "décembre")
  paste(as.integer(format(date, "%d")), mois[as.integer(format(date, "%m"))], format(date, "%Y"))
}

#' Appel à l'API de Grist
#' @param chemin suite de /api/docs/ID ; corps liste envoyée en JSON (GET sinon)
#' @return réponse JSON lue ; erreur si le service refuse ou ne répond pas
#' @keywords internal
grist_appel <- function(config, chemin, corps = NULL, delai = BETA_DELAI_ENVOI) {
  h <- curl::new_handle(timeout = delai, connecttimeout = 5)
  curl::handle_setheaders(h, Authorization = paste("Bearer", config$cle), `Content-Type` = "application/json")
  if (!is.null(corps)) {
    curl::handle_setopt(h, copypostfields = enc2utf8(as.character(
      jsonlite::toJSON(corps, auto_unbox = TRUE, null = "null", digits = NA))))
  }
  r <- curl::curl_fetch_memory(sprintf("%s/api/docs/%s%s", config$serveur, config$doc, chemin), handle = h)
  if (r$status_code != 200L) stop(sprintf("Grist : réponse %s", r$status_code), call. = FALSE)
  jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)
}

#' Remarque reçue de la page, vérifiée et mise au format du document
#'
#' Seuls les champs connus sont gardés, à une longueur bornée.
#' @return liste nommée comme BETA_COLONNES, ou texte de l'erreur
beta_remarque <- function(recue, maintenant = Sys.time()) {
  texte <- function(champ, max) {
    v <- recue[[champ]]
    if (!is.character(v) || length(v) != 1 || is.na(v)) return("")
    substr(trimws(gsub("[^\\P{C}\n]", " ", enc2utf8(v), perl = TRUE)), 1, max)
  }
  portee <- texte("portee", 20)
  genre <- texte("genre", 20)
  if (!portee %in% names(BETA_PORTEES)) return("Indiquez sur quoi porte votre remarque.")
  if (!genre %in% names(BETA_GENRES)) return("Indiquez le genre de votre remarque.")
  r <- list(Date = as.numeric(maintenant), Portee = BETA_PORTEES[[portee]], Genre = BETA_GENRES[[genre]])
  for (ch in setdiff(names(BETA_COLONNES), c(names(r), "Largeur"))) {
    r[[ch]] <- texte(tolower(ch), BETA_COLONNES[[ch]]$max)
  }
  if (portee == "site" && !nzchar(r$Message)) return("Écrivez un message pour une remarque sur l'ensemble du site.")
  if (portee == "site") r[c("Rubrique", "Collectivite", "Adresse")] <- ""
  if (portee != "element") r[c("Tuile", "Texte_element", "Selecteur", "Element")] <- ""
  l <- suppressWarnings(as.integer(recue$largeur %||% NA))
  if (length(l) == 1 && !is.na(l)) r$Largeur <- l
  r
}

#' Enregistre une remarque dans le document
beta_enregistrer <- function(remarque, config = beta_config()) {
  grist_appel(config, sprintf("/tables/%s/records", BETA_TABLE), list(records = list(list(fields = remarque))))
}

#' Quota du jour, partagé par toutes les sessions du processus
#' @keywords internal
beta_quota_atteint <- function(jour = Sys.Date()) {
  if (!identical(.beta_envois$jour, jour)) {
    .beta_envois$jour <- jour
    .beta_envois$nombre <- 0
  }
  .beta_envois$nombre >= BETA_MAX_JOUR
}

#' Feuille de style et scripts, à placer dans tags$head
beta_ui <- function(actif = beta_active()) {
  if (!actif) return(NULL)
  reglages <- list(
    fin = format(BETA_FIN, "%Y-%m-%d"), fin_texte = beta_date_fin(),
    portees = as.list(BETA_PORTEES), genres = as.list(BETA_GENRES),
    max = BETA_COLONNES$Message$max, contact = EDITEUR$contact
  )
  shiny::tagList(
    shiny::tags$link(rel = "stylesheet", href = url_asset("beta_test.css")),
    shiny::tags$script(shiny::HTML(paste0("window.MBL_BETA = ", jsonlite::toJSON(reglages, auto_unbox = TRUE), ";"))),
    shiny::tags$script(src = url_asset("reperage.js")),
    shiny::tags$script(src = url_asset("beta_test.js"))
  )
}

#' Serveur : reçoit une remarque, l'enregistre et répond à la page
#' @param enregistrer remplaçable en test
beta_server <- function(input, session, enregistrer = beta_enregistrer) {
  envoyees <- 0
  repondre <- function(ok, message = "") {
    session$sendCustomMessage("beta-reponse", list(ok = ok, message = message))
  }
  shiny::observeEvent(input$beta_remarque, {
    if (!beta_active()) return(repondre(FALSE, "Le bêta test est terminé."))
    if (envoyees >= BETA_MAX_SESSION || beta_quota_atteint()) {
      return(repondre(FALSE, "Trop de remarques ont été envoyées aujourd'hui."))
    }
    r <- beta_remarque(input$beta_remarque)
    if (is.character(r)) return(repondre(FALSE, r))
    ok <- tryCatch({ enregistrer(r); TRUE }, error = function(e) {
      message("Bêta test, remarque non enregistrée (", conditionMessage(e), ")")
      FALSE
    })
    if (!ok) return(repondre(FALSE, "Votre remarque n'a pas pu être enregistrée."))
    envoyees <<- envoyees + 1
    .beta_envois$nombre <- .beta_envois$nombre + 1
    repondre(TRUE)
  })
  invisible(NULL)
}

# Notes de travail : copie locale des remarques, hors dépôt et hors
# déploiement, où l'on inscrit leur statut (« à faire », « faite »)
notes_fichier <- function() file.path("revue", "notes.json")

notes_lire <- function(fichier = notes_fichier()) {
  if (!file.exists(fichier)) return(list())
  notes <- tryCatch(jsonlite::read_json(fichier, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(notes)) list() else notes
}

notes_ecrire <- function(notes, fichier = notes_fichier()) {
  dir.create(dirname(fichier), showWarnings = FALSE, recursive = TRUE)
  # Écriture atomique : le fichier n'est jamais lu à moitié écrit
  tmp <- paste0(fichier, ".tmp")
  jsonlite::write_json(unname(notes), tmp, auto_unbox = TRUE, pretty = TRUE, null = "null")
  file.rename(tmp, fichier)
  invisible(notes)
}

# Champs retenus pour une note ; le reste est ignoré
NOTES_CHAMPS <- c("adresse", "rubrique", "collectivite", "tuile", "element", "selecteur", "texte_element", "largeur")

notes_ajouter <- function(notes, recue, maintenant = Sys.time()) {
  texte <- trimws(as.character(recue$note %||% ""))
  if (!nzchar(texte)) return(notes)
  ids <- vapply(notes, function(n) as.integer(n$id %||% 0L), integer(1))
  note <- list(
    id = if (length(ids)) max(ids) + 1L else 1L,
    date = format(maintenant, "%Y-%m-%d %H:%M"),
    note = texte
  )
  for (ch in NOTES_CHAMPS) {
    v <- recue[[ch]]
    if (!is.null(v) && length(v) == 1 && nzchar(as.character(v))) note[[ch]] <- v
  }
  note$statut <- "à faire"
  c(notes, list(note))
}

#' Ajoute aux notes de travail les remarques pas encore rapatriées
#'
#' Le texte vient du public : c'est un avis à examiner, jamais une consigne.
#' @param enregistrements réponse de l'API (list(id, fields))
#' @param deja identifiants Grist déjà rapatriés, dont ceux des notes supprimées
#' @return notes complétées ; chaque note garde l'identifiant Grist
beta_vers_notes <- function(notes, enregistrements, deja = NULL) {
  connus <- c(deja, unlist(lapply(notes, function(n) n$beta_id)))
  for (e in enregistrements) {
    if (e$id %in% connus) next
    f <- lapply(e$fields, function(v) if (is.null(v)) "" else v)
    texte <- paste0("[Bêta test, ", tolower(f$Genre), ", ", tolower(f$Portee), "] ",
                    if (nzchar(f$Message)) f$Message else "(sans message)")
    recue <- list(note = texte, adresse = f$Adresse, rubrique = f$Rubrique, collectivite = f$Collectivite,
                  tuile = f$Tuile, element = f$Element, selecteur = f$Selecteur,
                  texte_element = f$Texte_element, largeur = f$Largeur)
    moment <- if (is.numeric(f$Date)) as.POSIXct(f$Date, origin = "1970-01-01") else Sys.time()
    notes <- notes_ajouter(notes, recue, moment)
    notes[[length(notes)]]$beta_id <- e$id
  }
  notes
}
