# Remarques du bêta test (document Grist, voir R/beta_test.R)
#
#   Rscript data-raw/10_beta_test.R --preparer   # une fois : crée la table
#   Rscript data-raw/10_beta_test.R              # rapatrie les remarques
#
# Les remarques rejoignent revue/notes.json, fichier de travail local.
# Relancer le script n'ajoute que les nouvelles. Le document Grist
# n'est jamais modifié ; il s'exporte aussi en Excel ou en CSV depuis Grist.

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

config <- beta_config()
if (is.null(config)) stop("GRIST_DOC et GRIST_CLE sont à remplir dans le fichier .Renviron du projet.")

if ("--preparer" %in% commandArgs(trailingOnly = TRUE)) {
  tables <- vapply(grist_appel(config, "/tables", delai = 30)$tables, `[[`, "", "id")
  if (BETA_TABLE %in% tables) {
    message(sprintf("La table %s existe déjà.", BETA_TABLE))
  } else {
    colonnes <- lapply(names(BETA_COLONNES), function(id) {
      list(id = id, fields = list(label = BETA_COLONNES[[id]]$label, type = BETA_COLONNES[[id]]$type))
    })
    grist_appel(config, "/tables", list(tables = list(list(id = BETA_TABLE, columns = colonnes))), delai = 30)
    message(sprintf("Table %s créée. Le bouton « Bêta test » apparaîtra au prochain lancement.", BETA_TABLE))
  }
} else {
  recues <- grist_appel(config, sprintf("/tables/%s/records", BETA_TABLE), delai = 30)$records
  notes <- notes_lire()
  if (length(notes) == 0 && file.exists(notes_fichier()) && file.size(notes_fichier()) > 4) {
    stop("revue/notes.json est illisible : rien n'a été modifié.")
  }
  # Identifiants déjà rapatriés : une note supprimée ne revient pas
  suivi <- file.path(dirname(notes_fichier()), "beta_rapatriees.json")
  deja <- if (file.exists(suivi)) jsonlite::read_json(suivi, simplifyVector = TRUE)
  completes <- beta_vers_notes(notes, recues, deja)
  nouvelles <- length(completes) - length(notes)
  if (nouvelles > 0) notes_ecrire(completes)
  dir.create(dirname(suivi), showWarnings = FALSE)
  jsonlite::write_json(union(deja, vapply(recues, function(r) as.integer(r$id), 1L)), suivi)
  message(sprintf("%d remarques dans Grist, dont %d nouvelles ajoutées à revue/notes.json.", length(recues), nouvelles))
}
