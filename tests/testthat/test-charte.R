# Contrôle de la charte rédactionnelle
# Le test signale, dans les chaînes de R/, les tournures repérables
# mécaniquement. Une tournure voulue s'ajoute à EXCEPTIONS_CHARTE, avec la
# raison, après relecture.

MOTIFS_CHARTE <- c(
  "pas … mais"        = "\\bpas\\b[^.;]{0,50}\\bmais\\b",
  "en soi"            = "\\ben soi\\b",
  "mécaniquement"     = "mécaniquement",
  "si bien que"       = "si bien que",
  "mieux vaut"        = "[Mm]ieux vaut",
  "virgule avant et"  = ", et\\b(?! non\\b)",
  "tiret cadratin"    = "\\w — \\w",
  "ans après 0 ou 1"  = "\\b[01](,[0-9]+)? ans\\b"
)

# Chaîne (début suffisant) → raison
EXCEPTIONS_CHARTE <- c(
  "Combien investit-elle, et dans quoi ?" = "titre de tuile, question en deux temps",
  "Comment les fonctions M14, M52 et M71 sont reclassées en M57, et avec" = "énumération déjà close par « et »",
  "Périmètre « Avec la dette »" = "parenthèse technique du mode pro",
  "Nomenclature %s — exercice %s" = "séparateur de titre",
  "%s — %s" = "séparateur de titre"
)

test_that("les textes de l'interface évitent les tics de la charte", {
  racine <- testthat::test_path("..", "..", "R")
  suspects <- character()
  for (f in list.files(racine, pattern = "\\.R$", full.names = TRUE)) {
    p <- utils::getParseData(parse(f, keep.source = TRUE))
    s <- p[p$token == "STR_CONST", c("line1", "text")]
    texte <- substr(s$text, 2, nchar(s$text) - 1)
    excepte <- Reduce(`|`, lapply(names(EXCEPTIONS_CHARTE), function(e) startsWith(texte, e)), FALSE)
    for (m in names(MOTIFS_CHARTE)) {
      i <- which(grepl(MOTIFS_CHARTE[[m]], texte, perl = TRUE) & !excepte)
      suspects <- c(suspects, sprintf("%s:%d [%s] %s", basename(f), s$line1[i], m, substr(texte[i], 1, 100)))
    }
  }
  expect(length(suspects) == 0,
         paste(c("Tournures à relire (charte rédactionnelle) :", suspects), collapse = "\n"))
})
