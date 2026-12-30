# Bêta test : R/beta_test.R

config_test <- list(serveur = "https://exemple.test", doc = "abc", cle = "k")
recue_test <- function(...) utils::modifyList(list(
  portee = "page", genre = "erreur", message = "", adresse = "#citoyen/dette", rubrique = "dette",
  collectivite = "Nice", largeur = 1200L), list(...))

test_that("beta_config() lit l'identifiant dans l'adresse du document", {
  expect_null(beta_config("", "k"))
  expect_null(beta_config("abc", ""))
  expect_null(beta_config("https://docs.getgrist.com/", "k"))
  expect_equal(beta_config("abcDEF123", "k")$doc, "abcDEF123")
  expect_equal(beta_config("https://docs.getgrist.com/abcDEF123/Remarques/p/1?x=2", "k"),
               list(serveur = "https://docs.getgrist.com", doc = "abcDEF123", cle = "k"))
  expect_equal(beta_config("https://docs.getgrist.com/doc/abcDEF123", "k")$doc, "abcDEF123")
  expect_equal(beta_config("https://equipe.getgrist.com/o/docs/abcDEF123/titre", "k")$doc, "abcDEF123")
})

test_that("le bêta test s'arrête après la date de fin et sans configuration", {
  expect_true(beta_active(config_test, BETA_FIN))
  expect_false(beta_active(config_test, BETA_FIN + 1))
  expect_false(beta_active(NULL, BETA_FIN))
  expect_equal(beta_date_fin(), "14 février 2027")
  expect_null(beta_ui(FALSE))
  expect_match(as.character(beta_ui(TRUE)), "beta_test.js", fixed = TRUE)
  # La clé ne doit jamais atteindre la page
  expect_false(grepl("GRIST|cle", as.character(beta_ui(TRUE))))
})

test_that("beta_remarque() vérifie et borne ce qui vient de la page", {
  r <- beta_remarque(recue_test(message = strrep("a", 5000), inconnu = "x"))
  expect_equal(nchar(r$Message), 2000)
  expect_equal(r$Portee, "Cette page")
  expect_equal(r$Collectivite, "Nice")
  expect_true(all(names(r) %in% names(BETA_COLONNES)))
  expect_type(beta_remarque(recue_test(genre = "autre")), "character")
  expect_type(beta_remarque(recue_test(portee = NULL)), "character")
  expect_type(beta_remarque(recue_test(portee = "site")), "character")
  expect_equal(beta_remarque(recue_test(portee = "site", message = "Bravo"))$Collectivite, "")
  expect_equal(beta_remarque(recue_test(message = list("a", "b")))$Message, "")
  expect_equal(beta_remarque(recue_test(message = "ligne 1\nligne 2\a"))$Message, "ligne 1\nligne 2")
})

test_that("les remarques rejoignent les notes de travail une seule fois", {
  e <- list(list(id = 7L, fields = beta_remarque(recue_test(message = "Illisible"))),
            list(id = 8L, fields = beta_remarque(recue_test())))
  notes <- beta_vers_notes(list(), e)
  expect_length(notes, 2)
  expect_equal(notes[[1]]$note, "[Bêta test, une erreur, cette page] Illisible")
  expect_equal(notes[[1]]$adresse, "#citoyen/dette")
  expect_match(notes[[2]]$note, "(sans message)", fixed = TRUE)
  expect_length(beta_vers_notes(notes, e), 2)
  # Note supprimée du fichier : elle ne revient pas
  expect_length(beta_vers_notes(notes[1], e, deja = 7:8), 1)
  fichier <- file.path(tempfile(), "notes.json")
  notes_ecrire(notes, fichier)
  expect_equal(notes_lire(fichier)[[1]]$note, notes[[1]]$note)
  expect_length(beta_vers_notes(notes_lire(fichier), e), 2)
})

test_that("le bandeau et les mentions suivent l'état du bêta test", {
  expect_match(as.character(bandeau_beta(TRUE)), "bt-ouvrir", fixed = TRUE)
  # Pendant le bêta test, ni le bandeau ni le pied de page n'ouvrent un courriel
  for (h in list(bandeau_beta(TRUE), pied_de_page(TRUE))) {
    expect_match(as.character(h), "bt-ouvrir", fixed = TRUE)
    expect_no_match(as.character(h), "mailto:", fixed = TRUE)
  }
  expect_match(as.character(pied_de_page(FALSE)), "mailto:", fixed = TRUE)
  expect_match(as.character(bandeau_beta(FALSE)), "mailto:", fixed = TRUE)
  expect_match(as.character(page_mentions(beta = TRUE)), "Grist Labs", fixed = TRUE)
  expect_false(grepl("Grist Labs", as.character(page_mentions(beta = FALSE)), fixed = TRUE))
})
