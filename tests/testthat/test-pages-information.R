test_that("les pages d'information ont une adresse", {
  for (p in PAGES_INFORMATION) {
    expect_equal(lire_etat_navigation(paste0("#", p)), list(page = p, rubrique = NULL))
    expect_equal(etat_navigation(p), paste0("#", p))
    expect_null(lire_etat_navigation(paste0("#", p, "/dette")))
  }
  expect_setequal(names(LIBELLES_INFORMATION), PAGES_INFORMATION)
})

test_that("une identité incomplète est signalée", {
  complet <- list(non_professionnel = FALSE, nom = "Nom d'essai", adresse = "1 rue d'Essai", telephone = "00", contact = "essai@example.org")
  expect_length(champs_editeur_manquants(complet), 0)
  expect_equal(champs_editeur_manquants(list(non_professionnel = TRUE)), "contact")
  expect_equal(champs_editeur_manquants(modifyList(complet, list(nom = " "))), "nom")
  expect_match(as.character(mentions_editeur(list(non_professionnel = FALSE))), "À compléter")
  expect_match(as.character(mentions_editeur(complet)), "Nom d&#39;essai|Nom d'essai")
  # Non professionnel : le nom s'affiche s'il est donné, jamais les coordonnées
  nomme <- as.character(mentions_editeur(modifyList(complet, list(non_professionnel = TRUE))))
  expect_match(nomme, "article 1-1")
  expect_match(nomme, "Nom d")
  expect_no_match(nomme, "1 rue d")
  sans_nom <- as.character(mentions_editeur(list(non_professionnel = TRUE, contact = "essai@example.org")))
  expect_match(sans_nom, "son identité est connue de l'hébergeur|son identité est connue de l&#39;hébergeur")
})

test_that("le retour des lecteurs suit le contact renseigné", {
  expect_null(lien_retour("Avis", contact = NULL))
  courriel <- as.character(lien_retour("Avis", contact = "essai@example.org"))
  expect_match(courriel, "mailto:essai@example.org", fixed = TRUE)
  expect_match(courriel, "mbl-retour-lecteur", fixed = TRUE)
  expect_no_match(as.character(lien_retour("Avis", contact = "https://example.org/f")), "mbl-retour-lecteur", fixed = TRUE)
})

test_that("la page de méthode reprend les seuils et les exercices de l'application", {
  html <- as.character(page_methode("s"))
  expect_match(html, DEPOT_CODE, fixed = TRUE)
  expect_match(html, "sous 15 % des recettes et l'alerte sous 10 %", fixed = TRUE)
  expect_match(html, "9 et 12 ans pour les communes", fixed = TRUE)
  expect_match(html, "8 et 10 ans pour les départements", fixed = TRUE)
  expect_match(html, "en 2010 pour les communes", fixed = TRUE)
  # Phrases qui regroupent plusieurs types de collectivités
  expect_equal(SEUILS_DESENDETTEMENT$Commune, SEUILS_DESENDETTEMENT$`Intercommunalité`)
  expect_equal(SEUILS_DESENDETTEMENT$Commune, SEUILS_DESENDETTEMENT$`Région`)
  expect_equal(debut_balances("gfp"), debut_balances("departements"))
})

test_that("les dates des sources s'affichent, même portail muet", {
  expect_equal(date_longue("2026-12-01"), "1er décembre 2026")
  expect_equal(date_longue("2026-07-29"), "29 juillet 2026")
  panne <- function(portail, jeux) stop("réseau")
  expect_length(dates_jeux_portail("https://exemple.test", "a", lire = panne), 0)
  ok <- function(portail, jeux) c(a = "2026-01-02")
  expect_equal(dates_jeux_portail("https://exemple.test", "a", lire = ok), c(a = "2026-01-02"))
  # gardée en mémoire : le portail n'est pas redemandé
  expect_equal(dates_jeux_portail("https://exemple.test", "a", lire = panne), c(a = "2026-01-02"))
})
