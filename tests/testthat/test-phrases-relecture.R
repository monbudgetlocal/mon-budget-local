# Phrases reprises après la relecture des textes

test_that("la phrase d'Explorer les comptes a un verbe accordé", {
  col <- list(nom = "Nord")
  f <- function(x, v) format_unite(x, v$unite, "M€")
  lire <- function(id, unite, valeurs, suffixe = "") {
    fiche <- CATALOGUE_VARIABLES[[id]]
    gsub("[\u00a0\u202f]", " ", ex_lecture(list(fiche = fiche, unite = unite, valeurs = valeurs, libelle = paste0(fiche$libelle, suffixe)),
               2024:2025, col, f))
  }
  expect_match(lire("depenses_equipement", "€", c(1e8, 2e8)), "^En 2025, ses dépenses d'équipement s'élèvent à 200,0.M€, en hausse de")
  expect_match(lire("epargne_nette", "€", c(1e6, -2e6)), "son épargne nette s'établit à -2,0")
  expect_match(lire("taux_epargne", "%", c(9, 10.5)), "son taux d'épargne brute s'établit à 10,5 % (9,0 % en 2024).", fixed = TRUE)
  expect_match(lire("encours_dette", "€/hab", c(400, 485), " par habitant"), "l'encours de la dette s'élève à 485 € par habitant")
  expect_match(lire("personnel", "%", c(50, 55), " en % des dépenses de fonctionnement"),
               "ses dépenses de personnel représentent 55,0 % des dépenses de fonctionnement")
  expect_match(lire("rrf", "indice", c(100, 110), " en base 100"), "ses recettes de fonctionnement s'établissent à 110,0 en base 100")
  expect_match(ex_sujet("Transports"), "l'indicateur « Transports »", fixed = TRUE)
})

test_that("un petit montant d'impôt n'est jamais écrit 0,0 M€", {
  expect_equal(il_unite_lisible(4e4, "M€"), "k€")
  expect_equal(il_unite_lisible(900, "M€"), "€")
  expect_equal(il_unite_lisible(5e6, "M€"), "M€")
  expect_equal(il_unite_lisible(5e6, "€"), "€")
  expect_equal(il_unite_lisible(5e6, "Mds€"), "M€")
})

test_that("une part manquante n'affiche pas de phrase à trous", {
  integ <- list(exercice = 2025, part = c(fonctionnement = NA_real_, equipement = NA_real_), nb_communes = 0)
  h <- as.character(ic_carte_integration(list(strate = "Intercommunalité"), list(nom = "Plaine Commune"), integ))
  expect_match(h, "n'est pas disponible|n&#39;est pas disponible")
  expect_no_match(h, "– %")
})
