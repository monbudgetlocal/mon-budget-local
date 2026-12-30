# Données BANATIC fictives : une métropole, une communauté de communes, des
# syndicats ; une commune isolée
banatic_test <- function() {
  groupements <- data.frame(
    siren = c("200000001", "200000002", "250000001", "250000002", "250000003", "200000009"),
    nom = c("Métropole test", "CC test", "SIVU des écoles", "SM de l'eau", "SM du parc", "EPT test"),
    nature = c("METRO", "CC", "SIVU", "SMO", "SMO", "EPT"),
    financement = c("FPU", "FISCADD", "CBUDG", "CBUDG", "CBUDG", "FISCADD"),
    nb_membres = c(3L, 2L, 2L, 3L, 2L, 2L),
    stringsAsFactors = FALSE)
  adhesions <- data.frame(
    groupement = c("200000001", "200000001", "200000001", "200000002", "200000002",
                   "250000001", "250000001", "250000002", "250000002", "250000002",
                   "250000003", "250000003", "200000009"),
    membre = c("210000001", "210000002", "210000003", "210000004", "210000005",
               "210000004", "210000005", "200000001", "200000002", "220000001",
               "220000001", "230000001", "210000004"),
    categorie = c(rep("commune", 7), "groupement", "groupement", "personne morale",
                  "personne morale", "personne morale", "commune"),
    stringsAsFactors = FALSE)
  list(groupements = groupements, adhesions = adhesions, date_export = as.Date("2026-11-17"))
}

test_that("une commune : son EPCI à fiscalité propre et ses syndicats", {
  x <- intercommunalite("210000004", "Commune", banatic_test())
  expect_equal(x$epci$nom, "CC test")
  expect_equal(x$epci$libelle, "Communauté de communes")
  # L'établissement territorial passe avant les syndicats
  expect_equal(x$syndicats$nom, c("EPT test", "SIVU des écoles"))
  expect_equal(x$via_epci, 1L)
  m <- intercommunalite("210000001", "Commune", banatic_test())
  expect_equal(m$epci$nom, "Métropole test")
  expect_equal(nrow(m$syndicats), 0)
  expect_equal(m$via_epci, 1L)
  isolee <- intercommunalite("219999999", "Commune", banatic_test())
  expect_null(isolee$epci)
})

test_that("un EPCI : ses communes et ses syndicats ; un département : ses syndicats", {
  x <- intercommunalite("200000001", "Intercommunalité", banatic_test())
  expect_equal(x$nb_communes, 3L)
  expect_equal(x$groupement$libelle, "Métropole")
  expect_equal(x$syndicats$nom, "SM de l'eau")
  d <- intercommunalite("220000001", "Département", banatic_test())
  expect_equal(d$syndicats$nom, c("SM de l'eau", "SM du parc"))
  expect_null(intercommunalite("1", "Commune", NULL))
})

test_that("la tuile renvoie vers la rubrique, sauf pour une région ou un département", {
  ns <- shiny::NS("t")
  com <- as.character(ve_carte_intercommunalite(ns, intercommunalite("210000004", "Commune", banatic_test()), NULL))
  expect_match(com, "CC test", fixed = TRUE)
  expect_match(com, "Membre de 2 syndicats ou groupements", fixed = TRUE)
  expect_match(com, "intercommunalite", fixed = TRUE)
  expect_match(com, "fiscalité additionnelle", fixed = TRUE)
  epci <- as.character(ve_carte_intercommunalite(ns, intercommunalite("200000001", "Intercommunalité", banatic_test()), NULL))
  expect_match(epci, "3 communes", fixed = TRUE)
  dep <- as.character(ve_carte_intercommunalite(ns, intercommunalite("220000001", "Département", banatic_test()), NULL))
  expect_match(dep, "2 syndicats", fixed = TRUE)
  expect_match(dep, "ve-carte--fixe", fixed = TRUE)
  expect_match(dep, ">Coopérations<", fixed = TRUE)
  expect_false(grepl(">Intercommunalité<", dep, fixed = TRUE))
  expect_match(com, ">Intercommunalité<", fixed = TRUE)
  expect_false(grepl("intercommunalite'", dep, fixed = TRUE))
  expect_false(grepl("ve-aller", dep, fixed = TRUE))
  isolee <- as.character(ve_carte_intercommunalite(ns, intercommunalite("219999999", "Commune", banatic_test()), NULL))
  expect_match(isolee, "aucune intercommunalité", fixed = TRUE)
  m <- as.character(ve_carte_intercommunalite(ns, intercommunalite("210000001", "Commune", banatic_test()), NULL))
  expect_match(m, "La commune n'est membre d'aucun syndicat en direct.", fixed = TRUE)
  expect_match(m, "Son intercommunalité adhère aussi pour elle à 1 syndicat.", fixed = TRUE)
  expect_null(ve_carte_intercommunalite(ns, NULL, NULL))
})

test_that("la rubrique Intercommunalité est sans objet pour les régions et départements", {
  r <- Filter(function(x) x$id == "intercommunalite", mod_citoyen_rubriques())[[1]]
  expect_false(isTRUE(r$en_developpement))
  expect_identical(r$module$server, mod_intercommunalite_server)
  expect_setequal(r$sans_objet, c("Région", "Département"))
  expect_true(file.exists(testthat::test_path("..", "..", "data-raw", "banatic.rds")))
})

test_that("un mode de financement inconnu n'affiche rien (pas de « NA »)", {
  expect_equal(financement_fp("FPU"), "fiscalité professionnelle unique")
  expect_length(financement_fp(NA), 0)
  expect_length(financement_fp(""), 0)
})
