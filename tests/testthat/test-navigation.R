test_that("l'adresse décrit la page et la rubrique affichées", {
  expect_equal(etat_navigation("accueil"), "#accueil")
  expect_equal(etat_navigation("citoyen", "accueil"), "#citoyen")
  expect_equal(etat_navigation("citoyen", "dette"), "#citoyen/dette")
})

test_that("une adresse est relue en page et rubrique, ou refusée", {
  expect_equal(lire_etat_navigation("#accueil"), list(page = "accueil", rubrique = NULL))
  expect_null(lire_etat_navigation("#exploration"))   # mode fermé (annoncé « bientôt »)
  expect_null(lire_etat_navigation("#exploration/comparer_sante"))
  expect_null(lire_etat_navigation("#pro"))   # mode séparé dans une autre application
  expect_equal(lire_etat_navigation("#citoyen/vue_ensemble"),
               list(page = "citoyen", rubrique = "vue_ensemble"))
  expect_null(lire_etat_navigation(""))
  expect_null(lire_etat_navigation("#inconnu"))
  expect_null(lire_etat_navigation("#citoyen/inexistante"))
  expect_null(lire_etat_navigation("#exploration/dette"))   # rubrique d'un autre mode
  expect_null(lire_etat_navigation("#citoyen/dette/extra"))
})

test_that("chaque état produit une adresse qui se relit à l'identique", {
  for (m in Filter(function(m) m$id %in% MODES_OUVERTS, mbl_modes())) {
    for (r in c("accueil", vapply(m$rubriques(), function(x) x$id, ""))) {
      relu <- lire_etat_navigation(etat_navigation(m$id, r))
      expect_equal(relu, list(page = m$id, rubrique = r))
    }
  }
})
