# Population de chaque exercice : les montants par habitant d'une année sont
# divisés par la population de cette année

test_that("chaque exercice reçoit sa population, l'année la plus proche à défaut", {
  ind <- data.frame(exercice = 2014:2018, encours_dette = 1000)
  pops <- data.frame(exercice = c(2016, 2017, 2018), population = c(10, 20, 25), source = "OFGL")
  r <- ajouter_populations(ind, pops)
  expect_equal(r$population, c(10, 10, 10, 20, 25))
  expect_equal(r$population_estimee, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(ajouter_populations(ind, NULL, repli = 7)$population, rep(7, 5))
  expect_equal(par_habitant(r$encours_dette, r$population), c(100, 100, 100, 50, 40))
  # Historique sans colonne population : repli sur le référentiel
  expect_equal(population_de(ind, list(population = 50)), rep(50, 5))
  expect_equal(population_de(r, list(population = 50)), c(10, 10, 10, 20, 25))
})

test_that("les comptes individuels DGFiP sont filtrés selon la famille", {
  expect_equal(filtre_comptes_individuels("communes", "211300553", "13055"), "dep='013' and icom='055'")
  expect_equal(filtre_comptes_individuels("communes", "1", "97411"), "dep='974' and icom='11'")
  expect_equal(filtre_comptes_individuels("gfp", "200046977"), "siren=200046977")
  expect_equal(filtre_comptes_individuels("departements", "1", "33"), "dep='033'")
  expect_null(filtre_comptes_individuels("regions", "1", "84"))
})

test_that("Explorer et Dette divisent chaque année par sa population", {
  ind <- data.frame(exercice = 2023:2024, depenses_equipement = c(100, 100), population = c(10, 20))
  sv <- serie_variable("depenses_equipement", "habitant", ind, NULL, ind$population)
  expect_equal(sv$valeurs, c(10, 5))
  sv <- serie_variable("depenses_equipement", "montant", ind,
                       data.frame(exercice = 2023:2024, depenses_equipement = c(3, 3)), ind$population)
  expect_equal(sv$strate, c(30, 60))                     # moyenne ramenée à la population de l'année
})
