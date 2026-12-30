# Test de référence : la balance DGFiP doit reproduire au centime le compte
# administratif 2024 de la Ville de Marseille (budget principal).
# Montants relevés dans le CA 2024, II – Présentation générale, B2
# « Équilibre financier – fonctionnement » (page 14 du PDF).
# Interroge l'API DGFiP : ignoré sans accès réseau.

test_that("Marseille 2024 : la balance reproduit le compte administratif au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  balance <- balance_dgfip("211300553", "communes", 2024, dossier_cache = tempfile())
  a <- agregats_fonctionnement(balance)

  expect_identical(a$rrf, 1484492285.09)
  expect_identical(a$drf, 1319741985.35)
  expect_identical(a$epargne_brute, 164750299.74)
  expect_identical(a$charges_financieres, 33935828.20)
})

# Montants relevés dans le CFU 2025, II – Exécution budgétaire, A2.1 et A2.2
# « Dépenses / Recettes de fonctionnement – vue d'ensemble » (pages 22 et 23).
test_that("Marseille 2025 : la balance reproduit le compte financier unique au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  balance <- balance_dgfip("211300553", "communes", 2025, dossier_cache = tempfile())
  a <- agregats_fonctionnement(balance)

  expect_identical(a$rrf, 1496970936.15)
  expect_identical(a$drf, 1387506490.32)
  expect_identical(a$epargne_brute, 109464445.83)
  expect_identical(a$charges_financieres, 34719134.64)
})

# Investissement et dette : montants des agrégats OFGL (base communes, budget
# principal), reproduits au centime. Écarts documentés avec l'annexe B1.2 du
# CA 2024 (encours 1 306 838 509,43 € ; capital 150 870 608,19 €) : voir
# R/agregats_financiers.R.
test_that("Marseille : investissement et dette reproduisent les agrégats OFGL au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  balance <- balances_dgfip("211300553", "communes", 2024:2025, dossier_cache = tempfile())
  a <- agregats_investissement_dette(balance)

  expect_identical(a$depenses_equipement, c(201932457.08, 186158413.55))
  expect_identical(a$subventions_equipement, c(57727759.36, 39387144.55))
  expect_identical(a$encours_dette, c(1307106428.64, 1412918212.01))
  expect_identical(a$capital_rembourse, c(149698608.19, 121757777.20))
  expect_equal(a$capacite_desendettement, c(7.93, 12.91))
})

# Fonctionnement, définition OFGL : agrégats « Recettes de fonctionnement »,
# « Dépenses de fonctionnement » et « Epargne brute » de la base OFGL communes
# (budget principal). L'écart d'épargne brute avec le CA est le produit des
# cessions (775) : 5 185 150 € en 2024, 4 483 988,51 € en 2025.
test_that("Marseille : la définition OFGL reproduit l'épargne brute OFGL au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  balance <- balances_dgfip("211300553", "communes", 2024:2025, dossier_cache = tempfile())
  a <- agregats_fonctionnement(balance, definition = "ofgl")

  expect_identical(a$rrf, c(1432771010.28, 1444660429.04))
  expect_identical(a$drf, c(1273205860.54, 1339679971.72))
  expect_identical(a$epargne_brute, c(159565149.74, 104980457.32))

  d <- agregats_investissement_dette(balance, definition = "ofgl")
  expect_equal(d$capacite_desendettement, c(8.19, 13.46))
})

# Équipement par fonction (balances croisées nature × fonction) : la somme sur
# les fonctions égale l'équipement de la balance ordinaire, subventions
# d'équipement comprises.
test_that("Marseille : l'équipement par fonction retombe sur l'équipement total", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  cache <- tempfile()
  bf <- do.call(rbind, lapply(2024:2025, function(an) balance_fonction_dgfip("211300553", an, cache)))
  p <- equipement_par_fonction(bf)
  a <- agregats_investissement_dette(balances_dgfip("211300553", "communes", 2024:2025, cache))

  expect_equal(as.numeric(tapply(p$montant, p$exercice, sum)),
               a$depenses_equipement + a$subventions_equipement, tolerance = 0)

  top <- top_fonctions_equipement(p, 2024)
  expect_equal(top$libelle, c("Enseignement et formation", "Aménagement du territoire et habitat",
                              "Culture, vie sociale, jeunesse, sports et loisirs", "Sécurité",
                              "Services généraux"))
  expect_identical(top$montant, c(68821508.48, 56109555.31, 38112922.54, 32486620.51, 26175462.68))
  expect_identical(p$montant[p$exercice == 2024 & !p$ventilable], 7873104)
})

# Vue d'ensemble : frais de personnel et DGF égaux aux agrégats OFGL 2024
# (« Frais de personnel », « Dotation globale de fonctionnement »).
test_that("Marseille 2024 : personnel et DGF reproduisent l'OFGL au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  i <- indicateurs_vue_ensemble(balance_dgfip("211300553", "communes", 2024, dossier_cache = tempfile()))
  expect_identical(i$personnel, 753211117.10)
  expect_identical(i$dgf, 240435525.98)
})

# Strate OFGL de Marseille : communes de 100 000 habitants et plus (43 en 2024).
test_that("Marseille 2024 : strate et moyennes OFGL", {
  testthat::skip_if_offline("data.ofgl.fr")

  s <- strate_ofgl("211300553", "communes", 2024)
  expect_equal(s$libelle, "des communes de 100 000 habitants et plus")
  m <- moyennes_strate_ofgl("communes", s, 2024, dossier_cache = tempfile())
  expect_equal(m$nombre, 43)
  expect_equal(round(m$par_habitant[["rrf"]]), 1962)
})

# Impôts et taxes : crédits 73 − débits 739, égal à l'agrégat OFGL
# « Impôts et taxes » au centime.
test_that("Marseille : impôts et taxes reproduisent l'OFGL au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  i <- indicateurs_vue_ensemble(balances_dgfip("211300553", "communes", 2024:2025, tempfile()))
  expect_identical(i$impots_taxes, c(1028133659.39, 1030542337.93))
})

# Recettes & dépenses : les totaux de l'arbre du budget (agrégats OFGL
# recalculés) égalent les agrégats publiés par l'OFGL, au centime.
test_that("Marseille : l'arbre du budget retombe sur les totaux OFGL au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  cache <- tempfile()
  for (an in 2024:2025) {
    a <- arbre_ofgl(balance_dgfip("211300553", "communes", an, cache), profil_ofgl("211300553", "communes", reference_test()))
    attendu <- list(`2024` = c(1432771010.28, 1273205860.54, 223511956.77, 424334377.78),
                    `2025` = c(1444660429.04, 1339679971.72, 251805036.07, 354862136.64))[[as.character(an)]]
    expect_equal(c(total_budget(a, "fonctionnement", "recettes"), total_budget(a, "fonctionnement", "depenses"),
                   total_budget(a, "investissement", "recettes"), total_budget(a, "investissement", "depenses")),
                 attendu, tolerance = 0)
  }
})

# Santé financière : épargne de gestion égale à l'agrégat OFGL « Epargne de
# gestion » (épargne brute hors résultats financier et exceptionnel).
test_that("Marseille : l'épargne de gestion reproduit l'OFGL au centime", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  i <- indicateurs_vue_ensemble(balances_dgfip("211300553", "communes", 2024:2025, tempfile()))
  expect_identical(i$epargne_gestion, c(195740055.24, 138969623.35))
  expect_equal(i$taux_epargne_gestion, c(13.7, 9.6))
})

# Dette : emprunts, intérêts et flux net égaux aux agrégats OFGL
# (« Emprunts hors GAD », « Charges financières », « Flux net de dette »).
test_that("Marseille : emprunts, intérêts et flux net de dette reproduisent l'OFGL", {
  testthat::skip_if_offline("data.economie.gouv.fr")

  i <- indicateurs_vue_ensemble(balances_dgfip("211300553", "communes", 2024:2025, tempfile()))
  expect_identical(i$emprunts, c(152385483.25, 182064253.40))
  expect_identical(i$interets, c(33935828.20, 34719134.64))
  expect_equal(i$flux_net_dette, c(2686875.06, 60306476.20))
  expect_equal(i$annuite, c(183634436.39, 156476911.84))
})
