test_that("le libellé citoyen d'un compte suit le sens de sa nomenclature", {
  expect_equal(libelle_compte("741", "M57"), "Dotation globale de fonctionnement de l'État (DGF)")
  # 755 : pénalités en M57, excédents des budgets annexes en M14
  expect_equal(libelle_compte(c("755", "755"), c("M57", "M14")),
               c("Pénalités perçues", "Excédents des budgets annexes"))
  # 735 : fraction de TVA en M57, taxes sur l'énergie en M14 et M52
  expect_match(libelle_compte("735", "M57A"), "TVA")
  expect_match(libelle_compte("735", "M52"), "énergie")
  # 732 : droits de mutation en M52, TICPE en M71
  expect_match(libelle_compte("732", "M52"), "mutation")
  expect_match(libelle_compte("732", "M71"), "TICPE")
  # À défaut de libellé citoyen spécifique : base M57, puis « Compte NNN »
  expect_equal(libelle_compte("641", "M14"), "Salaires du personnel")
  expect_equal(libelle_compte("999", "M57"), "Compte 999")
  expect_equal(libelle_compte("641", "M4"), "Salaires du personnel")
})

test_that("le libellé officiel vient du plan de comptes de la nomenclature", {
  expect_equal(libelle_compte("735", "M57", "officiel"), "Fraction de TVA")
  expect_equal(libelle_compte("741", "M57", "officiel"), "D.G.F.")
  expect_equal(libelle_compte("755", "M14", "officiel"),
               "Excédent ou déficit des budgets annexes à caractère administratif")
  expect_equal(libelle_compte("732", "M52", "officiel"), "Droits d'enregistrement et taxes d'urbanisme")
  expect_true(is.na(libelle_compte("706", "M4", "officiel")))
})

test_that("chaque libellé citoyen spécifique porte sur un compte du plan officiel", {
  for (n in names(LIBELLES_COMPTES_SPECIFIQUES)) {
    codes <- names(LIBELLES_COMPTES_SPECIFIQUES[[n]])
    expect_true(all(codes %in% names(COMPTES_OFFICIELS[[n]])), info = n)
  }
})

test_that("en investissement, un compte pris à contre-sens décrit l'opération inverse", {
  expect_equal(libelle_compte("164", "M57", section = "investissement", sens = "recettes"),
               "Emprunts auprès des banques")
  expect_equal(libelle_compte("164", "M57", section = "investissement", sens = "depenses"),
               "Emprunts bancaires remboursés")
  expect_equal(libelle_compte("274", "M14", section = "investissement", sens = "recettes"),
               "Remboursements des prêts accordés")
  expect_equal(libelle_compte("231", "M52", section = "investissement", sens = "recettes"),
               "Travaux en cours : remboursements et régularisations")
  # Fonctionnement : inchangé
  expect_equal(libelle_compte("641", "M57", section = "fonctionnement", sens = "depenses"),
               "Salaires du personnel")
})

test_that("les comptes génériques M71 ont un libellé officiel", {
  for (c3 in c("626", "681", "706", "768", "131", "231", "261")) {
    expect_false(is.na(libelle_compte(c3, "M71", "officiel")), info = c3)
  }
  expect_equal(libelle_compte("651", "M71"), "Aides versées aux personnes (stagiaires, apprentis, étudiants…)")
})
