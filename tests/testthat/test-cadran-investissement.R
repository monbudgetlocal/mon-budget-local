# Calculs des dépenses d'investissement (partagés avec Mon budget pro) : R/cadran_investissement.R

ligne_inv <- function(exercice, compte, sens, montant, fonction = "01", nomenclature = "M57",
                      operation = "reel", type_budget = "principal") {
  data.frame(siren = "1", exercice = exercice, budget = "b", type_budget = type_budget, libelle_budget = "",
             nomenclature = nomenclature, compte = compte, fonction = fonction, operation = operation, sens = sens,
             montant = montant, source = "test", stringsAsFactors = FALSE)
}

# Deux exercices : bâtiments scolaires, voirie, subvention versée, avance
# remboursée, prêt, capital remboursé et opérations exclues
balance_inv_test <- function() {
  rbind(
    ligne_inv(2024, "21312", "debit", 100, "212"), ligne_inv(2025, "21312", "debit", 150, "212"),
    ligne_inv(2024, "2315", "debit", 80, "843"), ligne_inv(2025, "2315", "debit", 60, "843"),
    ligne_inv(2024, "204142", "debit", 20, "51"), ligne_inv(2025, "204142", "debit", 30, "51"),
    ligne_inv(2024, "2324", "debit", 5, "51"),
    ligne_inv(2025, "238", "credit", 10, "843"),
    ligne_inv(2024, "274", "debit", 7), ligne_inv(2025, "274", "debit", 3),
    ligne_inv(2024, "2768", "debit", 99),                                   # exclu (OFGL)
    ligne_inv(2024, "1641", "debit", 40), ligne_inv(2025, "1641", "debit", 45),
    ligne_inv(2024, "16449", "debit", 500),                                 # gestion active de la dette
    ligne_inv(2024, "1641", "credit", 300),                                 # emprunt (recette)
    ligne_inv(2024, "1311", "credit", 50),                                  # subvention reçue (recette)
    ligne_inv(2024, "21312", "debit", 999, "212", operation = "ordre"),
    ligne_inv(2024, "21312", "debit", 999, "212", type_budget = "annexe"),
    ligne_inv(2023, "21312", "debit", 999, "212", nomenclature = "M14"),
    ligne_inv(2024, "6411", "debit", 999, "212")                            # fonctionnement
  )
}

test_that("les périmètres emboîtés suivent les définitions OFGL", {
  b <- balance_inv_test()
  total <- function(perimetre) tapply(montants_investissement(b, perimetre)$montant,
                                      montants_investissement(b, perimetre)$exercice, sum)
  expect_equal(as.numeric(total("equipement")), c(100 + 80 + 20 + 5, 150 + 60 + 30 - 10))
  expect_equal(as.numeric(total("hors_dette")), c(205 + 7, 230 + 3))
  expect_equal(as.numeric(total("avec_dette")), c(212 + 40, 233 + 45))
  # Cohérence avec les agrégats d'investissement (équipement + subventions)
  a <- agregats_investissement_dette(b[b$nomenclature == "M57", ])
  expect_equal(as.numeric(total("equipement")), a$depenses_equipement[a$exercice >= 2024] +
                 a$subventions_equipement[a$exercice >= 2024])
  expect_error(montants_investissement(b, "H2"), "Périmètre")
})

test_that("chapitres et libellés des comptes d'investissement", {
  expect_equal(chapitre_investissement(c("21312", "204142", "2324", "2315", "238", "4581", "4811", "1641")),
               c("21", "204", "204", "23", "23", "45", "481", "16"))
  expect_equal(chapitre_compte("2031", "investissement"), "20")
  expect_equal(libelle_poste(c("204", "21"), "chapitre"), c("Subventions d'équipement versées", "Immobilisations corporelles"))
  expect_equal(libelle_poste("213", "3"), "Constructions")
  # Libellés du plan M57, précédés de celui du parent à partir de 4 chiffres
  expect_equal(libelle_poste("21312", "compte"), "Bâtiments publics · Bâtiments scolaires")
  expect_equal(libelle_poste("2188", "4"), "Autres immobilisations corporelles · Autres")
  expect_equal(libelle_poste("204142", "compte"),
               "Subventions d'équipement aux organismes publics · Communes (subdivision)")
  expect_equal(libelle_poste("204", "3"), "Subventions d'équipement versées")
  # Fonctionnement inchangé
  expect_equal(libelle_poste("011", "chapitre"), "Charges à caractère général")
  m <- montants_investissement(balance_inv_test())
  expect_setequal(unique(m$chapitre), c("21", "23", "204", "27"))
  expect_equal(m$montant[m$compte == "238"], -10)
})

test_that("le cadran par nature : postes, contributions et descente", {
  m <- montants_investissement(balance_inv_test())
  d <- donnees_cadran(m, 2024, 2025, "chapitre", seuil = 0)
  expect_equal(attr(d, "total0"), 212)
  expect_equal(sum(d$contribution), attr(d, "taux_total"))
  expect_equal(d$v1[d$code == "23"], 50)        # 60 − 10 d'avance remboursée
  # Un seul compte dans le chapitre 21 : la descente va jusqu'au compte
  expect_equal(maille_utile(m, list(list(maille = "chapitre", code = "21")), "2"), "compte")
})

test_that("le cadran par fonction : fonctions, croisement par chapitre d'investissement", {
  m <- montants_investissement_fonction(balance_inv_test())
  expect_equal(sum(m$montant[m$exercice == 2024]), 212)
  expect_setequal(unique(m$nature), c("21", "23", "204", "27"))
  d <- donnees_cadran(filtrer_nature(m, "21"), 2024, 2025, "chapitre", seuil = 0, axe = "fonction")
  expect_equal(d$code, "2")
  expect_equal(natures_presentes(m)[["21"]], "21 Immobilisations corporelles")
})
