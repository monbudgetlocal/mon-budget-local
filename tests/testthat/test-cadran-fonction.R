# Cadran par fonction (mode pro et Explorateur·ice) : R/cadran_fonction.R

ligne_fonction <- function(exercice, compte, fonction, sens, montant, siren = "1", nomenclature = "M57",
                           operation = "reel", type_budget = "principal") {
  data.frame(siren = siren, exercice = exercice, budget = "b", type_budget = type_budget, libelle_budget = "",
             nomenclature = nomenclature, compte = compte, fonction = fonction, operation = operation, sens = sens,
             montant = montant, source = "test", stringsAsFactors = FALSE)
}

# Deux exercices : personnel des écoles (212) et de l'action sociale (4213),
# subvention ASE (65 en 4213), intérêts non ventilables, un retraitement
# Klopfer H2 (6583) et une atténuation (6419)
balance_fonction_test <- function() {
  rbind(
    ligne_fonction(2024, "64111", "212", "debit", 100), ligne_fonction(2025, "64111", "212", "debit", 110),
    ligne_fonction(2024, "64111", "4213", "debit", 50), ligne_fonction(2025, "64111", "4213", "debit", 60),
    ligne_fonction(2024, "652411", "4213", "debit", 200), ligne_fonction(2025, "652411", "4213", "debit", 260),
    ligne_fonction(2024, "66111", "01", "debit", 30), ligne_fonction(2025, "66111", "01", "debit", 20),
    ligne_fonction(2024, "6583", "01", "debit", 9), ligne_fonction(2025, "6583", "01", "debit", 9),
    ligne_fonction(2024, "6419", "212", "credit", 5), ligne_fonction(2025, "6419", "212", "credit", 5),
    ligne_fonction(2024, "73111", "01", "credit", 500), ligne_fonction(2025, "73111", "01", "credit", 520),
    # Hors périmètre : ordre, budget annexe, M14
    ligne_fonction(2024, "64111", "212", "debit", 999, operation = "ordre"),
    ligne_fonction(2024, "64111", "212", "debit", 999, type_budget = "annexe"),
    ligne_fonction(2023, "64111", "212", "debit", 999, nomenclature = "M14")
  )
}

test_that("la nomenclature fonctionnelle M57 donne les libellés à toutes les mailles", {
  f <- fonctions_m57()
  expect_true(all(c("0", "01", "4", "42", "421", "4213") %in% f$code))
  expect_equal(libelle_fonction_m57(c("4", "4213")), c("Santé et action sociale", "Aides sociales à l'enfance"))
  # Subdivision locale : libellé du parent
  expect_equal(libelle_fonction_m57("42139"), "Aides sociales à l'enfance (subdivision)")
  expect_equal(libelle_poste("01", "chapitre", axe = "fonction"), "Opérations non ventilables")
  expect_equal(fonction_niveau1(c("01", "020", "4213", "8")), c("01", "0", "4", "8"))
})

test_that("les mailles dépendent de l'axe", {
  expect_equal(names(mailles_axe("fonction")), c("chapitre", "2", "3", "compte"))
  expect_equal(maille_suivante("3", "fonction"), "compte")
  expect_null(maille_suivante("compte", "fonction"))
  expect_equal(maille_suivante("3"), "4")   # axe nature : 4 chiffres existe
})

test_that("montants par fonction : réels, budget principal, M57, Klopfer, nets, avec la nature", {
  m <- montants_fonction(balance_fonction_test(), "depenses", "H2")
  expect_setequal(names(m), c("compte", "chapitre", "nature", "exercice", "montant"))
  expect_false(any(m$montant == 999))
  expect_false(2023 %in% m$exercice)
  # 6583 retiré (H2) ; 6419 en net négatif, chapitre 013
  expect_equal(sum(m$montant[m$exercice == 2024]), 100 + 50 + 200 + 30 - 5)
  expect_equal(m$montant[m$compte == "212" & m$nature == "013" & m$exercice == 2024], -5)
  expect_equal(m$chapitre[m$compte == "4213"][1], "4")
  # Même total que le cadran par nature
  b <- balance_fonction_test()
  expect_equal(sum(m$montant), sum(montants_cadran(b, "depenses", "H2")$montant))
  # Sans hypothèse : 6583 compté
  brut <- montants_fonction(b, "depenses", "aucune")
  expect_equal(sum(brut$montant[brut$exercice == 2024]), sum(m$montant[m$exercice == 2024]) + 9)
})

test_that("cadran par fonction : postes, descente, croisement avec un chapitre de nature", {
  m <- montants_fonction(balance_fonction_test(), "depenses", "H2")
  d <- donnees_cadran(m, 2024, 2025, "chapitre", seuil = 0, axe = "fonction")
  expect_setequal(d$code, c("2", "4", "01"))
  expect_equal(d$libelle[d$code == "4"], "Santé et action sociale")
  expect_equal(d$taux[d$code == "4"], 320 / 250 - 1)
  expect_equal(sum(d$contribution), attr(d, "taux_total"))
  # Descente dans 4 : la maille utile saute « 42 » et « 421 » (un seul code)
  filtre <- list(list(maille = "chapitre", code = "4"))
  expect_equal(maille_utile(m, filtre, "2", "fonction"), "compte")
  # Croisement : chapitre 65 seulement
  m65 <- filtrer_nature(m, "65")
  d65 <- donnees_cadran(m65, 2024, 2025, "chapitre", seuil = 0, axe = "fonction")
  expect_equal(d65$code, "4")
  expect_equal(attr(d65, "total0"), 200)
  expect_identical(filtrer_nature(m, ""), m)
  n <- natures_presentes(m)
  expect_equal(names(n)[1], "65")   # le plus lourd d'abord
  expect_match(n[["012"]], "^012 Charges de personnel")
})

test_that("échantillon par fonction : requête, cache, décodage des chapitres fonctionnels, montants", {
  u <- utils::URLdecode(url_montants_fonction(c("A", "B"), 2024))
  expect_match(u, "nature-fonction-2024", fixed = TRUE)
  expect_match(u, "group_by=siren, compte, fonction, nomen", fixed = TRUE)
  dossier <- tempfile()
  faux <- function(urls) lapply(urls, function(u) data.frame(
    siren = c("A", "A", "R", "R"), compte = c("64111", "73111", "64111", "73111"),
    fonction = c("212", "01", "93222", "940"), nomen = "M57",
    obnetdeb = c("100", "0", "70", "0"), oobdeb = "0", obnetcre = c("0", "500", "0", "300"), oobcre = "0",
    stringsAsFactors = FALSE))
  b <- montants_echantillon_bruts(c("A", "R"), "departements", 2024, dossier_cache = dossier, telecharger = faux, axe = "fonction")
  # Région : chapitres fonctionnels ramenés à la fonction, non ventilé en 01
  expect_equal(sort(b$fonction[b$siren == "R"]), c("01", "222"))
  expect_true(file.exists(file.path(dossier, "f_A_2024.rds")))
  m <- montants_echantillon(b, "depenses", "H2", axe = "fonction")
  expect_equal(m$montant[m$siren == "R"], 70)
  expect_equal(m$compte[m$siren == "R"], "222")
  expect_equal(m$nature[m$siren == "R"], "012")
  r <- montants_echantillon(b, "recettes", "H2", axe = "fonction")
  expect_equal(unique(r$compte), "01")
})

test_that("rubriques par fonction : publiées en exploration", {
  expl <- vapply(rubriques_publiees("exploration", mod_exploration_rubriques()), `[[`, "", "id")
  expect_true("echantillon_dynamique_fonction" %in% expl)
  html <- as.character(mod_echantillon_fonction_ui("e"))
  expect_match(html, TITRE_ECHANTILLON_FONCTION, fixed = TRUE)
})
