# Extrait d'une balance brute, au format de l'API DGFiP (caractères).
balance_brute_test <- function() {
  data.frame(
    exer = c("2024", "2024", "2024", "2024"),
    siren = "211300553",
    ident = c("21130055300016", "21130055300016", "21130055300016", "21130055305924"),
    cbudg = c("1", "1", "1", "3"),
    lbudg = c("MARSEILLE", "MARSEILLE", "MARSEILLE", "MARSEILLE SECTEUR 1"),
    nomen = "M57",
    compte = c("6411", "7311", "6811", "6064"),
    bedeb = "0", becre = "0",
    obnetdeb = c("1000.10", "", "500", "20"),
    obnetcre = c("0", "3000.25", "0", "0"),
    oobdeb = c("0", "", "500", "0"),
    oobcre = "0",
    sd = c("1000.10", "0", "500", "20"),
    sc = c("0", "3000.25", "0", "0"),
    stringsAsFactors = FALSE
  )
}

test_that("le jeu et le filtre dépendent de la famille et de l'exercice", {
  r <- requete_balance_dgfip("communes", "211300553", 2024)
  expect_equal(r$jeu, "balances-comptables-des-communes-en-2024")
  expect_equal(r$where, "siren='211300553'")

  r <- requete_balance_dgfip("gfp", "200057875", 2024)
  expect_equal(r$jeu, "balances-comptables-des-groupements-a-fiscalite-propre-depuis-2010")
  expect_equal(r$where, "siren='200057875' and exer='2024'")

  r <- requete_balance_dgfip("departements", "200076958", 2023)
  expect_equal(r$where, "siren='200076958' and year(exer)=2023")

  expect_equal(requete_balance_dgfip("regions", "237500079", 2025)$jeu, "balances-comptables-des-regions-")
})

test_that("un exercice ou une famille hors champ est refusé", {
  expect_error(requete_balance_dgfip("gfp", "200057875", 2015), "non publi")
  expect_error(requete_balance_dgfip("syndicats", "1", 2024), "Famille DGFiP inconnue")
})

test_that("la normalisation sépare réel et ordre, et ignore les montants nuls", {
  n <- normaliser_balance_dgfip(balance_brute_test(), source = "jeu-test")
  reel <- function(compte, sens) n$montant[n$compte == compte & n$operation == "reel" & n$sens == sens]

  expect_equal(reel("6411", "debit"), 1000.10)
  expect_equal(reel("7311", "credit"), 3000.25)
  # 6811 n'est qu'une opération d'ordre (OBNET = OOB) : pas de montant réel
  expect_length(reel("6811", "debit"), 0)
  expect_equal(n$montant[n$compte == "6811" & n$operation == "ordre"], 500)
  expect_false(any(n$montant == 0))
  expect_true(all(n$source == "jeu-test"))
})

test_that("budget principal et budgets annexes sont distingués", {
  n <- normaliser_balance_dgfip(balance_brute_test(), source = "jeu-test")
  expect_setequal(n$type_budget[n$compte == "6064"], "annexe")
  expect_setequal(n$type_budget[n$compte == "6411"], "principal")
  expect_equal(unique(n$exercice), 2024L)
})

test_that("une balance vide donne une table vide au bon format", {
  vide <- normaliser_balance_dgfip(balance_brute_test()[0, ], source = "jeu-test")
  expect_equal(nrow(vide), 0)
  expect_true(all(c("siren", "exercice", "compte", "operation", "sens", "montant") %in% names(vide)))
})

test_that("les agrégats de fonctionnement suivent les définitions du projet", {
  n <- normaliser_balance_dgfip(balance_brute_test(), source = "jeu-test")
  a <- agregats_fonctionnement(n)
  expect_equal(a$rrf, 3000.25)
  expect_equal(a$drf, 1000.10)          # 6811 (ordre) et 6064 (annexe) exclus
  expect_equal(a$epargne_brute, 2000.15)

  a <- agregats_fonctionnement(n, types_budget = c("principal", "annexe"))
  expect_equal(a$drf, 1020.10)
})

# Balance normalisée minimale : une ligne par compte, opération et sens.
ligne <- function(compte, operation, sens, montant, exercice = 2024L) {
  data.frame(siren = "1", exercice = exercice, budget = "b", type_budget = "principal",
             libelle_budget = "B", nomenclature = "M57", compte = compte,
             operation = operation, sens = sens, montant = montant, source = "test",
             stringsAsFactors = FALSE)
}

test_that("les agrégats d'investissement et de dette suivent les définitions OFGL", {
  b <- rbind(
    ligne("7311", "reel", "credit", 1000),
    ligne("6411", "reel", "debit", 800),
    ligne("2031", "reel", "debit", 10),
    ligne("2041512", "reel", "debit", 40),   # subvention d'équipement, hors équipement
    ligne("21312", "reel", "debit", 100),
    ligne("2313", "reel", "debit", 50),
    ligne("238", "reel", "credit", 5),       # avance remboursée, déduite
    ligne("2313", "ordre", "debit", 999),    # ordre, ignoré
    ligne("1641", "sortie", "credit", 1500),
    ligne("16884", "sortie", "credit", 30),  # ICNE, hors encours
    ligne("1641", "reel", "debit", 90),
    ligne("16451", "reel", "debit", 20),     # revolving (GAD), hors capital
    ligne("16884", "reel", "debit", 3)
  )
  a <- agregats_investissement_dette(b)
  expect_equal(a$depenses_equipement, 155)
  expect_equal(a$subventions_equipement, 40)
  expect_equal(a$encours_dette, 1500)
  expect_equal(a$capital_rembourse, 90)
  expect_equal(a$epargne_brute, 200)
  expect_equal(a$capacite_desendettement, 7.5)
})

test_that("la capacité de désendettement n'est pas calculée sans épargne brute positive", {
  b <- rbind(ligne("7311", "reel", "credit", 100), ligne("6411", "reel", "debit", 120),
             ligne("1641", "sortie", "credit", 500))
  expect_true(is.na(agregats_investissement_dette(b)$capacite_desendettement))
})

test_that("la définition OFGL retire les cessions et compense les atténuations", {
  b <- rbind(
    ligne("7311", "reel", "credit", 1000),
    ligne("775", "reel", "credit", 70),      # cession : hors RRF OFGL
    ligne("7398", "reel", "debit", 30),      # atténuation de produits
    ligne("6411", "reel", "debit", 800),
    ligne("6419", "reel", "credit", 20)      # atténuation de charges
  )
  ca <- agregats_fonctionnement(b)
  expect_equal(c(ca$rrf, ca$drf, ca$epargne_brute), c(1090, 830, 260))

  o <- agregats_fonctionnement(b, definition = "ofgl")
  expect_equal(o$rrf, 970)                  # 1 000 − 30
  expect_equal(o$drf, 780)                  # 800 − 20
  expect_equal(o$epargne_brute, 190)        # épargne du CA moins la cession
  expect_error(agregats_fonctionnement(b, definition = "autre"))
})

test_that("les jeux nature × fonction suivent leurs identifiants irréguliers", {
  expect_equal(jeu_balance_fonction(2012),
               "balances-comptables-des-collectivites-et-des-etablissements-publics-locaux-avec5")
  expect_equal(jeu_balance_fonction(2022),
               "balances-comptables-des-collectivites-et-des-etablissements-publics-locaux-2022")
  expect_equal(jeu_balance_fonction(2023), "balances-comptables-des-collectivites-et-des-epl-avec-fonction-2023")
  expect_match(jeu_balance_fonction(2025), "nature-fonction-2025$")
  expect_error(jeu_balance_fonction(2011), "non publi")
  expect_equal(annees_balances_fonction(), 2012:2025)
})

test_that("la normalisation garde la fonction quand le jeu en a une", {
  brut <- balance_brute_test()
  expect_false("fonction" %in% names(normaliser_balance_dgfip(brut, "jeu-test")))
  brut$fonction <- c("020", "", "212", "01")
  n <- normaliser_balance_dgfip(brut, "jeu-test")
  expect_equal(n$fonction[n$compte == "6411" & n$operation == "reel"], "020")
  expect_true(is.na(n$fonction[n$compte == "7311"][1]))
})

test_that("l'équipement par fonction classe les fonctions, non ventilable à part", {
  f <- function(compte, fonction, sens, montant, nomenclature = "M57") {
    x <- ligne(compte, "reel", sens, montant)
    x$fonction <- fonction
    x$nomenclature <- nomenclature
    x
  }
  b <- rbind(
    f("21312", "212", "debit", 100),       # enseignement
    f("2041512", "213", "debit", 20),      # subvention d'équipement, comprise
    f("2313", "511", "debit", 90),         # aménagement
    f("238", "511", "credit", 10),         # avance remboursée, déduite
    f("2183", "01", "debit", 500),         # non ventilable : en dernier
    f("2188", NA, "debit", 5),             # sans fonction : avec le non ventilable
    f("6411", "020", "debit", 999)         # fonctionnement : ignoré
  )
  p <- equipement_par_fonction(b)
  expect_equal(p$fonction, c("2", "5", "01"))
  expect_equal(p$montant, c(120, 80, 505))
  expect_equal(p$libelle[1], "Enseignement et formation")
  expect_equal(p$ventilable, c(TRUE, TRUE, FALSE))
  expect_equal(sum(p$part), 100, tolerance = 0.002)   # parts arrondies au dixième
  expect_equal(top_fonctions_equipement(p, 2024, n = 1)$fonction, "2")
  expect_equal(nrow(top_fonctions_equipement(p, 2024)), 2)
})

test_that("les libellés de fonction dépendent de la nomenclature", {
  expect_equal(libelle_fonction(c("4", "4", "01", "4"), c("M57", "M14", "M14", "M52")),
               c("Santé et action sociale", "Sport et jeunesse", "Opérations non ventilables", "Prévention médico-sociale"))
  expect_equal(libelle_fonction("6", "M71"), "Gestion des fonds européens")
  expect_equal(libelle_fonction("4", "M4"), "Fonction 4")
})

test_that("les balances d'avant 2016 codent le budget en BP / BA", {
  brut <- balance_brute_test()
  brut$budget <- ifelse(brut$cbudg == "1", "BP", "BA")
  brut$cbudg <- NULL
  n <- normaliser_balance_dgfip(brut, "jeu-test")
  expect_setequal(n$type_budget[n$compte == "6064"], "annexe")
  expect_setequal(n$type_budget[n$compte == "6411"], "principal")
})
