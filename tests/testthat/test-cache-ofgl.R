# Copies gardées en cache : validité, repli quand le portail ne répond pas

vieillir <- function(fichier, jours = 40) Sys.setFileTime(fichier, Sys.time() - jours * 86400)

test_that("table_gardee() relit la copie, la renouvelle après 30 jours et la garde en cas de panne", {
  f <- file.path(tempfile(), "t.rds")
  appels <- 0
  lire <- function(v) function() { appels <<- appels + 1; data.frame(v = v) }
  expect_equal(table_gardee(f, lire(1))$v, 1)
  expect_equal(table_gardee(f, lire(2))$v, 1)
  expect_equal(appels, 1)
  vieillir(f)
  expect_equal(table_gardee(f, function() stop("panne"))$v, 1)
  expect_equal(table_gardee(f, function() data.frame())$v, 1)
  expect_equal(table_gardee(f, lire(3))$v, 3)
})

test_that("table_gardee() sans copie remonte l'erreur et ne garde pas une table vide", {
  f <- file.path(tempfile(), "t.rds")
  expect_error(table_gardee(f, function() stop("panne")), "panne")
  expect_equal(nrow(table_gardee(f, function() data.frame())), 0)
  expect_false(file.exists(f))
})

test_that("series_comparaison() se lit sans réseau quand toutes les collectivités sont gardées", {
  d <- tempfile(); dir.create(d)
  lignes <- function(s) data.frame(siren = s, exer = "2024", nom = paste("Ville", s),
                                   agregat = unname(AGREGATS_STRATE[AGREGATS_COMPARAISON]), montant = "100", ptot = "10")
  for (s in c("A", "B")) saveRDS(lignes(s), file.path(d, sprintf("series_v1_communes_%s.rds", s)))
  r <- series_comparaison(c("A", "B"), "communes", dossier_cache = d)
  expect_equal(r$siren, c("A", "B"))
  expect_equal(r$exercice, c(2024L, 2024L))
})

test_that("integration_interco_gardee() relit le résultat, sauf si les communes changent ou si une source est en panne", {
  d <- tempfile()
  appels <- 0
  charger <- function(sirens, famille, exercices, section = "fonctionnement", budgets = "tous", ...) {
    appels <<- appels + 1
    if (section == "investissement") return(NULL)
    data.frame(siren = sirens, exercice = exercices, compte = "6411", nomen = "M57", debit = 100, credit = 0)
  }
  lire <- function(communes) integration_interco_gardee("E", communes, 2025, charger = charger, dossier_cache = d)
  r <- lire(c("B", "A"))
  expect_equal(appels, 4)
  expect_equal(lire(c("A", "B")), r)
  expect_equal(appels, 4)
  lire(c("A", "B", "C"))
  expect_equal(appels, 8)

  avant <- .etat_sources$panne
  on.exit(.etat_sources$panne <- avant)
  en_panne <- function(...) { signaler_panne_source("https://exemple.test/x"); charger(...) }
  integration_interco_gardee("F", "A", 2025, charger = en_panne, dossier_cache = d)
  expect_false(file.exists(file.path(d, "F_2025.rds")))
})

test_that("une absence notée évite de redemander, puis expire", {
  f <- file.path(tempfile(), "A_2012.rds")
  expect_false(absence_notee(f))
  noter_absence(f)
  expect_equal(absence_notee(c(f, "inconnu")), c(TRUE, FALSE))
  vieillir(paste0(f, ".vide"), 100)
  expect_false(absence_notee(f))
})

test_that("balances_dgfip() ne redemande pas un exercice noté absent", {
  d <- tempfile(); dir.create(d)
  for (an in annees_balances_dgfip("regions")) noter_absence(file.path(d, sprintf("A_%d.rds", an)))
  avant <- .etat_sources$panne
  r <- balances_dgfip("A", "regions", dossier_cache = d)
  expect_equal(nrow(r), 0)
  expect_identical(.etat_sources$panne, avant)
})
