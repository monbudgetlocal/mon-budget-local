# Dépenses d'investissement d'un échantillon (mode Explorateur·ice) :
# R/echantillon.R, R/cadran_investissement.R, R/mod_echantillon_dynamique.R

# Montants bruts tels que les renvoie montants_echantillon_bruts(section =
# "investissement") : débits et crédits réels par collectivité et compte
bruts_inv_test <- function(fonction = FALSE) {
  b <- data.frame(
    siren = c("D1", "D1", "D1", "D1", "D1", "D2", "D2", "D2", "D2", "D1", "D1"),
    exercice = c(2022, 2025, 2022, 2025, 2025, 2022, 2025, 2022, 2025, 2022, 2025),
    compte = c("21312", "21312", "2315", "2315", "238", "204142", "204142", "1641", "1641", "1311", "16449"),
    nomen = "M57",
    debit = c(100, 150, 80, 60, 0, 20, 30, 40, 45, 0, 500),
    credit = c(0, 0, 0, 0, 10, 0, 0, 0, 0, 50, 500),
    stringsAsFactors = FALSE)
  if (fonction) b$fonction <- c("212", "212", "843", "843", "843", "51", "51", "01", "01", "01", "01")
  b
}

test_that("la requête de l'échantillon demande les comptes d'investissement", {
  url <- utils::URLdecode(url_montants_echantillon("departements", c("A", "B"), 2024, "investissement"))
  expect_match(url, "startswith(compte,'2')", fixed = TRUE)
  expect_match(url, "startswith(compte,'481')", fixed = TRUE)
  expect_no_match(url, "startswith(compte,'6')", fixed = TRUE)
  expect_match(utils::URLdecode(url_montants_echantillon("departements", "A", 2024)), "startswith(compte,'7')", fixed = TRUE)
  expect_match(utils::URLdecode(url_montants_fonction("A", 2024, "investissement")), "startswith(compte,'16')", fixed = TRUE)
})

test_that("cache propre à l'investissement, distinct du fonctionnement", {
  dossier <- tempfile()
  urls_vues <- character()
  faux <- function(urls) {
    urls_vues <<- c(urls_vues, urls)
    lapply(urls, function(u) data.frame(siren = "A", compte = "2313", nomen = "M57", obnetdeb = "100", oobdeb = "0",
                                        obnetcre = "0", oobcre = "0", stringsAsFactors = FALSE))
  }
  b <- montants_echantillon_bruts("A", "departements", 2024, dossier_cache = dossier, telecharger = faux,
                                  section = "investissement")
  expect_equal(b$debit, 100)
  expect_true(file.exists(file.path(dossier, "i_A_2024.rds")))
  expect_match(utils::URLdecode(urls_vues[1]), "startswith(compte,'2')", fixed = TRUE)
})

test_that("montants d'investissement par périmètre, par nature et par fonction", {
  b <- bruts_inv_test()
  total <- function(p) { m <- montants_echantillon_investissement(b, p); tapply(m$montant, m$exercice, sum) }
  expect_equal(as.numeric(total("equipement")), c(100 + 80 + 20, 150 + 60 - 10 + 30))
  expect_equal(as.numeric(total("hors_dette")), as.numeric(total("equipement")))   # 1311 en crédit : une recette
  expect_equal(as.numeric(total("avec_dette")), c(200 + 40, 230 + 45))             # 16449 : gestion active, exclue
  m <- montants_echantillon_investissement(b)
  expect_equal(m$chapitre[m$compte == "204142"][1], "204")
  expect_equal(m$montant[m$compte == "238"], -10)
  f <- montants_echantillon_investissement(bruts_inv_test(TRUE), axe = "fonction")
  expect_equal(sum(f$montant[f$exercice == 2025]), 230)
  expect_setequal(unique(f$nature), c("21", "23", "204"))
  expect_true("siren" %in% names(f))
  # Agrégat et diffusion : deux collectivités
  d <- donnees_cadran(agreger_echantillon(m), 2022, 2025, "chapitre", seuil = 0)
  d <- diffusion_postes(d, m, "chapitre")
  expect_equal(attr(d, "total0"), 200)
  expect_equal(d$n_ct[d$code == "204"], 1L)
})

test_that("rubrique d'échantillon : un cadran d'investissement, périmètre, publication", {
  ref <- data.frame(siren = c("D1", "D2"), nom = c("Nord", "Rhône"), strate = "Département",
                    code_insee = c("59", "69"), siren_gfp = NA, siren_dep = NA, siren_reg = c("R1", "R2"),
                    famille_dgfip = "departements", population = c(2600000, 1900000),
                    nom_normalise = c("nord", "rhone"), stringsAsFactors = FALSE)
  demandes <- list()
  shiny::testServer(
    mod_echantillon_investissement_server,
    args = list(reference = function() ref,
                charger_nomenclatures = function(famille) data.frame(siren = rep(c("D1", "D2"), each = 4),
                                                                    exercice = rep(2022:2025, 2), nomen = "M57"),
                charger_montants = function(sirens, famille, exercices, axe = "nature", section = "fonctionnement") {
                  demandes[[length(demandes) + 1]] <<- list(section = section, exercices = exercices)
                  bruts_inv_test()
                }),
    {
      session$setInputs(ech_lancer = 1)
      session$flushReact()
      expect_equal(etat$investissement$lisser, TRUE)
      expect_equal(etat$investissement$hypothese, "hors_dette")
      html <- as.character(output$contenu$html)
      expect_match(html, "Dépenses réelles d'investissement", fixed = TRUE)
      expect_match(html, "Hors dette", fixed = TRUE)
      expect_match(html, "somme de 2 collectivités", fixed = TRUE)
      expect_no_match(html, "Retraitements Klopfer", fixed = TRUE)
      expect_no_match(html, "Pilotabilité", fixed = TRUE)
      expect_equal(demandes[[1]]$section, "investissement")
      expect_equal(demandes[[1]]$exercices, c(2022, 2023, 2024, 2025))   # bornes lissées
    }
  )
  ids <- vapply(rubriques_publiees("exploration", mod_exploration_rubriques()), `[[`, "", "id")
  expect_true(all(c("echantillon_investissement", "echantillon_investissement_fonction") %in% ids))
  expect_match(as.character(mod_echantillon_investissement_fonction_ui("x")), TITRE_ECHANTILLON_INVESTISSEMENT_FONCTION, fixed = TRUE)
})
