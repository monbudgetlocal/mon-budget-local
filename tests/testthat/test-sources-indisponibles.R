# Sources injoignables : seconde tentative, signalement, message au visiteur

test_that("une source injoignable est signalée, sans attendre longtemps", {
  rm(list = ls(.etat_sources), envir = .etat_sources)
  expect_false(panne_source_recente())
  debut <- Sys.time()
  expect_error(ods_csv("http://127.0.0.1:9", "jeu"), "réponse 0")
  expect_true(panne_source_recente())
  expect_equal(.etat_sources$portail, "http://127.0.0.1:9")
  expect_null(ods_csv_simultanes(ods_url_csv("http://127.0.0.1:9", "jeu"))[[1]])
  expect_lt(as.numeric(difftime(Sys.time(), debut, units = "secs")), 20)
})

test_that("seules les erreurs passagères comptent comme une panne", {
  expect_true(all(statut_passager(c(0L, 429L, 503L))))
  expect_false(any(statut_passager(c(200L, 400L, 404L))))
})

test_that("le message n'évoque une panne que si elle est récente", {
  texte <- "Les comptes de Quimper ne sont pas disponibles pour le moment."
  rm(list = ls(.etat_sources), envir = .etat_sources)
  expect_identical(texte_indisponible(texte), texte)
  .etat_sources$panne <- Sys.time() - 10 * 60
  expect_identical(texte_indisponible(texte), texte)
  .etat_sources$panne <- Sys.time()
  html <- as.character(texte_indisponible(texte))
  expect_match(html, "ne répondent pas")
  expect_match(html, "mbl-reessayer")
  rm(list = ls(.etat_sources), envir = .etat_sources)
})

test_that("le bouton Réessayer relance le chargement des données", {
  session <- shiny::MockShinySession$new()
  n <- 0
  shiny::withReactiveDomain(session, {
    r <- shiny::reactive({ dependre_reessai(); n <<- n + 1 })
    shiny::isolate(r()); expect_equal(n, 1)
    session$setInputs(mbl_reessayer = 1)
    shiny::isolate(r()); expect_equal(n, 2)
  })
})
