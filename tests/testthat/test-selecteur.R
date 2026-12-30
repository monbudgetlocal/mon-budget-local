# Les fonctions update*Input ne font rien dans testServer : on les
# remplace par des espions qui enregistrent les valeurs envoyées.
espionner_mises_a_jour <- function(env = parent.frame()) {
  envois <- new.env()
  envois$recherche <- character()
  testthat::local_mocked_bindings(
    updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
      if (identical(inputId, "recherche")) envois$recherche <- c(envois$recherche, value)
    },
    updateSelectInput = function(...) invisible(NULL),
    .package = "shiny",
    .env = env
  )
  envois
}

test_that("choisir une suggestion met à jour la sélection partagée", {
  espionner_mises_a_jour()
  selection <- shiny::reactiveVal(NULL)

  shiny::testServer(
    mod_selecteur_collectivite_server,
    args = list(collectivite_rv = selection, reference = reference_test()),
    {
      session$setInputs(recherche = "lyon")
      session$elapse(300)
      output$suggestions
      session$setInputs(choix_1 = 1)
      expect_equal(selection()$nom, "Lyon")
      expect_equal(selection()$siren, "216901231")
    }
  )
})

test_that("une barre se vide quand la sélection est effacée depuis une autre barre", {
  envois <- espionner_mises_a_jour()
  selection <- shiny::reactiveVal(NULL)

  shiny::testServer(
    mod_selecteur_collectivite_server,
    args = list(collectivite_rv = selection, reference = reference_test()),
    {
      session$flushReact()  # premier cycle réactif, comme au démarrage d'une session
      selection(list(siren = "216901231", nom = "Lyon", strate = "Commune"))
      session$flushReact()
      expect_equal(utils::tail(envois$recherche, 1), "Lyon")

      selection(NULL)
      session$flushReact()
      expect_equal(utils::tail(envois$recherche, 1), "")
    }
  )
})

test_that("les suggestions se ferment dès que le champ est vidé", {
  espionner_mises_a_jour()
  selection <- shiny::reactiveVal(NULL)

  shiny::testServer(
    mod_selecteur_collectivite_server,
    args = list(collectivite_rv = selection, reference = reference_test()),
    {
      session$setInputs(recherche = "saint")
      session$elapse(300)
      expect_match(output$suggestions$html, "Saint-Denis")

      session$setInputs(recherche = "")  # sans attendre le délai de frappe
      expect_false(grepl("mbl-suggestion", output$suggestions$html %||% ""))
    }
  )
})

test_that("la recherche porte sur toutes les strates, les plus peuplées d'abord", {
  espionner_mises_a_jour()
  selection <- shiny::reactiveVal(NULL)
  ref <- reference_test()
  corse <- ref[1, ]
  corse[1, c("nom", "strate", "siren", "complement")] <-
    list("Corse", "Région", "200076958", "collectivité unique")
  corse$nom_normalise <- normaliser_texte(corse$nom)
  ref <- rbind(ref, corse)

  shiny::testServer(
    mod_selecteur_collectivite_server,
    args = list(collectivite_rv = selection, reference = ref),
    {
      session$setInputs(recherche = "corse")
      session$elapse(300)
      html <- output$suggestions$html
      expect_match(html, "mbl-suggestion-strate")
      expect_match(html, "région")
      session$setInputs(choix_1 = 1)
      expect_equal(selection()$siren, "200076958")
      expect_equal(selection()$strate, "Région")
    }
  )
})

test_that("une commune porte aussi son badge de strate", {
  espionner_mises_a_jour()
  shiny::testServer(
    mod_selecteur_collectivite_server,
    args = list(collectivite_rv = shiny::reactiveVal(NULL), reference = reference_test()),
    {
      session$setInputs(recherche = "lyon")
      session$elapse(300)
      expect_match(output$suggestions$html, '<span class="mbl-suggestion-strate">commune</span>', fixed = TRUE)
    }
  )
})
