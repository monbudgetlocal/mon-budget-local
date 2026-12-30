# Barre de sélection de la collectivité : recherche textuelle dans toutes
# les strates (communes, intercommunalités, départements, régions)
#
# La sélection est portée par un reactiveVal créé dans app.R et transmis
# au module, de sorte qu'elle survive au changement de page/mode.

#' Interface de la barre de sélection
#'
#' @param id identifiant du module
mod_selecteur_collectivite_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::div(
    class = "mbl-selecteur",
    shiny::div(
      class = "mbl-selecteur-recherche",
      shiny::div(class = "mbl-selecteur-icon", mbl_icon("search")),
      shiny::textInput(
        ns("recherche"),
        label = NULL,
        placeholder = "Rechercher une collectivité…",
        width = "100%"
      ),
      shiny::uiOutput(ns("bouton_effacer")),
      shiny::uiOutput(ns("suggestions"))
    ),
    shiny::actionLink(
      ns("reinitialiser"),
      label = shiny::tagList(mbl_icon("reset"), shiny::span("Réinitialiser")),
      class = "mbl-selecteur-reset",
      title = "Réinitialiser la recherche"
    )
  )
}

#' Logique de la barre de sélection
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal partagé, portant la collectivité
#'   actuellement sélectionnée (liste siren/nom/strate, ou NULL) ; le SIREN
#'   est l'identifiant (le nom ne suffit pas : il existe des homonymes)
#' @param reference référentiel des collectivités (injectable pour les tests)
mod_selecteur_collectivite_server <- function(id, collectivite_rv,
                                              reference = collectivites_reference()) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    nb_suggestions_max <- 8

    suggestions_rendues <- shiny::reactiveVal(list())
    recherche_debounce <- shiny::debounce(shiny::reactive(input$recherche), 200)

    # Plusieurs barres (une par mode) partagent collectivite_rv : chacune
    # doit refléter la sélection courante, y compris quand elle est effacée
    # depuis une autre barre (d'où ignoreNULL = FALSE).
    shiny::observeEvent(collectivite_rv(), {
      selection <- collectivite_rv()
      if (is.null(selection)) {
        shiny::updateTextInput(session, "recherche", value = "")
      } else {
        shiny::updateTextInput(session, "recherche", value = selection$nom)
      }
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # Champ vide : les suggestions se ferment tout de suite, sans attendre le
    # délai de frappe. Un reactiveVal ne se déclenche que si sa valeur
    # change : chaque frappe dans un champ non vide ne relance donc rien.
    champ_vide <- shiny::reactiveVal(TRUE)
    shiny::observe({
      champ_vide(!nzchar(trimws(input$recherche %||% "")))
    })

    texte_a_rechercher <- shiny::reactive({
      if (champ_vide()) {
        return("")
      }
      selection <- collectivite_rv()
      texte <- trimws(recherche_debounce() %||% "")
      if (is.null(selection) || !identical(texte, selection$nom)) texte else ""
    })

    output$suggestions <- shiny::renderUI({
      texte <- texte_a_rechercher()
      if (!nzchar(texte)) {
        suggestions_rendues(list())
        return(NULL)
      }

      candidats <- rechercher_collectivites(reference, texte)
      candidats <- utils::head(candidats, nb_suggestions_max)
      suggestions_rendues(split(candidats, seq_len(nrow(candidats))))

      if (nrow(candidats) == 0) {
        return(shiny::div(class = "mbl-suggestions mbl-suggestions--vide", "Aucun résultat"))
      }

      shiny::div(
        class = "mbl-suggestions",
        lapply(seq_len(nrow(candidats)), function(i) {
          libelle <- nom_avec_complement(candidats$nom[i], candidats$complement[i])
          shiny::actionLink(
            inputId = ns(paste0("choix_", i)),
            label = shiny::tagList(
              libelle,
              shiny::span(class = "mbl-suggestion-strate", tolower(candidats$strate[i]))
            ),
            class = "mbl-suggestion-item"
          )
        })
      )
    })

    lapply(seq_len(nb_suggestions_max), function(i) {
      shiny::observeEvent(input[[paste0("choix_", i)]], {
        liste <- suggestions_rendues()
        if (i <= length(liste)) {
          ligne <- liste[[i]]
          collectivite_rv(list(siren = ligne$siren, nom = ligne$nom, strate = ligne$strate))
        }
      }, ignoreInit = TRUE)
    })

    output$bouton_effacer <- shiny::renderUI({
      if (champ_vide()) {
        return(NULL)
      }
      shiny::actionLink(
        ns("effacer"),
        label = mbl_icon("x"),
        class = "mbl-selecteur-clear",
        title = "Vider le champ"
      )
    })

    shiny::observeEvent(input$effacer, {
      collectivite_rv(NULL)
      shiny::updateTextInput(session, "recherche", value = "")
    })

    shiny::observeEvent(input$reinitialiser, {
      collectivite_rv(NULL)
      shiny::updateTextInput(session, "recherche", value = "")
    })
  })
}
