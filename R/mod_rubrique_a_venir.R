# Rubrique « à venir » : module utilisé par défaut pour toute rubrique qui
# n'a pas encore son propre module (voir le contrat dans R/mod_mode.R).

#' Interface d'une rubrique à venir
#'
#' @param id identifiant du module
#' @param rubrique la rubrique (liste titre/description, voir mod_mode.R)
mod_rubrique_a_venir_ui <- function(id, rubrique) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "mbl-section-placeholder",
    shiny::tags$h2(rubrique$titre),
    shiny::tags$p(rubrique$description),
    shiny::uiOutput(ns("contexte")),
    shiny::tags$p(
      class = "mbl-section-note",
      if (isTRUE(rubrique$en_developpement)) "Cette rubrique est en cours de développement."
      else "Cette rubrique sera construite une fois le pipeline de données DGFiP en place."
    )
  )
}

#' Logique d'une rubrique à venir
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée, ou
#'   NULL dans un mode sans sélection de collectivité
#' @param rubrique la rubrique (pour son champ sans_objet), ou NULL
mod_rubrique_a_venir_server <- function(id, collectivite_rv, rubrique = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    output$contexte <- shiny::renderUI({
      if (is.null(collectivite_rv)) {
        return(NULL)
      }
      selection <- collectivite_rv()
      if (is.null(selection)) {
        return(shiny::tags$p(
          class = "mbl-section-contexte",
          "Aucune collectivité sélectionnée : choisissez-en une dans la barre ci-dessus."
        ))
      }
      if (isTRUE(selection$strate %in% rubrique$sans_objet)) {
        return(shiny::tags$p(
          class = "mbl-section-contexte",
          sprintf("Cette rubrique est sans objet pour %s (%s).", selection$nom, tolower(selection$strate))
        ))
      }
      shiny::tags$p(
        class = "mbl-section-contexte",
        "Collectivité sélectionnée : ", shiny::tags$strong(selection$nom),
        sprintf(" (%s, SIREN %s)", selection$strate, selection$siren)
      )
    })
  })
}

#' Module « à venir » d'une rubrique, au format du contrat de mod_mode.R
#' @keywords internal
module_rubrique_a_venir <- function(rubrique) {
  list(
    ui = function(id) mod_rubrique_a_venir_ui(id, rubrique),
    server = function(id, collectivite_rv) mod_rubrique_a_venir_server(id, collectivite_rv, rubrique)
  )
}
