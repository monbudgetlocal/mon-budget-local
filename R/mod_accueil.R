# Module d'accueil : choix du mode (Citoyen ; Exploration annoncée)

#' Interface de la page d'accueil
#'
#' @param id identifiant du module
mod_accueil_ui <- function(id) {
  ns <- shiny::NS(id)

  icone_citoyen <- mbl_icon("compass")

  shiny::tagList(
    shiny::div(
      class = "accueil-container",
      shiny::div(
        class = "accueil-hero",
        shiny::tags$h1("Mon budget local"),
        shiny::tags$p(
          class = "accueil-tagline",
          "Comprendre et explorer les finances de votre collectivité"
        )
      ),
      shiny::div(
        class = "tiles-row",
        shiny::actionLink(
          inputId = ns("mode_citoyen"),
          label = shiny::tagList(
            shiny::div(class = "tile-icon", icone_citoyen),
            shiny::tags$h2("Citoyen·ne"),
            shiny::tags$p(
              "Je veux m'informer sur le budget de n'importe quelle ",
              "collectivité."
            )
          ),
          class = "tile-card tile-card--citoyen"
        ),
        # Exploration annoncée, pas encore ouverte (MODES_OUVERTS, R/mod_mode.R)
        tuile_bientot(
          "tile-card--exploration", mbl_icon("map"), "Explorateur·ice",
          "Je veux explorer les données d'un échantillon de collectivités."
        )
      ),
      shiny::div(
        class = "accueil-description",
        shiny::tags$p(
          "Mon budget local est un commun numérique ouvert qui transforme ",
          "les données publiques des collectivités en analyses financières ",
          "lisibles pour les citoyen·nes."
        )
      )
    )
  )
}

#' Tuile d'un mode pas encore ouvert : grisée, non cliquable, « bientôt »
#' @keywords internal
tuile_bientot <- function(classe, icone, titre, texte) {
  shiny::div(
    class = paste("tile-card tile-card--bientot", classe), `aria-disabled` = "true",
    shiny::span(class = "tile-bientot", "Bientôt"),
    shiny::div(class = "tile-icon", icone),
    shiny::tags$h2(titre),
    shiny::tags$p(texte)
  )
}

#' Logique de la page d'accueil
#'
#' @param id identifiant du module
#' @return un reactiveVal valant la liste list(mode=, jeton=), ou NULL.
#'   Le jeton change à chaque clic (y compris en recliquant sur le même
#'   mode) pour que la sélection soit toujours détectée par l'appelant.
mod_accueil_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    mode_choisi <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$mode_citoyen, {
      mode_choisi(list(mode = "citoyen", jeton = input$mode_citoyen))
    })

    mode_choisi
  })
}
