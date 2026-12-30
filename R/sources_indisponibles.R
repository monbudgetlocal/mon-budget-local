# Sources de données qui ne répondent pas : message au visiteur et bouton
# « Réessayer ». Les pannes sont notées par R/utils_opendatasoft.R
# (signaler_panne_source) ; le bouton envoie l'entrée mbl_reessayer
# (www/mode.js), dont dépendent les données des rubriques (dependre_reessai).

#' Texte d'une rubrique sans données, complété si une source vient de
#' tomber en panne
#'
#' @param texte message habituel (« Les comptes de … ne sont pas disponibles
#'   pour le moment. »)
#' @return texte seul, ou tagList(texte, explication, bouton)
texte_indisponible <- function(texte) {
  if (!panne_source_recente()) return(texte)
  shiny::tagList(
    texte, " ",
    "Les serveurs de la DGFiP et de l'OFGL, qui publient ces données, ne répondent pas. Réessayez dans quelques minutes.",
    shiny::tags$br(),
    shiny::tags$button(type = "button", class = "mbl-reessayer", "Réessayer")
  )
}

#' Rend le calcul en cours dépendant du bouton « Réessayer »
#'
#' À appeler dans le réactif qui charge les données d'une rubrique : un clic
#' le relance (les exercices déjà en cache ne sont pas retéléchargés).
#' @keywords internal
dependre_reessai <- function() {
  d <- shiny::getDefaultReactiveDomain()
  if (is.null(d)) return(invisible(NULL))
  racine <- tryCatch(d$rootScope(), error = function(e) d)
  invisible(tryCatch(racine$input$mbl_reessayer, error = function(e) NULL))
}
