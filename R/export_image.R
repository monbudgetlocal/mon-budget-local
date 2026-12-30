# Export d'une tuile en image (PNG ou JPEG)
#
# Chaque tuile des rubriques citoyennes porte un bouton « image » à côté
# de la bulle « ? » et de l'avis de la Dirfi. Tout le reste se passe dans le
# navigateur (www/export_image.js) : une fenêtre montre l'aperçu de l'image
# (copie de la tuile, sans ses boutons ; légende cliquable) et trois menus au
# dessin du menu « Affichage » : la rubrique (période ou exercice, unités,
# années électorales, groupe de comparaison), la tuile (ses propres
# commandes) et l'image (taille, format, textes). Les commandes de rubrique
# et de tuile sont des copies des vraies : chaque action est rejouée sur
# l'original. L'image est dessinée par html-to-image 1.11.11 (licence MIT,
# copie dans www/lib/), chargée à la première demande. L'image porte en surtête la collectivité et la
# période, et en pied la source : Mon budget local, DGFiP, OFGL.

#' Bouton d'export d'une tuile en image
#' @keywords internal
bouton_image <- function() {
  shiny::tags$button(
    type = "button", class = "ve-image", title = "Exporter",
    `aria-label` = "Exporter la tuile (image ou données)", mbl_icon("download")
  )
}
