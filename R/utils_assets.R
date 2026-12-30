# Fichiers statiques (www/) servis avec un numéro de version tiré de leur
# date de modification : le navigateur recharge le fichier dès qu'il change,
# sans numéro ?v= à incrémenter à la main.

#' URL versionnée d'un fichier de www/
#'
#' @param fichier chemin relatif à www/ (ex. "mode.css")
url_asset <- function(fichier) {
  modif <- file.mtime(file.path("www", fichier))
  paste0(fichier, "?v=", format(modif, "%Y%m%d%H%M%S"))
}
