# Historique de navigation : chaque page (accueil global, mode) et chaque
# rubrique affichée est inscrite dans l'adresse (#mode/rubrique). Les
# boutons « Page précédente » / « Page suivante » de la barre du haut
# appellent l'historique du navigateur (history.back / forward), comme ses
# propres flèches ; app.R relit l'adresse et affiche la page demandée.

# Pages d'information, hors des modes (R/pages_information.R)
PAGES_INFORMATION <- c("methode", "mentions")

#' Ancre d'adresse décrivant la page affichée
#'
#' @param page "accueil", une page d'information ou un id de mbl_modes()
#' @param rubrique rubrique affichée dans ce mode ("accueil" = tuiles)
#' @return "#accueil", "#citoyen", "#citoyen/dette"…
etat_navigation <- function(page, rubrique = NULL) {
  if (identical(page, "accueil") || is.null(rubrique) || identical(rubrique, "accueil")) {
    return(paste0("#", page))
  }
  paste0("#", page, "/", rubrique)
}

#' Lit une ancre d'adresse ; NULL si elle ne désigne aucune page connue
#'
#' @return list(page, rubrique) ; rubrique vaut "accueil" pour les tuiles
#'   d'un mode, NULL pour l'accueil global
lire_etat_navigation <- function(ancre) {
  if (is.null(ancre) || !nzchar(ancre)) return(NULL)
  morceaux <- strsplit(sub("^#", "", ancre), "/", fixed = TRUE)[[1]]
  if (length(morceaux) == 0 || length(morceaux) > 2) return(NULL)
  page <- morceaux[1]
  if (page %in% c("accueil", PAGES_INFORMATION)) {
    return(if (length(morceaux) == 1) list(page = page, rubrique = NULL))
  }
  # Un mode fermé (annoncé « bientôt ») n'est pas joignable par l'adresse
  if (!page %in% MODES_OUVERTS) return(NULL)
  mode <- Filter(function(m) identical(m$id, page), mbl_modes())
  if (length(mode) == 0) return(NULL)
  rubrique <- if (length(morceaux) == 2) morceaux[2] else "accueil"
  ids <- vapply(mode[[1]]$rubriques(), function(r) r$id, "")
  if (!rubrique %in% c("accueil", ids)) return(NULL)
  list(page = page, rubrique = rubrique)
}
