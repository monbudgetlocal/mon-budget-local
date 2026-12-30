# Identité de l'éditeur et adresse de contact : À COMPLÉTER avant la mise en
# ligne. Ces lignes sont publiques (page « Mentions légales », lien
# « Signaler une erreur »). deployer.R refuse de déployer tant qu'il manque
# quelque chose (champs_editeur_manquants).
#
# Deux possibilités, selon l'article 1-1 de la loi du 21 juin 2004 :
#   - site non professionnel (non_professionnel = TRUE) : l'adresse et le
#     téléphone ne sont pas publiés, le nom est facultatif. Il faut alors que
#     l'hébergeur connaisse l'identité et les coordonnées de l'éditeur ;
#   - site professionnel : nom, adresse et telephone sont obligatoires.
# contact : adresse électronique, ou adresse (https://…) d'un formulaire.
EDITEUR <- list(
  non_professionnel = TRUE,
  nom = "Thibault Lavaud-Vavasseur",
  adresse = NULL,
  telephone = NULL,
  contact = "monbudgetlocal@proton.me"
)

# Dépôt public du code (page « À propos et méthode »)
DEPOT_CODE <- "https://github.com/monbudgetlocal/mon-budget-local"

HEBERGEUR <- list(
  nom = "Posit Software, PBC (service shinyapps.io)",
  adresse = "250 Northern Avenue, Suite 420, Boston, MA 02210, États-Unis",
  telephone = "+1 844 448 1212",
  site = "https://www.shinyapps.io"
)

#' Champs de l'éditeur encore vides (character(0) : prêt à publier)
champs_editeur_manquants <- function(editeur = EDITEUR) {
  attendus <- if (isTRUE(editeur$non_professionnel)) "contact" else c("nom", "adresse", "telephone", "contact")
  attendus[!vapply(attendus, function(ch) {
    v <- editeur[[ch]]
    is.character(v) && length(v) == 1 && nzchar(trimws(v))
  }, logical(1))]
}

#' Le contact est-il l'adresse d'un formulaire en ligne ?
#' @keywords internal
contact_formulaire <- function(contact) grepl("^https://", contact %||% "")

#' Lien pour écrire à l'éditeur ; NULL si aucun contact n'est renseigné
#'
#' Courriel : www/retour_lecteur.js ajoute au clic la page et la collectivité
#' affichées. Rien n'est envoyé sans que le lecteur valide son message.
lien_retour <- function(libelle, classe = NULL, contact = EDITEUR$contact) {
  if (is.null(contact) || !nzchar(contact)) return(NULL)
  if (contact_formulaire(contact)) {
    return(shiny::tags$a(class = classe, href = contact, target = "_blank", rel = "noopener", libelle))
  }
  shiny::tags$a(class = paste(c("mbl-retour-lecteur", classe), collapse = " "),
                href = paste0("mailto:", contact), libelle)
}
