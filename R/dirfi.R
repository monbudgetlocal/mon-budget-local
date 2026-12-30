# Panneau « Comprendre » : un seul bouton par tuile, qui remplace l'ancienne
# infobulle « ? » et l'avis de la Dirfi. Au clic, www/dirfi.js ouvre une vue
# « zoom » : la tuile agrandie au centre de l'écran et, à côté, le panneau
# (contenu de .dirfi-bulle, jamais affiché en place), en quatre sections :
# définition (avec le détail du calcul replié), analyse, précautions de
# lecture (hypothèses comprises) et voir aussi.

# Intertitres du panneau, dans l'ordre d'affichage
SECTIONS_DIRFI <- c(definition = "Définition", analyse = "Analyse",
                    precautions = "Précautions de lecture", a_voir = "Voir aussi")
# Pictogramme de chaque section (R/icones.R)
ICONES_DIRFI <- c(definition = "book", analyse = "activity", precautions = "shield", a_voir = "compass")

#' Lien « Voir aussi » vers une rubrique du mode courant
#'
#' @param libelle texte du lien
#' @param rubrique identifiant de la rubrique (vue_ensemble, dette, comparer…)
voir <- function(libelle, rubrique) list(libelle = libelle, rubrique = rubrique)

# Contenu → liste de paragraphes non vides
paragraphes_dirfi <- function(x) {
  x <- if (is.null(x)) list() else if (is.character(x)) as.list(x)
       else if (is.list(x) && !is.null(x$rubrique)) list(x)
       else if (inherits(x, c("shiny.tag", "shiny.tag.list"))) list(x) else x
  Filter(function(e) !is.null(e) && !(is.character(e) && (all(is.na(e)) || !any(nzchar(e)))), x)
}

#' Bouton « Comprendre » et son panneau
#'
#' Chaque argument est NULL, un texte, ou un vecteur ou une liste de textes
#' (un paragraphe chacun) ; a_voir accepte aussi des liens voir(). Les
#' hypothèses rejoignent les précautions de lecture. Sans aucun contenu,
#' rien n'est rendu. Le contenu reste attaché au bouton (attribut
#' « contenus ») : comprendre() le complète d'une définition.
#' @param definition,analyse,precautions,hypotheses,a_voir contenu des sections
#' @param calcul détail technique (comptes, sources), replié sous la définition
#' @param zoom FALSE pour ouvrir le panneau seul, sans agrandir la tuile
#'   (tuiles cliquables de la vue d'ensemble)
dirfi <- function(analyse = NULL, precautions = NULL, hypotheses = NULL, a_voir = NULL,
                  definition = NULL, calcul = NULL, zoom = TRUE) {
  contenus <- list(definition = definition, analyse = analyse, precautions = precautions,
                   hypotheses = hypotheses, a_voir = a_voir, calcul = calcul)
  element <- function(x) {
    if (is.list(x) && !is.null(x$rubrique)) {
      return(shiny::tags$a(href = "#", class = "dirfi-lien", `data-rubrique` = x$rubrique, x$libelle))
    }
    x
  }
  par_section <- list(
    definition = paragraphes_dirfi(definition),
    analyse = paragraphes_dirfi(analyse),
    precautions = c(paragraphes_dirfi(precautions), paragraphes_dirfi(hypotheses)),
    a_voir = paragraphes_dirfi(a_voir)
  )
  detail <- paragraphes_dirfi(calcul)
  sections <- lapply(names(SECTIONS_DIRFI), function(id) {
    x <- par_section[[id]]
    repli <- if (id == "definition" && length(detail) > 0) shiny::tags$details(
      class = "dirfi-calcul",
      shiny::tags$summary("Détail du calcul"),
      lapply(detail, function(e) shiny::tags$p(e)))
    if (length(x) == 0 && is.null(repli)) return(NULL)
    shiny::div(
      class = paste0("dirfi-section dirfi-section--", id),
      shiny::span(class = "dirfi-intertitre", mbl_icon(ICONES_DIRFI[[id]]), SECTIONS_DIRFI[[id]]),
      lapply(x, function(e) shiny::tags$p(element(e))),
      repli
    )
  })
  sections <- Filter(Negate(is.null), sections)
  if (length(sections) == 0) return(NULL)
  bouton <- shiny::span(
    class = "dirfi", tabindex = "0", role = "button", `aria-expanded` = "false",
    `aria-label` = "Comprendre cette tuile", title = "Définition et analyse",
    `data-zoom` = if (!zoom) "non",
    onclick = "event.stopPropagation(); event.preventDefault()",
    mbl_icon("help"), shiny::span(class = "dirfi-libelle", "Comprendre"),
    shiny::div(
      class = "dirfi-bulle", role = "dialog", `aria-label` = "Comprendre",
      shiny::div(class = "dirfi-entete", mbl_icon("help"), "Comprendre"),
      sections
    )
  )
  attr(bouton, "contenus") <- contenus
  bouton
}

#' Complète un bouton dirfi() (ou rien) d'une définition et de précautions
#'
#' @param definition définition de la tuile (définition_tuile() ou à défaut
#'   la phrase grise)
#' @param avis résultat de dirfi(), ou NULL
#' @param precautions précautions ajoutées en tête
#' @param calcul détail technique, replié sous la définition
#' @param zoom voir dirfi()
comprendre <- function(definition = NULL, avis = NULL, precautions = NULL, calcul = NULL, zoom = TRUE) {
  c0 <- attr(avis, "contenus") %||% list()
  # Les précautions déjà présentes dans l'avis ne sont pas répétées
  deja <- vapply(paragraphes_dirfi(c0$precautions), function(e) if (is.character(e)) e else "", "")
  precautions <- setdiff(as.character(unlist(precautions)), deja)
  dirfi(definition = definition %||% c0$definition,
        analyse = c0$analyse,
        precautions = c(paragraphes_dirfi(precautions), paragraphes_dirfi(c0$precautions)),
        hypotheses = c0$hypotheses, a_voir = c0$a_voir,
        calcul = c(paragraphes_dirfi(c0$calcul), paragraphes_dirfi(calcul)), zoom = zoom)
}

#' Bouton « Comprendre » d'une tuile d'après son titre (R/definitions_tuiles.R)
#'
#' @param titre titre de la tuile
#' @param question phrase grise, définition de repli si la tuile n'est pas recensée
#' @param avis,calcul,zoom voir comprendre()
#' @param valeurs champs {nom} des textes du tableau
bouton_comprendre <- function(titre, question = NULL, avis = NULL, calcul = NULL, zoom = TRUE,
                              valeurs = list()) {
  entree <- definition_tuile(titre, valeurs)
  comprendre(entree$definition %||% question, avis, entree$precautions, calcul, zoom)
}

# Précaution commune aux montants par habitant
PRECAUTION_PAR_HABITANT <- paste(
  "Le montant par habitant sert de repère de comparaison. Une ville-centre ou une commune touristique",
  "accueille aussi des habitants d'autres communes et des visiteurs, ce qui élève ses montants par habitant.",
  "Il ne mesure pas ce que paie ou doit chaque habitant.")


# ---- Pied de page des sources ----

ORGANISMES_SOURCES <- c(
  DGFiP = "Direction générale des finances publiques",
  OFGL = "Observatoire des finances et de la gestion publique locales",
  DGCL = "Direction générale des collectivités locales"
)

#' Pied de page des sources d'une rubrique : les organismes en toutes
#' lettres, le détail (jeux, définitions, années) au clic sur « En savoir
#' plus »
#' @param detail texte détaillé des sources
#' @param organismes clés de ORGANISMES_SOURCES, dans l'ordre d'affichage
pied_sources <- function(detail, organismes = c("DGFiP", "OFGL")) {
  noms <- unname(ORGANISMES_SOURCES[intersect(organismes, names(ORGANISMES_SOURCES))])
  titre <- sprintf("Source%s : %s", if (length(noms) > 1) "s" else "",
                   if (length(noms) > 1) paste(paste(utils::head(noms, -1), collapse = ", "), "et", utils::tail(noms, 1)) else noms)
  shiny::tags$details(
    class = "ve-source ve-sources",
    shiny::tags$summary(shiny::span(class = "ve-sources-titre", titre),
                        shiny::span(class = "ve-sources-plus", "En savoir plus")),
    shiny::p(class = "ve-sources-detail", paste0(toupper(substr(detail, 1, 1)), substring(detail, 2)))
  )
}
