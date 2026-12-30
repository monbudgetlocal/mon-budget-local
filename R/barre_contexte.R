# Barre de contexte commune aux rubriques : l'exercice (ou la période) en
# pastille colorée à côté du titre, les réglages secondaires (unités,
# années électorales, conversion…) regroupés dans un menu « Affichage »,
# l'export en icône. Le but : qu'on voie d'un coup d'œil quelle année est
# affichée, sans surcharger l'en-tête.

#' Pastille de l'exercice affiché : ‹ 2025 › (menu déroulant au centre)
#'
#' @param ns espace de noms du module ; les choix arrivent dans input$nav
#'   (-1 / +1) et input$choix (exercice choisi)
#' @param an exercice affiché ; exercices : exercices disponibles
#' @keywords internal
pastille_annee <- function(ns, an, exercices) {
  derniere <- an == max(exercices)
  shiny::span(
    class = "mbl-pastille-annee", role = "group", `aria-label` = "Exercice affiché",
    title = if (derniere) "Dernière année disponible" else "Exercice clos",
    shiny::tags$button(type = "button", class = "mbl-pastille-nav", `aria-label` = "Exercice précédent",
                       disabled = if (an == min(exercices)) NA,
                       onclick = ve_js(ns, "nav", "-1"), "‹"),
    mbl_icon("calendar"),
    shiny::tags$select(
      class = "mbl-pastille-choix", `aria-label` = "Exercice",
      onchange = ve_js(ns, "choix", "Number(this.value)"),
      lapply(sort(exercices, decreasing = TRUE), function(e) {
        shiny::tags$option(value = e, selected = if (e == an) NA, e)
      })
    ),
    shiny::tags$button(type = "button", class = "mbl-pastille-nav", `aria-label` = "Exercice suivant",
                       disabled = if (derniere) NA,
                       onclick = ve_js(ns, "nav", "1"), "›")
  )
}

#' Sélecteur d'année propre à une tuile : pilule « 📅 2025 ⌄ » (modèle des
#' Impôts locaux), commun à toutes les rubriques
#'
#' @param annees années proposées (la plus récente en tête de liste)
#' @param courante année sélectionnée
#' @param onchange code JS à l'appel (NULL : géré en délégation, par ex.
#'   www/impots_locaux.js via la classe du menu)
#' @param classe classe supplémentaire du menu déroulant
#' @keywords internal
selecteur_annee_tuile <- function(annees, courante, libelle = "Année", onchange = NULL, classe = NULL) {
  shiny::tags$label(
    class = "mbl-annee-tuile",
    mbl_icon("calendar"),
    shiny::tags$select(
      class = paste(c("mbl-annee-tuile-choix", classe), collapse = " "), `aria-label` = libelle,
      onchange = onchange,
      lapply(sort(annees, decreasing = TRUE), function(a) shiny::tags$option(value = a, selected = if (a == courante) NA, a))
    )
  )
}

#' Choix de l'unité des montants, en boutons segmentés (input$unite)
#' @keywords internal
#' @param libelles libellés affichés (par défaut, les unités elles-mêmes)
choix_unite <- function(ns, unite, unites = names(UNITES_MONTANT), libelles = unites) {
  shiny::div(
    class = "mbl-segments", role = "group", `aria-label` = "Unité des montants",
    lapply(seq_along(unites), function(i) {
      u <- unites[i]
      shiny::tags$button(type = "button", class = if (identical(u, unite)) "actif",
                         `aria-pressed` = if (identical(u, unite)) "true" else "false",
                         onclick = ve_js(ns, "unite", sprintf("'%s'", u)), libelles[i])
    })
  )
}

#' Case à cocher d'une ligne du menu « Affichage » (input[[champ]] : TRUE / FALSE)
#' @keywords internal
case_affichage <- function(ns, champ, actif, titre = NULL) {
  shiny::tags$input(type = "checkbox", class = "mbl-case", title = titre,
                    checked = if (isTRUE(actif)) NA,
                    onchange = ve_js(ns, champ, "this.checked"))
}

#' Pastille de la période affichée : 📅 2012 → 2025 ▾ ; un clic ouvre un
#' panneau aux mêmes choix que le panneau mobile (raccourcis, puis bornes)
#' @param elections années électorales de la strate (vecteur nommé)
#' @keywords internal
pastille_periode <- function(ns, exercices, periode, elections = character()) {
  shiny::tags$details(
    class = "mbl-pastille-annee mbl-pastille-periode mbl-periode",
    shiny::tags$summary(
      class = "mbl-periode-bouton", `aria-label` = sprintf("Période affichée : %s → %s", periode[1], periode[2]),
      title = "Changer la période",
      mbl_icon("calendar"),
      shiny::span(sprintf("%s → %s", periode[1], periode[2])),
      shiny::span(class = "mbl-periode-chevron", `aria-hidden` = "true", "▾")
    ),
    shiny::div(class = "mbl-periode-panneau", role = "dialog", `aria-label` = "Période",
               shiny::tags$p(class = "mbl-feuille-titre", "Période"),
               contenu_periode(ns, exercices, periode, elections))
  )
}

#' En-tête de rubrique : titre et pastille, ligne grise, menu et export
#'
#' @param rubrique nom de la rubrique (après le nom de la collectivité)
#' @param pastille pastille_annee() ou pastille_periode()
#' @param ligne contenu de la ligne grise (strate, mention de strate…)
#' @param menu menu_affichage()
#' @param titre_extra élément ajouté sur la ligne du titre (lien discret)
#' @keywords internal
#' @param feuille panneau mobile (feuille_annee() ou feuille_periode())
entete_rubrique <- function(col, rubrique, pastille, ligne, menu, titre_extra = NULL,
                            feuille = NULL) {
  shiny::div(
    class = "ve-entete mbl-contexte",
    shiny::div(
      class = "mbl-contexte-titre",
      shiny::tags$h2(class = "ve-nom", col$nom,
                     shiny::span(class = "ve-rubrique-sep", "·"),
                     shiny::span(class = "ve-rubrique", rubrique),
                     pastille, titre_extra),
      shiny::tags$p(class = "ve-question", ligne)
    ),
    shiny::div(class = "mbl-contexte-actions", menu, bouton_export()),
    feuille
  )
}

#' En-tête des rubriques pluriannuelles (Santé financière, Dette,
#' Investissement, Explorer) : période en pastille ; unités, années
#' électorales et réglages propres à la rubrique dans « Affichage »
#'
#' @param autres lignes supplémentaires du menu ; actifs_autres : nombre
#'   d'entre elles qui diffèrent du défaut
#' @keywords internal
entete_pluriannuel <- function(ns, col, rubrique, mention, exercices, periode, elections,
                               afficher_elections = FALSE, unite = "M€",
                               autres = NULL, actifs_autres = 0) {
  elections_visibles <- as.integer(names(elections)) %in% seq(periode[1], periode[2])
  menu <- menu_affichage(
    ligne_affichage("Unités", choix_unite(ns, unite)),
    if (length(elections) > 0) ligne_affichage(
      "Années électorales",
      case_affichage(ns, "elections", afficher_elections,
                     if (!any(elections_visibles)) "Aucune élection dans la période choisie")),
    autres,
    actifs = as.integer(unite != "M€") + as.integer(isTRUE(afficher_elections)) + actifs_autres
  )
  entete_rubrique(col, rubrique, pastille_periode(ns, exercices, periode, elections),
                  shiny::tagList(sprintf("%s · budget principal", col$strate),
                                 shiny::span(class = "mbl-strate", mention)),
                  menu, feuille = feuille_periode(ns, exercices, periode, elections))
}

#' Menu « Affichage » : réglages secondaires, repliés
#'
#' @param ... lignes du menu (ligne_affichage())
#' @param actifs nombre de réglages qui diffèrent du défaut, rappelé sur le
#'   bouton (« Affichage · 1 ») pour ne pas l'oublier
#' @keywords internal
menu_affichage <- function(..., actifs = 0) {
  shiny::tags$details(
    class = "mbl-affichage",
    shiny::tags$summary(
      class = "mbl-affichage-bouton", title = "Unités et options d'affichage",
      mbl_icon("sliders"), shiny::span(class = "mbl-affichage-libelle", "Affichage"),
      if (actifs > 0) shiny::span(class = "mbl-affichage-actifs", actifs)
    ),
    shiny::div(class = "mbl-affichage-menu", ...)
  )
}

#' Ligne du menu « Affichage » : libellé à gauche, commande à droite
#' @keywords internal
ligne_affichage <- function(libelle, commande) {
  shiny::div(class = "mbl-affichage-ligne", shiny::span(libelle), commande)
}

#' Bouton d'export en PDF, en icône : ouvre la fenêtre de composition du
#' document (choix des tuiles, réglages, mise en page), voir www/export_pdf.js
#' @keywords internal
bouton_export <- function() {
  shiny::tags$button(
    type = "button", class = "mbl-export",
    title = "Exporter en PDF (choix des tuiles et de la mise en page)",
    `aria-label` = "Exporter en PDF",
    mbl_icon("download")
  )
}

# Smartphone : sélecteur d'exercice ou de période flottant ------------------
# Une pastille reste en bas de l'écran, sous le pouce, pendant tout le
# défilement ; un appui ouvre un panneau qui monte du bas. Sur ordinateur,
# ces éléments sont masqués (la pastille de l'en-tête suffit).

#' Panneau flottant (details) : pastille résumée et contenu du panneau
#' @keywords internal
feuille_mobile <- function(resume, titre, ...) {
  shiny::tags$details(
    class = "mbl-feuille",
    shiny::tags$summary(class = "mbl-flottant", `aria-label` = paste(titre, ":", resume),
                        mbl_icon("calendar"), shiny::span(resume),
                        shiny::span(class = "mbl-flottant-chevron", `aria-hidden` = "true", "▾")),
    shiny::div(class = "mbl-feuille-fond", onclick = "this.closest('details').removeAttribute('open')"),
    shiny::div(
      class = "mbl-feuille-panneau", role = "dialog", `aria-label` = titre,
      shiny::div(class = "mbl-feuille-poignee", `aria-hidden` = "true"),
      shiny::tags$p(class = "mbl-feuille-titre", titre),
      ...
    )
  )
}

#' Panneau mobile de choix de l'exercice (input$choix)
#' @keywords internal
feuille_annee <- function(ns, an, exercices) {
  feuille_mobile(
    as.character(an), "Exercice",
    shiny::div(
      class = "mbl-feuille-annees",
      lapply(sort(exercices), function(e) {
        shiny::tags$button(type = "button", class = if (e == an) "actif",
                           `aria-pressed` = if (e == an) "true" else "false",
                           onclick = ve_js(ns, "choix", e), e)
      })
    )
  )
}

#' Choix de la période, commun au panneau mobile et à la pastille sur grand
#' écran : raccourcis (input$periode, les deux bornes d'un coup) et bornes
#' (input$debut, input$fin)
#' @param elections années électorales de la strate (vecteur nommé)
#' @keywords internal
contenu_periode <- function(ns, exercices, periode, elections = character()) {
  mn <- min(exercices)
  mx <- max(exercices)
  raccourci <- function(libelle, debut) {
    debut <- max(mn, debut)
    actif <- periode[1] == debut && periode[2] == mx
    shiny::tags$button(
      type = "button", class = if (actif) "actif", `aria-pressed` = if (actif) "true" else "false",
      onclick = sprintf("Shiny.setInputValue('%s', [%d, %d], {priority: 'event'})", ns("periode"), debut, mx),
      libelle)
  }
  annees_elections <- as.integer(names(elections))
  mandat <- annees_elections[annees_elections >= mn & annees_elections <= mx]
  choix <- function(champ, valeur, libelle) {
    shiny::tags$label(
      class = "mbl-feuille-borne", shiny::span(libelle),
      shiny::tags$select(
        onchange = ve_js(ns, champ, "Number(this.value)"),
        lapply(sort(exercices), function(e) shiny::tags$option(value = e, selected = if (e == valeur) NA, e))
      )
    )
  }
  shiny::tagList(
    shiny::div(
      class = "mbl-feuille-raccourcis",
      raccourci("5 dernières années", mx - 4),
      if (length(mandat) > 0) raccourci(sprintf("Mandat en cours (depuis %s)", max(mandat)), max(mandat)),
      raccourci(sprintf("Tout (depuis %s)", mn), mn)
    ),
    shiny::div(class = "mbl-feuille-bornes",
               choix("debut", periode[1], "De"),
               shiny::span(class = "mbl-pastille-fleche", "→"),
               choix("fin", periode[2], "à"))
  )
}

#' Panneau mobile de choix de la période (contenu_periode())
#' @param elections années électorales de la strate (vecteur nommé)
#' @keywords internal
feuille_periode <- function(ns, exercices, periode, elections = character()) {
  feuille_mobile(sprintf("%s → %s", periode[1], periode[2]), "Période",
                 contenu_periode(ns, exercices, periode, elections))
}

#' Encadré « En bref » en tête de rubrique : une ou deux phrases de synthèse
#'
#' @param ... phrases (texte ou balises) ; les NULL sont ignorés
#' @param indicateurs facultatif : pastilles colorées affichées sous le texte
en_bref <- function(..., indicateurs = NULL) {
  phrases <- Filter(Negate(is.null), list(...))
  if (length(phrases) == 0 && is.null(indicateurs)) return(NULL)
  shiny::div(
    class = "mbl-en-bref",
    shiny::span(class = "mbl-en-bref-titre", "En bref"),
    if (length(phrases) > 0) shiny::tags$p(class = "mbl-en-bref-texte",
                                           lapply(phrases, function(p) shiny::tagList(p, " "))),
    indicateurs
  )
}
