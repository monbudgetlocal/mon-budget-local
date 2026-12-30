# Rubrique « Explorer les comptes » du mode citoyen : jusqu'à deux
# variables du catalogue (R/catalogue_variables.R), chacune avec sa
# présentation (montant, par habitant, % des recettes ou des dépenses de
# fonctionnement, base 100), sa forme (barres ou courbe) et, au choix, la
# moyenne de sa strate. Période et années électorales comme la rubrique
# Dette. Données : balance DGFiP complétée par l'OFGL ; strates OFGL.

#' Réglages par défaut de chaque variable
ETAT_EXPLORER_DEFAUT <- list(
  list(variable = "depenses_equipement", presentation = "montant", forme = "barres", strate = FALSE, valeurs = FALSE),
  list(variable = "taux_epargne", presentation = "montant", forme = "courbe", strate = FALSE, valeurs = FALSE)
)

#' État à l'ouverture : une seule variable ; « + comparer à une 2e
#' variable » propose ensuite le réglage par défaut de la variable 2
ETAT_EXPLORER_INITIAL <- local({
  e <- ETAT_EXPLORER_DEFAUT
  e[[2]]$variable <- ""
  e
})

# Couleurs : variable 1 dans le ton de l'application, variable 2 en bleu ;
# barres en teinte claire, moyenne de strate en teinte grisée
COULEURS_EXPLORER <- list(
  list(trait = "#b5542d", barre = "#e4b7a3", strate_barre = "#d6cdc2", figure = "rond"),
  list(trait = "#2f6f8f", barre = "#a9c6d6", strate_barre = "#c9d3d8", figure = "carre")
)

#' Interface de la rubrique Explorer les comptes
#' @param id identifiant du module
mod_explorer_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf ex", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Explorer les comptes
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_strates,reference chargeurs
#'   (remplaçables en test), comme pour la rubrique Dette
#' @param charger_fonctions chargeur des balances par fonction
#' @param charger_agregats chargeur des agrégats repris de l'OFGL
mod_explorer_server <- function(id, collectivite_rv,
                                charger_historique = historique_vue_ensemble,
                                charger_strates = series_strate_ofgl,
                                reference = collectivites_reference,
                                charger_fonctions = balances_fonction_dgfip,
                                charger_agregats = agregats_ofgl_collectivite) {
  shiny::moduleServer(id, function(input, output, session) {
    socle <- rubrique_pluriannuelle(input, collectivite_rv, charger_historique, charger_strates, reference, completer = completer_ratios)
    collectivite <- socle$collectivite
    donnees <- socle$donnees
    # Dépenses d'équipement par fonction (balances DGFiP nature × fonction)
    # Agrégats repris tels quels de l'OFGL (fiscalité, trésorerie, action sociale…)
    agregats <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      tryCatch(charger_agregats(col$siren, col$famille), error = function(e) NULL)
    })
    # Nomenclature d'origine (par défaut) ou fonctions converties en M57
    conversion <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$conversion, conversion(isTRUE(input$conversion)))
    fonctions <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      shiny::withProgress(message = "Chargement des dépenses par fonction", detail = col$nom, value = 0.5, {
        historique_equipement_fonction(col$siren, col$famille, col$population, charger = charger_fonctions,
                                       convertir = conversion())
      })
    })

    # Réglages des deux variables : choix d'un champ, ou réinitialisation
    etat <- shiny::reactiveVal(ETAT_EXPLORER_INITIAL)
    shiny::observeEvent(input$ajouter, {
      e <- etat()
      e[[2]] <- ETAT_EXPLORER_DEFAUT[[2]]
      etat(e)
    })
    shiny::observeEvent(input$choix, {
      choix <- input$choix
      k <- as.integer(choix$k)
      shiny::req(k %in% 1:2, choix$champ %in% c("variable", "presentation", "forme", "strate", "valeurs"))
      e <- etat()
      valeur <- choix$valeur
      if (choix$champ %in% c("strate", "valeurs")) valeur <- isTRUE(valeur)
      if (choix$champ == "variable") {
        shiny::req(valeur == "" || valeur %in% names(catalogue_collectivite(fonctions())))
      }
      e[[k]][[choix$champ]] <- valeur
      etat(e)
    })
    shiny::observeEvent(input$reinitialiser, {
      k <- as.integer(input$reinitialiser)
      shiny::req(k %in% 1:2)
      e <- etat()
      e[[k]] <- ETAT_EXPLORER_DEFAUT[[k]]
      etat(e)
    })

    output$contenu <- shiny::renderUI({
      col <- collectivite()
      if (is.null(col)) {
        return(sf_message_rubrique("Explorer les comptes",
                                   "Choisissez une collectivité dans la barre ci-dessus pour explorer ses comptes."))
      }
      d <- donnees()
      if (is.null(d$ind) || nrow(d$ind) == 0) {
        return(sf_message_rubrique("Explorer les comptes",
                                   texte_indisponible(sprintf("Les comptes de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      f <- fonctions()
      ind <- ajouter_agregats_ofgl(ajouter_colonnes_fonctions(d$ind, f), agregats())
      # Panneaux « Affichage » restés ouverts d'un rendu à l'autre
      ouverts <- shiny::isolate(c(isTRUE(input$affichage_1), isTRUE(input$affichage_2)))
      ex_page(ind, d$strates, col, etat(), socle$periode(), session$ns,
              socle$elections(), fonctions = f, unite = socle$unite(), affichage_ouvert = ouverts)
    })
  })
}

#' Séries à tracer pour une variable (collectivité, puis strate si cochée)
#' @keywords internal
ex_series_variable <- function(k, reglage, ind, strates, population, dispo, source_annee,
                               catalogue = CATALOGUE_VARIABLES) {
  id <- reglage$variable
  if (is.null(id) || !nzchar(id) || !isTRUE(dispo$disponible[dispo$id == id])) return(NULL)
  fiche <- catalogue[[id]]
  sv <- serie_variable(id, reglage$presentation, ind, strates, population, catalogue)
  couleurs <- COULEURS_EXPLORER[[k]]
  libelle <- paste0(fiche$libelle, if (!is.null(sv$libelle_presentation) && reglage$presentation != "montant")
    paste0(" ", sv$libelle_presentation))
  list(k = k, fiche = fiche, unite = sv$unite, libelle = libelle, forme = reglage$forme,
       valeurs = sv$valeurs, couleurs = couleurs,
       source_annee = if (identical(fiche$source, "OFGL")) "agrégats OFGL" else source_annee,
       strate = if (isTRUE(reglage$strate) && isTRUE(dispo$strate[dispo$id == id]) && any(!is.na(sv$strate))) sv$strate,
       montant_strate = reglage$presentation == "montant" && fiche$nature == "montant",
       afficher_valeurs = isTRUE(reglage$valeurs))
}

ex_page <- function(ind, strates, col, etat, periode = range(ind$exercice), ns = shiny::NS(NULL),
                    afficher_elections = FALSE, fonctions = NULL, unite = "M€", affichage_ouvert = c(FALSE, FALSE)) {
  ind <- ind[order(ind$exercice), ]
  exercices_disponibles <- ind$exercice
  catalogue <- catalogue_collectivite(fonctions)
  dispo <- disponibilite_variables(ind, strates, catalogue)
  # La base 100 part de la première année de la période : restriction avant calcul
  ind <- ind[ind$exercice >= periode[1] & ind$exercice <= periode[2], ]
  if (!is.null(strates) && nrow(strates) > 0) {
    strates <- strates[strates$exercice >= periode[1] & strates$exercice <= periode[2], ]
  }
  ex <- ind$exercice
  # Population de chaque exercice (montants par habitant)
  pop <- population_de(ind, col)
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")
  elections <- annees_electorales(col$strate)
  st_libelle <- if (!is.null(strates) && nrow(strates) > 0) sub("^des ", "", utils::tail(strates$libelle, 1))

  variables <- Filter(Negate(is.null), lapply(1:2, function(k) {
    ex_series_variable(k, etat[[k]], ind, strates, pop, dispo, source_annee, catalogue)
  }))
  unites <- unique(vapply(variables, `[[`, "", "unite"))
  echelles <- lapply(unites, function(u) {
    sur_echelle <- Filter(function(v) v$unite == u, variables)
    list(unite = u, unite_montant = if (u == "€") unite else NULL,
         couleur = sur_echelle[[1]]$couleurs$trait)
  })
  formater <- function(x, v) {
    e <- echelles[[match(v$unite, unites)]]
    format_unite(x, v$unite, e$unite_montant %||% "M€")
  }
  # Étiquettes de valeurs : nombre seul, l'unité étant sur l'axe et dans la légende
  court <- function(x, v) {
    switch(v$unite,
           "€" = { u <- UNITES_MONTANT[[unite]]; format_nombre(x / u[1], u[2]) },
           "€/hab" = format_nombre(x, 0),
           "indice" = format_nombre(x, 0),
           format_nombre(x, 1))
  }

  series <- list()
  legende <- list()
  for (v in variables) {
    echelle <- match(v$unite, unites)
    barres <- v$forme == "barres"
    est_fonction <- v$fiche$famille == "Équipement par fonction"
    series[[length(series) + 1]] <- list(
      nom = v$libelle, valeurs = v$valeurs, forme = v$forme, echelle = echelle,
      couleur = if (barres) v$couleurs$barre else v$couleurs$trait, figure = v$couleurs$figure,
      detail = paste0(sprintf("%s %s : %s\n%s · %s", v$libelle, ex, formater(v$valeurs, v), col$nom,
                              if (est_fonction) "balance DGFiP par fonction" else v$source_annee),
                      if (est_fonction) texte_conversion(fonctions, ex, sub("^fonction_", "", v$fiche$id)) else ""),
      etiquettes = if (v$afficher_valeurs) court(v$valeurs, v), couleur_texte = v$couleurs$trait
    )
    dernier <- utils::tail(which(!is.na(v$valeurs)), 1)
    legende[[length(legende) + 1]] <- list(
      nom = v$libelle, couleur = if (barres) v$couleurs$barre else v$couleurs$trait, barre = barres,
      figure = if (!barres) v$couleurs$figure, couleur_valeur = v$couleurs$trait,
      valeur = if (length(dernier) == 1) sprintf("%s en %s", formater(v$valeurs[dernier], v), ex[dernier]) else "–"
    )
    if (!is.null(v$strate)) {
      nom_strate <- paste0(moyenne_groupe(strates), if (v$montant_strate) " (même population)")
      series[[length(series) + 1]] <- list(
        nom = nom_strate, valeurs = v$strate, forme = v$forme, echelle = echelle,
        couleur = if (barres) v$couleurs$strate_barre else v$couleurs$trait, tirets = TRUE,
        figure = v$couleurs$figure,
        detail = sprintf("%s %s, %s : %s\nMoyenne OFGL des %s%s", v$fiche$libelle, ex, tolower(nom_strate),
                         formater(v$strate, v), st_libelle %||% "collectivités de même taille",
                         if (v$montant_strate) sprintf(", ramenée à ses %s habitants", format_nombre(pop)) else "")
      )
      dernier_st <- utils::tail(which(!is.na(v$strate)), 1)
      legende[[length(legende) + 1]] <- list(
        nom = sprintf("%s, %s%s", v$fiche$libelle, moyenne_groupe(strates, FALSE), if (v$montant_strate) " (même population)" else ""), couleur = if (barres) v$couleurs$strate_barre else v$couleurs$trait,
        barre = barres, tirets = !barres, figure = if (!barres) v$couleurs$figure, couleur_valeur = v$couleurs$trait,
        valeur = if (length(dernier_st) == 1) formater(v$strate[dernier_st], v) else "–"
      )
    }
  }

  avec_fonctions <- any(vapply(variables, function(v) v$fiche$famille == "Équipement par fonction", TRUE))
  id_table <- ns("table_fonctions")
  graphique <- if (length(series) == 0) {
    shiny::tags$p(class = "ex-vide", "Choisissez au moins une variable disponible pour afficher le graphique.")
  } else {
    shiny::tagList(
      dt_legende(legende),
      graphique_explorer(ex, series, echelles, titre = paste(vapply(variables, `[[`, "", "libelle"), collapse = " et "),
                         reperes = elections, estimees = if (avec_fonctions) fonctions$converties,
                         largeur = 760, hauteur = 245),

      if (avec_fonctions && (length(fonctions$ruptures) > 0 || length(fonctions$converties) > 0)) {
        shiny::tags$p(class = "sf-explication",
                      if (length(fonctions$converties) > 0) inv_texte_conversion(fonctions, ex, id_table)
                      else shiny::tagList(
                        sprintf("Fonctions suivies depuis le passage en %s (%s). La case « Convertir en M57 (estimation) » permet de remonter avant.",
                                fonctions$nomenclature, min(fonctions$par_fonction$exercice)),
                        lien_table_correspondance(id_table)))
      }
    )
  }

  # Bulle « ? » du graphique : échelles, puis définition des variables
  aide_echelles <- if (length(echelles) > 1) sprintf(
    "L'échelle de gauche porte %s, celle de droite %s.",
    tolower(variables[[1]]$libelle),
    tolower(variables[[match(unites[2], vapply(variables, `[[`, "", "unite"))]]$libelle))
  aide <- shiny::tagList(aide_echelles, if (!is.null(aide_echelles)) list(shiny::tags$br(), shiny::tags$br()),
                         lapply(variables, function(v) shiny::tagList(shiny::tags$b(v$fiche$libelle), ". ",
                                                                      v$fiche$aide, shiny::tags$br())))
  annees_ofgl <- ind$exercice[ind$source == "OFGL"]
  shiny::tagList(
    entete_pluriannuel(ns, col, "Explorer les comptes", mention_strate(strates), exercices_disponibles,
                       periode, elections, afficher_elections, unite),
    shiny::div(class = paste("ex-variables", if (!nzchar(etat[[2]]$variable %||% "")) "ex-variables--une"),
               lapply(1:2, function(k) ex_bloc_variable(k, etat[[k]], dispo, pop, ns, catalogue,
                                                        fonctions$raison, fonctions, isTRUE(affichage_ouvert[k])))),
    shiny::div(class = paste("ve-carte sf-carte ex-graphique", if (afficher_elections) "dt-elections"),
               if (length(series) > 0) shiny::div(
                 class = "ve-carte-actions",
                 dirfi(definition = aide, analyse = ex_lecture(variables[[1]], ex, col, formater),
                       precautions = c(
                         if (identical(variables[[1]]$unite, "€/hab")) PRECAUTION_PAR_HABITANT,
                         if (variables[[1]]$unite %in% c("€", "€/hab")) "Les montants sont exprimés en euros courants, inflation comprise.",
                         if (identical(etat[[1]]$presentation, "base100")) "En base 100, la première année de la période vaut 100. Le graphique montre l'évolution, et non le niveau.")),
                 bouton_image()),
               graphique),
    pied_sources(sprintf(paste(
      "Balance comptable DGFiP (budget principal, réalisé, définitions OFGL)%s ;",
      "moyennes des collectivités de même taille : bases consolidées OFGL ; population de chaque année : OFGL (comptes individuels DGFiP avant 2018).%s Survolez une barre ou un point pour le détail."),
      if (length(annees_ofgl) > 0) sprintf(", agrégats OFGL pour %s", paste(unique(range(annees_ofgl)), collapse = "-")) else "",
      paste0(ex_source_ofgl(variables), ex_source_fonctions(variables, fonctions)))),
    table_correspondance_dialogue(id_table)
  )
}

#' Commandes d'une variable : choix, présentation, forme, moyenne de strate,
#' réinitialisation
#' @keywords internal
ex_bloc_variable <- function(k, reglage, dispo, population, ns, catalogue = CATALOGUE_VARIABLES,
                             raison_fonctions = NULL, fonctions = NULL, ouvert = FALSE) {
  envoyer <- function(champ, valeur) ve_js(ns, "choix", sprintf("{k: %d, champ: '%s', valeur: %s}", k, champ, valeur))
  id <- reglage$variable %||% ""
  fiche <- if (nzchar(id)) catalogue[[id]]
  ratio <- !is.null(fiche) && fiche$nature == "ratio"
  a_pop <- any(!is.na(population) & population > 0)
  ligne_dispo <- dispo[dispo$id == id, ]
  strate_possible <- nrow(ligne_dispo) == 1 && ligne_dispo$strate && ligne_dispo$disponible

  options_variables <- lapply(FAMILLES_VARIABLES, function(famille) {
    fiches <- Filter(function(f) f$famille == famille, catalogue)
    if (length(fiches) == 0) {
      # Famille sans variable pour cette collectivité (fonctions) : grisée, avec la raison
      return(shiny::tags$optgroup(label = famille, shiny::tags$option(
        disabled = NA, value = "", raison_fonctions %||% "Non disponible pour cette collectivité")))
    }
    shiny::tags$optgroup(label = famille, lapply(fiches, function(f) {
      ok <- isTRUE(dispo$disponible[dispo$id == f$id])
      shiny::tags$option(value = f$id, selected = if (f$id == id) NA, disabled = if (!ok) NA,
                         title = if (!ok) dispo$raison[dispo$id == f$id],
                         if (ok) f$libelle else paste0(f$libelle, " (non disponible)"))
    }))
  })
  # Présentations autres que Total / Par habitant (liste déroulante à côté
  # de l'interrupteur, dans le menu Affichage)
  autres <- setdiff(names(PRESENTATIONS), c("montant", "habitant"))
  autre_active <- reglage$presentation %in% autres
  presentations_autres <- c(
    list(shiny::tags$option(value = "", selected = if (!autre_active) NA, "Autre présentation…")),
    lapply(autres, function(p) shiny::tags$option(value = p, selected = if (p == reglage$presentation) NA,
                                                  PRESENTATIONS[[p]])))
  # Variable 2 absente : un simple lien pour l'ajouter
  if (k == 2 && is.null(fiche)) {
    return(shiny::tags$button(type = "button", class = "ex-ajouter", onclick = ve_js(ns, "ajouter", "Date.now()"),
                              "+ comparer à une 2e variable"))
  }
  # Interrupteur Total | Par habitant (variables en montant)
  bouton_vue <- function(p, libelle) {
    actif <- identical(reglage$presentation, p)
    shiny::tags$button(type = "button", class = if (actif) "actif", `aria-pressed` = if (actif) "true" else "false",
                       disabled = if (p == "habitant" && !a_pop) NA,
                       onclick = envoyer("presentation", sprintf("'%s'", p)), libelle)
  }
  bouton_forme <- function(forme, libelle) {
    actif <- identical(reglage$forme, forme)
    shiny::tags$button(type = "button", class = if (actif) "actif", `aria-pressed` = if (actif) "true" else "false",
                       onclick = envoyer("forme", sprintf("'%s'", forme)), libelle)
  }

  shiny::div(
    class = paste0("ex-bloc ex-bloc--", k),
    shiny::div(
      class = "ex-bloc-entete",
      shiny::span(class = "ex-bloc-titre",
                  shiny::span(class = "ex-pastille"),
                  if (k == 1) "Que voulez-vous voir ?" else "Comparer à"),
      if (!is.null(fiche)) ve_aide(fiche$aide),
      if (k == 2) shiny::tags$button(type = "button", class = "ex-reinitialiser", title = "Retirer la 2e variable",
                                     onclick = envoyer("variable", "''"), "× Retirer")
    ),
    shiny::tags$select(
      class = "ve-unite ex-choix", `aria-label` = if (k == 1) "Variable" else "Deuxième variable",
      onchange = envoyer("variable", "this.value"),
      if (k == 2) shiny::tags$option(value = "", selected = if (!nzchar(id)) NA, "— Aucune —"),
      options_variables
    ),
    shiny::div(
      class = "ex-bloc-options",
      shiny::tags$details(
        class = "ex-affichage", open = if (ouvert) NA,
        ontoggle = sprintf("Shiny.setInputValue('%s', this.open)", ns(paste0("affichage_", k))),
        shiny::tags$summary(mbl_icon("sliders"), "Affichage"),
        shiny::div(
          class = "ex-affichage-contenu",
          if (!ratio && !is.null(fiche)) shiny::div(
            class = "ex-affichage-ligne", shiny::span("Présentation"),
            shiny::div(class = "rd-interrupteur mbl-segments ex-vue", role = "group", `aria-label` = "Montant ou par habitant",
                       bouton_vue("montant", "Total"), bouton_vue("habitant", "Par habitant")),
            shiny::tags$select(class = paste("ve-unite ex-autre-presentation", if (autre_active) "actif"),
                               `aria-label` = "Autre présentation",
                               onchange = paste("if (this.value)", envoyer("presentation", "this.value")),
                               presentations_autres)),
          shiny::div(class = "ex-affichage-ligne", shiny::span("Graphique"),
            shiny::div(class = "rd-interrupteur mbl-segments", role = "group", `aria-label` = "Forme du graphique",
                       bouton_forme("barres", "Barres"), bouton_forme("courbe", "Courbe"))),
          shiny::tags$label(
            class = paste("sf-bascule ex-bascule-strate", if (!strate_possible) "ex-bascule--inactive"),
            title = if (!strate_possible && !is.null(fiche)) "Moyenne des collectivités de même taille non disponible pour cette variable",
            shiny::tags$input(type = "checkbox", checked = if (isTRUE(reglage$strate) && strate_possible) NA,
                              disabled = if (!strate_possible) NA, onchange = envoyer("strate", "this.checked")),
            shiny::span("Moyenne de même taille")
          ),
          shiny::tags$label(
            class = paste("sf-bascule ex-bascule-valeurs", if (is.null(fiche)) "ex-bascule--inactive"),
            title = "Écrire la valeur de chaque année sur le graphique",
            shiny::tags$input(type = "checkbox", checked = if (isTRUE(reglage$valeurs)) NA, disabled = if (is.null(fiche)) NA,
                              onchange = envoyer("valeurs", "this.checked")),
            shiny::span("Valeurs")
          ),
          # Fonctions d'une collectivité qui a changé de nomenclature : conversion en M57
          if (!is.null(fiche) && fiche$famille == "Équipement par fonction" &&
              (length(fonctions$ruptures) > 0 || length(fonctions$converties) > 0)) shiny::tags$label(
            class = "sf-bascule ex-bascule-conversion",
            title = "Reclasse en M57 les années tenues dans l'ancienne nomenclature (table de correspondance indicative)",
            shiny::tags$input(type = "checkbox", checked = if (isTRUE(fonctions$convertir)) NA,
                              onchange = ve_js(ns, "conversion", "this.checked")),
            shiny::span("Convertir en M57 (estimation)")
          ),
          shiny::tags$button(type = "button", class = "ex-reinitialiser",
                             title = if (k == 1) "Revenir aux dépenses d'équipement, en montant et en barres"
                                     else "Revenir au taux d'épargne brute, en courbe",
                             onclick = ve_js(ns, "reinitialiser", k),
                             mbl_icon("reset"), "Réinitialiser")
        )
      )
    )
  )
}

#' Variable en sujet de phrase (« ses dépenses d'équipement »), avec
#' l'accord en nombre du verbe qui suit
#'
#' Un libellé dont le premier mot n'est pas connu est cité entre guillemets.
#' @keywords internal
ex_sujet <- function(libelle) {
  mot <- tolower(sub("[ '].*$", "", libelle))
  determinant <- c(
    recettes = "ses", `dépenses` = "ses", `impôts` = "ses", subventions = "ses", nouveaux = "ses",
    `épargne` = "son", endettement = "son", taux = "son", dotation = "sa", `capacité` = "sa", dette = "sa",
    `intérêts` = "les", encours = "l'", `annuité` = "l'", `évolution` = "l'", capital = "le",
    part = "la", `rigidité` = "la")[mot]
  if (is.na(determinant)) return(sprintf("l'indicateur « %s »", libelle))
  paste0(determinant, if (determinant != "l'") " ", tolower_premiere(libelle))
}

#' Verbe et valeur, selon l'unité affichée
#' @keywords internal
ex_valeur <- function(v, x, formater) {
  pluriel <- grepl("^(ses|les) ", ex_sujet(v$fiche$libelle))
  ratio <- identical(v$fiche$nature, "ratio")
  if (v$unite == "%" && !ratio) {
    return(paste(if (pluriel) "représentent" else "représente", format_pct(x),
                 if (grepl("dépenses de fonctionnement$", v$libelle)) "des dépenses de fonctionnement"
                 else "des recettes de fonctionnement"))
  }
  verbe <- if (ratio || x < 0 || v$unite == "indice") c("s'établit à", "s'établissent à") else c("s'élève à", "s'élèvent à")
  paste(verbe[1 + pluriel],
        if (v$unite == "€/hab") paste(format_nombre(x, 0), "€ par habitant") else formater(x, v),
        if (v$unite == "indice") "en base 100") |> trimws()
}

#' Phrase de lecture sous le graphique : dernière valeur de la première
#' variable, et son évolution depuis le début de la période
#' @keywords internal
ex_lecture <- function(v, ex, col, formater) {
  ok <- which(!is.na(v$valeurs))
  if (length(ok) == 0) return(NULL)
  der <- utils::tail(ok, 1)
  pre <- ok[1]
  phrase <- sprintf("En %s, %s %s", ex[der], ex_sujet(v$fiche$libelle), ex_valeur(v, v$valeurs[der], formater))
  if (der > pre && v$unite != "%" && !is.na(v$valeurs[pre]) && v$valeurs[pre] > 0 && v$valeurs[der] >= 0) {
    variation <- 100 * (v$valeurs[der] / v$valeurs[pre] - 1)
    phrase <- paste0(phrase, if (abs(variation) < 1) sprintf(", stable par rapport à %s", ex[pre])
                     else sprintf(", %s %s par rapport à %s (%s)", if (variation > 0) "en hausse de" else "en baisse de",
                                  format_pct(abs(variation)), ex[pre], formater(v$valeurs[pre], v)))
  } else if (der > pre && v$unite == "%") {
    phrase <- paste0(phrase, sprintf(" (%s en %s)", formater(v$valeurs[pre], v), ex[pre]))
  }
  paste0(phrase, ".")
}

#' Mention des sources pour les variables par fonction affichées
#' @keywords internal
ex_source_fonctions <- function(variables, fonctions) {
  if (!any(vapply(variables, function(v) v$fiche$famille == "Équipement par fonction", TRUE))) return("")
  pf <- fonctions$par_fonction
  if (length(fonctions$converties) > 0) {
    return(sprintf(paste(" Dépenses par fonction : balances DGFiP par fonction, années %s converties en M57 par Mon",
                         "budget local (table de correspondance indicative) ; pas de moyenne des collectivités de même taille par fonction."),
                   paste(range(fonctions$converties), collapse = "-")))
  }
  sprintf(paste(" Dépenses par fonction : balances DGFiP par fonction, nomenclature %s depuis %s%s ;",
                "pas de moyenne des collectivités de même taille par fonction."),
          fonctions$nomenclature, min(pf$exercice),
          if (length(fonctions$ruptures) > 0) sprintf(" (années %s dans une autre nomenclature, non comparables)",
                                                      paste(range(fonctions$ruptures), collapse = "-")) else "")
}

#' Mention des sources pour les agrégats repris de l'OFGL affichés
#' @keywords internal
ex_source_ofgl <- function(variables) {
  noms <- unlist(lapply(variables, function(v) if (identical(v$fiche$source, "OFGL")) tolower(v$fiche$libelle)))
  if (length(noms) == 0) return("")
  sprintf(" %s : agrégats OFGL (bases consolidées, budget principal), toutes années.",
          paste0(toupper(substr(paste(noms, collapse = ", "), 1, 1)), substring(paste(noms, collapse = ", "), 2)))
}
