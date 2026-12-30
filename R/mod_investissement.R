# Rubrique « Investissement » du mode citoyen : quatre tuiles, deux par ligne,
# pluriannuelles (balance DGFiP complétée par l'OFGL ; dépenses par fonction :
# balances DGFiP nature × fonction ; moyennes de strate OFGL) :
#   1. les dépenses d'investissement, en total et par habitant, face à la strate
#   2. à quoi sert l'investissement : répartition par fonction d'une année
#   3. l'évolution des principales fonctions (nomenclature la plus récente)
#   4. le financement de l'investissement par l'épargne
# Période et années électorales comme les rubriques Dette et Santé financière.

#' Interface de la rubrique Investissement
#' @param id identifiant du module
mod_investissement_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf dt inv", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Investissement
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_strates,reference,charger_fonctions
#'   chargeurs (remplaçables en test)
mod_investissement_server <- function(id, collectivite_rv,
                                      charger_historique = historique_vue_ensemble,
                                      charger_strates = series_strate_ofgl,
                                      reference = collectivites_reference,
                                      charger_fonctions = balances_fonction_dgfip) {
  shiny::moduleServer(id, function(input, output, session) {
    socle <- rubrique_pluriannuelle(input, collectivite_rv, charger_historique, charger_strates, reference,
                                    completer = completer_ratios)
    # Fonctions converties en M57 par défaut (série longue, estimée) ; ou
    # chaque année dans sa nomenclature d'origine
    conversion <- shiny::reactiveVal(TRUE)
    shiny::observeEvent(input$conversion, conversion(isTRUE(input$conversion)))
    fonctions <- shiny::reactive({
      col <- socle$collectivite()
      shiny::req(col)
      shiny::withProgress(message = "Chargement des dépenses par fonction", detail = col$nom, value = 0.5, {
        historique_equipement_fonction(col$siren, col$famille, col$population, charger = charger_fonctions,
                                       convertir = conversion())
      })
    })

    # Année de la tuile « À quoi sert l'investissement ? » : menu propre à la
    # tuile ; NULL = fin de la période (retour à ce réglage quand la période
    # ou la collectivité change)
    annee_repartition <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$annee_repartition, annee_repartition(as.integer(input$annee_repartition)))
    shiny::observeEvent(socle$periode(), annee_repartition(NULL), ignoreInit = TRUE)
    shiny::observeEvent(socle$collectivite(), annee_repartition(NULL), ignoreInit = TRUE)

    output$contenu <- shiny::renderUI({
      col <- socle$collectivite()
      if (is.null(col)) {
        return(sf_message_rubrique("Investissement",
                                   "Choisissez une collectivité dans la barre ci-dessus pour voir ses investissements."))
      }
      d <- socle$donnees()
      if (is.null(d$ind) || nrow(d$ind) == 0) {
        return(sf_message_rubrique("Investissement",
                                   texte_indisponible(sprintf("Les comptes de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      inv_page(d$ind, d$strates, fonctions(), col, socle$periode(), session$ns, socle$elections(), socle$unite(),
               annee_repartition = annee_repartition())
    })
  })
}

# Couleurs des fonctions suivies (cinq premières)
COULEURS_FONCTIONS <- c("#b5542d", "#2f6f8f", "#5a6e3a", "#c08a2e", "#7a4f8a")

inv_page <- function(ind, strates, fonctions, col, periode = range(ind$exercice), ns = shiny::NS(NULL),
                     afficher_elections = FALSE, unite = "M€", annee_repartition = NULL) {
  ind <- ind[order(ind$exercice), ]
  exercices_disponibles <- ind$exercice
  ind <- restreindre_periode(ind, periode)
  strates <- restreindre_periode(strates, periode)
  st <- if (!is.null(strates) && nrow(strates) > 0) strates[match(ind$exercice, strates$exercice), ] else NULL
  elections <- annees_electorales(col$strate)
  annees_ofgl <- ind$exercice[ind$source == "OFGL"]

  shiny::tagList(
    entete_pluriannuel(ns, col, "Investissement", mention_strate(strates), exercices_disponibles,
                       periode, elections, afficher_elections, unite,
                       autres = inv_ligne_conversion(fonctions, ns),
                       actifs_autres = as.integer(!isTRUE(fonctions$convertir) && !is.null(inv_ligne_conversion(fonctions, ns)))),
    shiny::div(
      class = paste("sf-grille", if (afficher_elections) "dt-elections"),
      inv_carte_depenses(ind, st, col, elections, unite),
      inv_carte_repartition(fonctions, periode, ns("table_fonctions"), unite,
                            annee = annee_repartition, id_annee = ns("annee_repartition")),
      inv_carte_evolution(fonctions, periode, elections, ns("table_fonctions"), unite),
      sf_carte_financement(ind, st, elections, unite)
    ),
    ic_note_contexte(col, "investissement", max(ind$exercice)),
    pied_sources(sprintf(paste(
      "Balance comptable DGFiP (budget principal, réalisé, définitions OFGL)%s ;",
      "dépenses par fonction : balances DGFiP par fonction (à partir de 2012, communes de 3 500 habitants et plus) ;",
      "moyennes des collectivités comparables : bases consolidées OFGL. Survolez une barre ou un point pour le détail."),
      if (length(annees_ofgl) > 0) sprintf(", agrégats OFGL pour %s", paste(unique(range(annees_ofgl)), collapse = "-")) else "")),
    table_correspondance_dialogue(ns("table_fonctions"))
  )
}

#' Ligne « Convertir les fonctions en M57 (estimation) » du menu
#' « Affichage », seulement si la collectivité a changé de nomenclature
#' @keywords internal
inv_ligne_conversion <- function(fonctions, ns) {
  if (length(fonctions$ruptures) == 0 && length(fonctions$converties) == 0) return(NULL)
  ligne_affichage(
    "Convertir les fonctions en M57 (estimation)",
    case_affichage(ns, "conversion", isTRUE(fonctions$convertir),
                   paste("La case reclasse les années antérieures en M57 selon une table de correspondance",
                         "indicative. Sans elle, chaque année reste dans sa nomenclature.")))
}

#' Phrase sur les années converties, avec la part estimée par une règle
#' approximative, et le lien vers la table
#' @keywords internal
inv_texte_conversion <- function(fonctions, annees, id_table) {
  converties <- intersect(fonctions$converties, annees)
  if (length(converties) == 0) return(NULL)
  f <- fonctions$fiabilite
  f <- f[f$exercice %in% converties, ]
  approx <- if (nrow(f) > 0) 100 * sum(f$montant[f$fiabilite == "approximative"]) / sum(f$montant) else 0
  shiny::tagList(
    sprintf("Les années %s sont converties en M57 depuis la %s, par estimation (%s %% des montants par une règle approximative).",
            paste(unique(range(converties)), collapse = "-"), paste(fonctions$origines, collapse = ", "),
            format_nombre(approx, 0)),
    lien_table_correspondance(id_table)
  )
}

#' Tuile : dépenses d'investissement, total (barres) et par habitant (courbes)
inv_carte_depenses <- function(ind, st, col, reperes = NULL, unite = "M€") {
  ex <- ind$exercice
  # Population de chaque exercice
  pop <- population_de(ind, col)
  a_pop <- any(!is.na(pop) & pop > 0)
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")
  inv <- colonne(ind, "investissement")
  par_hab <- par_habitant(inv, pop)
  barres <- list(list(
    nom = col$nom, valeurs = inv, couleur = COULEURS_DETTE[["barre_collectivite"]],
    detail = sprintf("Dépenses d'investissement %s : %s\ndont équipement %s, subventions versées %s · %s", ex,
                     format_montant(inv, unite), format_montant(colonne(ind, "depenses_equipement"), unite),
                     format_montant(colonne(ind, "subventions_equipement"), unite), source_annee)
  ))
  courbes <- list(list(
    nom = col$nom, valeurs = round(par_hab), couleur = COULEURS_DETTE[["collectivite"]],
    detail = sprintf("Investissement par habitant %s : %s", ex, format_euros(par_hab))
  ))
  inv_strate <- if (!is.null(st)) colonne(st, "investissement")
  a_strate <- a_pop && !is.null(inv_strate) && any(!is.na(inv_strate))
  if (a_strate) {
    barres[[2]] <- list(
      nom = nom_groupe(st), valeurs = inv_strate * pop, couleur = COULEURS_DETTE[["barre_strate"]], classe = CLASSE_STRATE,
      detail = sprintf("%s %s, ramenée à %s habitants : %s\n(%s par habitant)", moyenne_groupe(st), ex,
                       format_nombre(pop), format_montant(inv_strate * pop, unite), format_euros(inv_strate))
    )
    courbes[[2]] <- list(
      nom = nom_groupe(st), valeurs = round(inv_strate), couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
      classe = CLASSE_STRATE,
      detail = sprintf("%s %s : %s par habitant", moyenne_groupe(st), ex, format_euros(inv_strate))
    )
  }
  dernier <- utils::tail(which(!is.na(inv)), 1)
  dernier_st <- if (a_strate) utils::tail(which(!is.na(inv_strate)), 1)
  a_st_hab <- a_strate && length(dernier_st) == 1
  vue_total <- vue_bloc(
    "total",
    dt_legende(list(list(nom = sprintf("Investissement %s", col$nom), couleur = COULEURS_DETTE[["barre_collectivite"]],
                         barre = TRUE,
                         valeur = if (length(dernier) == 1) sprintf("%s en %s", format_montant(inv[dernier], unite), ex[dernier])))),
    graphique_barres(ex, barres[1], titre = "Dépenses d'investissement", unite = unite, reperes = reperes, afficher_valeurs = TRUE)
  )
  vue_habitant <- if (a_pop) vue_bloc(
    "habitant",
    dt_legende(c(
      list(list(nom = col$nom, couleur = COULEURS_DETTE[["collectivite"]],
                valeur = if (length(dernier) == 1) sprintf("%s/hab en %s", format_euros(par_hab[dernier]), ex[dernier]))),
      if (a_st_hab) list(list(nom = moyenne_groupe(st), couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
                              famille = "strate", valeur = sprintf("%s/hab", format_euros(inv_strate[dernier_st]))))
    ), strate = a_st_hab),
    graphique_taux(ex, courbes, titre = "Dépenses d'investissement par habitant", suffixe = " €", haut_min = 0,
                   reperes = reperes, afficher_valeurs = TRUE)
  )
  moyenne_periode <- mean(inv, na.rm = TRUE)
  avis <- dirfi(
    analyse = if (length(dernier) == 1) sprintf(
      "En %s, elle a investi %s%s. Sur la période, l'investissement atteint en moyenne %s par an.",
      ex[dernier], format_montant(inv[dernier], unite),
      if (a_pop) sprintf(", soit %s par habitant", format_euros(par_hab[dernier])) else "",
      format_montant(moyenne_periode, unite)),
    precautions = c(if (a_pop) PRECAUTION_PAR_HABITANT,
                    "Les montants sont exprimés en euros courants, inflation comprise."),
    hypotheses = paste("L'investissement suit souvent le cycle électoral. Il progresse en fin de mandat et ralentit après l'élection.",
                       "Le menu Affichage fait apparaître les années électorales."),
    a_voir = voir("Les dépenses d'équipement, année par année", "explorer_comptes")
  )
  dt_carte(
    "Dépenses d'investissement",
    "Ce que la collectivité investit chaque année dans les écoles, la voirie, les bâtiments et les équipements.",
    paste("Dépenses d'équipement (comptes 20, 21 et 23) et subventions d'équipement versées à d'autres",
          "(compte 204), hors remboursement de la dette (définitions OFGL)."),
    NULL,
    shiny::tagList(vue_total, vue_habitant),
    NULL,
    bascules = bascules_tuile(if (a_pop) bascule_vues(), case_valeurs()),
    classe = paste("sf-vue-total", if (a_st_hab) "sf-masque-strate"),
    dirfi = avis
  )
}

#' Tuile : répartition par fonction d'une année (chaque année avec sa propre
#' nomenclature)
#'
#' @param annee année choisie dans le menu de la tuile ; NULL : dernière année
#'   de la période
#' @param id_annee identifiant Shiny du menu d'année (NULL : pas de menu)
inv_carte_repartition <- function(fonctions, periode, id_table = "table_fonctions", unite = "M€",
                                  annee = NULL, id_annee = NULL) {
  titre <- "À quoi sert l'investissement ?"
  question <- "La répartition des dépenses d'équipement entre les grandes missions de la collectivité."
  aide <- paste("Dépenses d'équipement, subventions d'équipement versées comprises, ventilées par fonction",
                "(balances DGFiP par fonction). Les opérations non ventilables (non affectées à une mission)",
                "sont présentées à part.")
  toutes <- fonctions$toutes
  disponibles <- if (!is.null(toutes)) sort(unique(toutes$exercice))
  annees <- disponibles[disponibles <= periode[2]]
  choisie <- !is.null(annee) && length(annee) == 1 && annee %in% disponibles
  if (choisie) annees <- disponibles[disponibles <= annee]
  if (length(annees) == 0) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ex-vide", fonctions$raison %||%
                                    "Pas de dépenses par fonction pour cette période (publiées à partir de 2012)."),
                    NULL))
  }
  an <- max(annees)
  x <- toutes[toutes$exercice == an, ]
  x <- x[order(!x$ventilable, -x$montant), ]
  maximum <- max(x$montant[x$ventilable], 0)
  m57 <- startsWith(x$nomenclature[1], "M57")
  lignes <- lapply(seq_len(nrow(x)), function(i) {
    icone <- if (m57 || !x$ventilable[i]) unname(ICONES_FONCTIONS[x$fonction[i]]) else NA
    largeur <- if (maximum > 0) max(0, 100 * x$montant[i] / maximum) else 0
    shiny::div(
      class = paste("inv-fonction", if (!x$ventilable[i]) "inv-fonction--hors"),
      `data-info` = paste0(sprintf("%s %s : %s\n%s des dépenses d'équipement · nomenclature %s", x$libelle[i], an,
                                   format_montant(x$montant[i], unite), format_pct(x$part[i]), x$nomenclature[i]),
                           texte_conversion(fonctions, an, x$fonction[i])),
      shiny::span(class = "inv-fonction-icone", if (!is.na(icone)) mbl_icon(icone)),
      shiny::span(class = "inv-fonction-nom", x$libelle[i]),
      shiny::span(class = "inv-fonction-barre",
                  shiny::span(style = sprintf("width:%.1f%%", if (x$ventilable[i]) largeur else 0))),
      shiny::span(class = "inv-fonction-valeur", format_montant(x$montant[i], unite)),
      shiny::span(class = "inv-fonction-part", format_pct(x$part[i]))
    )
  })
  menu <- !is.null(id_annee) && length(disponibles) > 1
  autre_annee <- if (menu) "Pour une autre année, utilisez le menu de la tuile."
                 else "Pour une autre année, changez la fin de la période en haut de page."
  titre_tuile <- if (menu) titre else sprintf("%s (%s)", titre, an)
  commandes <- if (menu) bascules_tuile(selecteur_annee_tuile(
    disponibles, an, "Année affichée",
    onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", id_annee)))
  ventilables <- x[x$ventilable, ]
  note <- if (an %in% fonctions$converties) {
      shiny::tagList(sprintf("Année %s. %s", an, autre_annee),
                     inv_texte_conversion(fonctions, an, id_table))
    } else {
      shiny::tagList(
        paste(sprintf("Année %s, nomenclature %s. %s", an, x$nomenclature[1], autre_annee),
              inv_texte_nomenclatures(toutes)),
        if (length(fonctions$ruptures) > 0) lien_table_correspondance(id_table))
    }
  # Données exportées : toutes les années de la période, mission par mission
  t <- toutes[toutes$exercice >= periode[1] & toutes$exercice <= periode[2], ]
  t <- t[order(t$exercice, !t$ventilable, -t$montant), ]
  tableau <- if (nrow(t) > 0) data.frame(
    `Année` = t$exercice, Nomenclature = t$nomenclature, Fonction = t$fonction, Mission = t$libelle,
    `Montant (€)` = round(t$montant, 2), `Part (%)` = if (!is.null(t$part)) round(t$part, 2) else NA,
    Ventilable = ifelse(t$ventilable, "oui", "non"), check.names = FALSE)
  dt_carte(
    titre_tuile, question, shiny::tagList(aide, shiny::tags$br(), shiny::tags$br(), note), NULL,
    shiny::tagList(shiny::div(class = "inv-fonctions", lignes), donnees_tableau(tableau)),
    NULL, bascules = commandes,
    dirfi = dirfi(
      analyse = if (nrow(ventilables) > 0) sprintf(
        "En %s, « %s » a reçu %s des dépenses d'équipement%s.", an, ventilables$libelle[1], format_pct(ventilables$part[1]),
        if (nrow(ventilables) > 1) sprintf(", devant « %s » (%s)", ventilables$libelle[2], format_pct(ventilables$part[2])) else ""),
      precautions = c("La répartition par fonction est déclarée par la collectivité dans ses comptes et ne porte que sur les dépenses d'équipement.",
                      "Un grand chantier peut peser fortement sur la répartition d'une année. L'évolution des missions sur plusieurs exercices est plus significative.")
    )
  )
}

#' Tuile : évolution des cinq premières fonctions (nomenclature la plus récente)
inv_carte_evolution <- function(fonctions, periode, reperes = NULL, id_table = "table_fonctions", unite = "M€") {
  titre <- "Évolution des principales missions"
  question <- "Les dépenses d'équipement des cinq premières fonctions, année après année."
  aide <- paste("Dépenses d'équipement, subventions d'équipement versées comprises, des cinq fonctions les plus",
                "importantes la dernière année. Seules les années de la nomenclature la plus récente sont",
                "comparables fonction par fonction.")
  pf <- fonctions$par_fonction
  pf <- if (!is.null(pf)) pf[pf$ventilable & pf$exercice >= periode[1] & pf$exercice <= periode[2], ]
  annees <- if (!is.null(pf)) sort(unique(pf$exercice)) else integer()
  rupture <- if (length(fonctions$ruptures) > 0) sprintf(
    "Avant %s, la collectivité suivait une autre nomenclature (%s), dont les fonctions diffèrent. Ces années ne se comparent donc pas mission par mission.",
    min(fonctions$par_fonction$exercice), paste(range(fonctions$ruptures), collapse = "-")) else NULL
  if (length(annees) < 2) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ex-vide", fonctions$raison %||% paste(
                      "Moins de deux années comparables dans la période choisie.", rupture %||% "")),
                    if (length(fonctions$ruptures) > 0) shiny::tagList(
                      "Pour remonter avant le changement de nomenclature, cochez « Convertir les fonctions en M57 » dans le menu Affichage, en haut de page.",
                      lien_table_correspondance(id_table))))
  }
  derniere <- pf[pf$exercice == max(annees), ]
  codes <- utils::head(derniere$fonction[order(-derniere$montant)], 5)
  diviseur <- UNITES_MONTANT[[unite]][1]
  series <- lapply(seq_along(codes), function(k) {
    x <- pf[pf$fonction == codes[k], ]
    montant <- x$montant[match(annees, x$exercice)]
    montant[is.na(montant)] <- 0
    picto <- unname(ICONES_FONCTIONS[codes[k]])
    list(nom = x$libelle[1], valeurs = round(montant / diviseur, 2), montants = montant, couleur = COULEURS_FONCTIONS[k],
         picto = if (startsWith(fonctions$nomenclature %||% "", "M57") && !is.na(picto)) picto,
         detail = paste0(sprintf("%s %s : %s", x$libelle[1], annees, format_montant(montant, unite)),
                         texte_conversion(fonctions, annees, codes[k])))
  })
  premiere <- series[[1]]
  converties <- intersect(fonctions$converties, annees)
  # Seule réserve laissée sous le graphique : les années estimées
  alerte <- if (length(converties) > 0) shiny::tagList(
    sprintf("%s estimées (zone grisée) · ", paste(unique(range(converties)), collapse = "-")),
    lien_table_correspondance(id_table))
  note <- if (length(intersect(fonctions$converties, annees)) > 0) {
    shiny::tagList(sprintf("Nomenclature M57, de %s à %s.", min(annees), max(annees)),
                   inv_texte_conversion(fonctions, annees, id_table))
  } else {
    shiny::tagList(paste(c(sprintf("Nomenclature %s, de %s à %s.", fonctions$nomenclature, min(annees), max(annees)),
                           rupture), collapse = " "),
                   if (length(fonctions$ruptures) > 0) lien_table_correspondance(id_table))
  }
  dt_carte(
    titre, question, shiny::tagList(aide, shiny::tags$br(), shiny::tags$br(), note),
    dt_legende(lapply(series, function(s) list(
      nom = s$nom, couleur = s$couleur, picto = s$picto,
      valeur = sprintf("%s en %s", format_montant(utils::tail(s$montants, 1), unite), max(annees))))),
    graphique_taux(annees, series, titre = titre, suffixe = paste0(" ", unite), haut_min = 0, reperes = reperes,
                   estimees = fonctions$converties),
    alerte,
    dirfi = dirfi(
      analyse = sprintf("En %s, la première mission est « %s », avec %s.", max(annees), premiere$nom,
                        format_montant(utils::tail(premiere$montants, 1), unite)),
      hypotheses = if (length(converties) > 0) sprintf(
        "Pour les années %s, les fonctions de l'ancienne nomenclature sont converties en M57 avec une table de correspondance indicative.",
        paste(unique(range(converties)), collapse = "-")),
      precautions = "Les montants sont exprimés en euros courants, inflation comprise."
    )
  )
}

#' Phrase sur les nomenclatures successives (« M52 jusqu'en 2023, M57 depuis
#' 2024 »), vide s'il n'y en a qu'une
#' @keywords internal
inv_texte_nomenclatures <- function(toutes) {
  famille <- substr(toutes$nomenclature, 1, 3)
  bornes <- lapply(split(toutes$exercice, famille), range)
  if (length(bornes) < 2) return("")
  bornes <- bornes[order(vapply(bornes, `[`, 0, 1))]
  periodes <- vapply(names(bornes), function(n) sprintf("%s de %s à %s", n, bornes[[n]][1], bornes[[n]][2]), "")
  sprintf("Les fonctions changent avec la nomenclature (%s). Deux années de nomenclatures différentes ne se comparent donc pas mission par mission.",
          paste(periodes, collapse = ", "))
}
