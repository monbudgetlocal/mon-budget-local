# Rubrique « Dette » du mode citoyen : quatre tuiles pluriannuelles, sans
# PDF (balance DGFiP, complétée par l'OFGL ; moyennes de strate OFGL) :
#   1. l'encours par habitant, comparé à la strate
#   2. la capacité de désendettement, avec les seuils d'alerte
#   3. les nouveaux emprunts face aux remboursements (endettement net)
#   4. le coût et le poids de la dette : annuité, part des intérêts, poids de
#      l'annuité, taux d'intérêt apparent
# Détail des contrats, prêteurs, taux fixe / variable, échéancier : mode
# pro, à partir de l'annexe « état de la dette » du compte administratif.

#' Interface de la rubrique Dette
#' @param id identifiant du module
mod_dette_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf dt", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Dette
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_strates,reference chargeurs
#'   (remplaçables en test) ; charger_strates(siren, famille, exercices)
#'   renvoie le data.frame de series_strate_ofgl()
mod_dette_server <- function(id, collectivite_rv,
                             charger_historique = historique_vue_ensemble,
                             charger_strates = series_strate_ofgl,
                             reference = collectivites_reference) {
  shiny::moduleServer(id, function(input, output, session) {
    socle <- rubrique_pluriannuelle(input, collectivite_rv, charger_historique, charger_strates, reference)
    collectivite <- socle$collectivite
    donnees <- socle$donnees

    output$contenu <- shiny::renderUI({
      col <- collectivite()
      if (is.null(col)) {
        return(sf_message_rubrique("Dette", "Choisissez une collectivité dans la barre ci-dessus pour analyser sa dette."))
      }
      d <- donnees()
      if (is.null(d$ind) || nrow(d$ind) == 0) {
        return(sf_message_rubrique("Dette", texte_indisponible(sprintf("Les comptes de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      dt_page(d$ind, d$strates, col, socle$periode(), session$ns, socle$elections(), socle$unite())
    })
  })
}

sf_message_rubrique <- function(titre, texte) {
  shiny::div(class = "mbl-section-placeholder",
             shiny::tags$h2(titre),
             shiny::tags$p(class = "mbl-section-contexte", texte))
}

# Écart entre épargne de gestion et épargne brute au-delà duquel le service
# de la dette pèse lourd (en points de recettes de fonctionnement)
SEUIL_POIDS_DETTE <- 3

COULEURS_DETTE <- c(collectivite = "#b5542d", strate = "#8c7d6e", emprunts = "#5a6e3a",
                    remboursements = "#b5542d", net = "#2b2420", taux = "#2f6f8f",
                    # Barres des graphiques mixtes : teintes claires, les courbes passent devant
                    barre_collectivite = "#e4b7a3", barre_strate = "#d6cdc2")

# Moyenne de strate masquable dans toutes les tuiles à graphique : classe
# des séries de strate, qu'un lien discret de la légende affiche (masquées
# au départ, classe sf-masque-strate sur la tuile)
CLASSE_STRATE <- "gt-serie--strate"
# Séries de moyenne nationale masquables (menu « + Comparer », classe
# sf-masque-nationale sur la tuile)
CLASSE_NATIONALE <- "gt-serie--nationale"

#' Taux d'intérêt moyen apparent : intérêts de l'année / encours moyen
#' (moyenne des encours au 31 décembre de l'année et de la précédente)
#' @param exercices années, dans l'ordre ; une année manquante coupe la moyenne
taux_apparent <- function(interets, encours, exercices) {
  precedent <- encours[match(exercices - 1, exercices)]
  moyen <- ifelse(is.na(precedent), encours, (encours + precedent) / 2)
  ifelse(moyen > 0, round(100 * interets / moyen, 2), NA_real_)
}

#' Part des intérêts dans les dépenses réelles de fonctionnement, en %
part_interets <- function(interets, drf) {
  if (is.null(drf)) drf <- rep(NA_real_, length(interets))
  ifelse(!is.na(drf) & drf > 0, round(100 * interets / drf, 2), NA_real_)
}

#' Légende des courbes : trait, nom, valeur mise en avant
#' @keywords internal
dt_legende <- function(elements, strate = FALSE) {
  shiny::div(
    class = "sf-legende",
    lapply(elements, function(e) {
      # Famille de la série (barres, courbes…) : un clic sur l'entrée la masque
      # ou l'affiche (www/recettes_depenses.js) ; « strate » seule n'en est pas une
      famille <- setdiff(e$famille, c("strate", "nationale"))[1]
      cliquable <- !is.null(e$famille) && !is.na(famille)
      shiny::div(
        class = paste("sf-legende-item", if (!is.null(e$famille)) paste0("sf-legende--", e$famille, collapse = " "),
                      if (cliquable) "sf-legende-item--bascule"),
        `data-famille` = if (cliquable) famille,
        role = if (cliquable) "button", tabindex = if (cliquable) "0",
        `aria-pressed` = if (cliquable) (if (isTRUE(e$masque)) "false" else "true"),
        title = if (cliquable) "Cliquer pour masquer ou afficher",
        shiny::span(class = paste(if (isTRUE(e$barre)) "sf-legende-barre" else "sf-legende-trait",
                                  if (isTRUE(e$tirets)) "sf-legende-trait--tirets",
                                  if (!is.null(e$figure)) paste0("sf-legende-trait--", e$figure)),
                    style = sprintf("background:%s;color:%s", e$couleur, e$couleur)),
        if (!is.null(e$picto)) shiny::span(class = "sf-legende-picto", style = sprintf("color:%s", e$couleur),
                                           mbl_icon(e$picto)),
        shiny::span(class = "sf-legende-nom", e$nom),
        if (!is.null(e$valeur)) shiny::span(class = "sf-legende-valeur",
                                             style = sprintf("color:%s", e$couleur_valeur %||% couleur_texte(e$couleur)),
                                             e$valeur)
      )
    }),
    if (strate) lien_strate()
  )
}

#' Lien discret « + moyenne de la strate », en bout de légende : affiche ou
#' masque les séries de strate de la tuile (www/recettes_depenses.js)
#' @keywords internal
lien_strate <- function() {
  shiny::tags$button(type = "button", class = "sf-lien-strate", `aria-pressed` = "false",
                     title = "Comparer à la moyenne des collectivités de même taille",
                     "+ comparer à la moyenne")
}

#' Menu « + Comparer » en bout de légende : une case par moyenne (moyenne
#' nationale, moyenne de même taille…), décochées au départ ; chaque case
#' pose ou retire la classe sf-masque-<masque> de la tuile
#' (www/recettes_depenses.js), toutes les cases de même masque de la tuile
#' restant synchronisées
#' @param options vecteur nommé masque → libellé (« nationale », « strate »)
#' @keywords internal
menu_comparer <- function(options) {
  options <- options[!is.na(options)]
  if (length(options) == 0) return(NULL)
  shiny::tags$details(
    class = "sf-comparer",
    shiny::tags$summary(class = "sf-comparer-bouton", title = "Ajouter des moyennes de comparaison", "+ comparer aux moyennes"),
    shiny::div(
      class = "sf-comparer-menu",
      lapply(names(options), function(m) {
        shiny::tags$label(class = "sf-comparer-choix",
                          shiny::tags$input(type = "checkbox", class = "mbl-case", `data-masque` = m),
                          shiny::span(options[[m]]))
      })
    )
  )
}

#' Couleur lisible pour un texte : les teintes claires des barres prennent
#' leur version foncée
#' @keywords internal
couleur_texte <- function(couleur) {
  fortes <- c(COULEURS_DETTE[["barre_collectivite"]], COULEURS_DETTE[["barre_strate"]])
  remplacement <- c(COULEURS_DETTE[["collectivite"]], COULEURS_DETTE[["strate"]])
  if (couleur %in% fortes) remplacement[match(couleur, fortes)] else couleur
}

#' Tuile à graphique (titre, explication, légende, graphique, note)
#'
#' @param lecture phrase de lecture en langage courant, sous le graphique ;
#'   quand elle est donnée, la note technique (explication) passe dans la
#'   bulle « ? »
#' @keywords internal
dt_carte <- function(titre, question, aide, legende, graphique, explication, bascules = NULL,
                     classe = NULL, actions = NULL, lecture = NULL, dirfi = NULL, image = TRUE,
                     valeurs = list()) {
  if (!is.null(lecture) && !is.null(explication)) {
    aide <- shiny::tagList(aide, shiny::tags$br(), shiny::tags$br(), explication)
    explication <- NULL
  }
  # Définition, aide « ? » et avis de la Dirfi réunis dans le panneau
  # « Comprendre » (R/dirfi.R, R/definitions_tuiles.R) ; la phrase grise n'y
  # reste visible que si le tableau le demande
  entree <- definition_tuile(titre, valeurs)
  sans_bouton <- isTRUE(entree$sans_bouton)
  bouton <- if (!sans_bouton) bouton_comprendre(titre, question, dirfi, calcul = aide, valeurs = valeurs)
  shiny::div(
    class = paste("ve-carte sf-carte", classe),
    shiny::div(class = "ve-carte-actions", actions, bouton, if (image) bouton_image()),
    shiny::tags$h3(class = "ve-titre", espaces_insecables(titre)),
    if (isTRUE(entree$garder_question) || length(entree) == 0) shiny::tags$p(class = "ve-question", question),
    if (sans_bouton) shiny::tags$p(class = "sf-lecture", aide),
    bascules, legende, graphique,
    if (!is.null(lecture)) shiny::tags$p(class = "sf-lecture", lecture),
    if (!is.null(explication)) shiny::tags$p(class = "sf-explication", explication)
  )
}

#' Interrupteur entre deux vues déjà calculées d'une tuile (« Total » /
#' « Par habitant »…) : www/recettes_depenses.js pose la classe
#' sf-vue-<vue> sur la tuile ; les blocs vue_bloc() des autres vues sont masqués
#' @keywords internal
bascule_vues <- function(options = c(total = "Total", habitant = "Par habitant"), defaut = names(options)[1]) {
  shiny::div(
    class = "rd-interrupteur sf-vue", role = "group", `aria-label` = "Affichage",
    lapply(names(options), function(v) {
      shiny::tags$button(type = "button", class = if (v == defaut) "actif", `data-vue` = v,
                         `aria-pressed` = if (v == defaut) "true" else "false", options[[v]])
    })
  )
}

#' Case « Valeurs » d'une tuile : affiche ou masque les valeurs écrites
#' sur ses graphiques (g.gt-valeurs ; www/recettes_depenses.js pose la
#' classe sf-sans-valeurs sur la tuile), décochée au départ
#' @keywords internal
case_valeurs <- function() {
  shiny::tags$label(
    class = "sf-bascule sf-bascule-valeurs", title = "Écrire la valeur de chaque année sur le graphique",
    shiny::tags$input(type = "checkbox"), shiny::span("Valeurs"))
}

#' Bascules d'une tuile (vues, case « Valeurs »…) sur une même ligne
#' @keywords internal
bascules_tuile <- function(...) shiny::div(class = "sf-commandes-tuile", ...)

#' Bloc d'une vue de tuile (voir bascule_vues())
#' @keywords internal
vue_bloc <- function(vue, ...) shiny::div(class = paste0("sf-vue-bloc sf-vue-bloc--", vue), ...)

#' Phrase d'évolution : « en hausse de 12 % depuis 2015 »
#' @keywords internal
phrase_evolution <- function(valeurs, exercices) {
  garde <- !is.na(valeurs)
  v <- valeurs[garde]; e <- exercices[garde]
  if (length(v) < 2 || v[1] == 0) return("")
  ev <- 100 * (v[length(v)] / v[1] - 1)
  if (abs(ev) < 2) return(sprintf(", stable depuis %s", e[1]))
  sprintf(", en %s de %s depuis %s", if (ev > 0) "hausse" else "baisse", format_pct(abs(ev)), e[1])
}

dt_page <- function(ind, strates, col, periode = range(ind$exercice), ns = shiny::NS(NULL),
                    afficher_elections = FALSE, unite = "M€") {
  ind <- ind[order(ind$exercice), ]
  exercices_disponibles <- ind$exercice
  # Taux apparent calculé sur tout l'historique (il utilise l'encours de
  # l'année précédente), puis restriction à la période choisie
  ind$taux_apparent <- taux_apparent(ind$interets, ind$encours_dette, ind$exercice)
  if (!is.null(strates) && nrow(strates) > 0) {
    strates <- strates[order(strates$exercice), ]
    strates$taux_apparent <- taux_apparent(strates$interets, strates$encours_dette, strates$exercice)
    strates <- strates[strates$exercice >= periode[1] & strates$exercice <= periode[2], ]
  }
  ind <- ind[ind$exercice >= periode[1] & ind$exercice <= periode[2], ]
  elections <- annees_electorales(col$strate)
  g_mixte <- function(...) graphique_mixte(..., reperes = elections)
  ex <- ind$exercice
  dernier <- utils::tail(ind, 1)
  an <- dernier$exercice
  # Population de chaque exercice
  pop <- population_de(ind, col)
  a_pop <- any(!is.na(pop) & pop > 0)
  st <- if (!is.null(strates) && nrow(strates) > 0) strates[match(ex, strates$exercice), ] else NULL
  st_dernier <- if (!is.null(st)) utils::tail(st[!is.na(st$exercice), ], 1)
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")

  # 1. Encours : stock (barres, à gauche) et par habitant (courbes, à droite)
  encours_hab <- par_habitant(ind$encours_dette, pop)
  unite1 <- unite
  barres1 <- list(list(
    nom = col$nom, valeurs = ind$encours_dette, couleur = COULEURS_DETTE[["barre_collectivite"]],
    detail = sprintf("Dette fin %s : %s\n%s par habitant · %s", ex, format_montant(ind$encours_dette, unite1),
                     format_euros(encours_hab), source_annee)
  ))
  courbes1 <- list(list(
    nom = col$nom, valeurs = round(encours_hab), couleur = COULEURS_DETTE[["collectivite"]],
    detail = sprintf("Dette par habitant fin %s : %s\nTotal %s · %s", ex, format_euros(encours_hab),
                     format_montant(ind$encours_dette, unite1), source_annee)
  ))
  if (!is.null(st) && a_pop) {
    barres1[[2]] <- list(
      nom = nom_groupe(st), valeurs = st$encours_dette * pop, couleur = COULEURS_DETTE[["barre_strate"]], classe = CLASSE_STRATE,
      detail = sprintf("%s fin %s, ramenée à %s habitants : %s\n(%s par habitant)", moyenne_groupe(st), ex,
                       format_nombre(pop), format_montant(st$encours_dette * pop, unite1), format_euros(st$encours_dette))
    )
    courbes1[[2]] <- list(
      nom = nom_groupe(st), valeurs = round(st$encours_dette), couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
      classe = CLASSE_STRATE,
      detail = sprintf("%s fin %s\n%s par habitant", moyenne_groupe(st), ex, format_euros(st$encours_dette))
    )
  }
  a_st_hab <- !is.null(st_dernier) && nrow(st_dernier) > 0 && a_pop
  vue_total <- vue_bloc(
    "total",
    dt_legende(list(list(nom = sprintf("Encours %s", col$nom), couleur = COULEURS_DETTE[["barre_collectivite"]], barre = TRUE,
                         valeur = sprintf("%s fin %s", format_montant(dernier$encours_dette, unite1), an)))),
    graphique_barres(ex, barres1[1], titre = "Encours de la dette", unite = unite1, reperes = elections, afficher_valeurs = TRUE)
  )
  vue_habitant <- if (a_pop) vue_bloc(
    "habitant",
    dt_legende(c(
      list(list(nom = col$nom, couleur = COULEURS_DETTE[["collectivite"]],
                valeur = sprintf("%s/hab fin %s", format_euros(utils::tail(encours_hab, 1)), an))),
      if (a_st_hab) list(list(nom = moyenne_groupe(st), couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
                              famille = "strate", valeur = sprintf("%s/hab", format_euros(st_dernier$encours_dette))))
    ), strate = a_st_hab),
    graphique_taux(ex, courbes1, titre = "Encours de la dette par habitant", suffixe = " €", haut_min = 0,
                   reperes = elections, afficher_valeurs = TRUE)
  )
  lecture1 <- sprintf("Fin %s, la dette s'élève à %s%s.%s", an, format_montant(dernier$encours_dette, unite1),
                      if (a_pop) sprintf(", soit %s par habitant", format_euros(utils::tail(encours_hab, 1))) else "",
                      sf_phrase_evolution(ind$encours_dette, ex, "Elle"))
  carte1 <- dt_carte(
    "Encours de la dette",
    "Ce que la collectivité devait encore rembourser au 31 décembre de chaque année.",
    paste("Capital restant dû au 31 décembre sur les emprunts (comptes 16, hors intérêts courus non échus).",
          "Le montant par habitant s'appuie sur la population de chaque année (OFGL, ou comptes individuels DGFiP avant 2018). L'état de la dette annexé au compte",
          "administratif peut s'en écarter légèrement (dépôts et cautionnements, autres dettes)."),
    NULL,
    shiny::tagList(vue_total, vue_habitant),
    NULL,
    bascules = bascules_tuile(if (a_pop) bascule_vues(), case_valeurs()),
    classe = paste("sf-vue-total", if (a_st_hab) "sf-masque-strate"),
    dirfi = dirfi(
      analyse = lecture1,
      precautions = c(
        "La dette finance des équipements durables. Sa soutenabilité se juge surtout à la capacité de la collectivité à la rembourser.",
        if (a_pop) PRECAUTION_PAR_HABITANT),
      a_voir = "La tuile « Capacité de désendettement », à côté."
    )
  )

  # 2. Capacité de désendettement (tuile partagée avec Santé financière)
  carte2 <- dt_carte_capacite(ind, st, col, elections, unite)

  # 3. Emprunts et remboursements --------------------------------------------
  carte3 <- dt_carte(
    "Emprunts et remboursements",
    "Ce que la collectivité emprunte et rembourse chaque année, donc si sa dette augmente ou diminue.",
    paste("Les emprunts sont les nouveaux emprunts encaissés dans l'année, les remboursements le capital remboursé.",
          "Les opérations de gestion active de la dette (refinancements, lignes de trésorerie, crédits",
          "renouvelables) sont exclues, comme dans les données de l'OFGL. L'endettement net est la différence entre les deux."),
    dt_legende(list(
      list(nom = "Nouveaux emprunts", couleur = COULEURS_DETTE[["emprunts"]],
           valeur = sprintf("%s en %s", format_montant(dernier$emprunts, unite), an)),
      list(nom = "Capital remboursé", couleur = COULEURS_DETTE[["remboursements"]],
           valeur = format_montant(dernier$capital_rembourse, unite)),
      list(nom = "Endettement net", couleur = COULEURS_DETTE[["net"]],
           valeur = paste0(if (dernier$flux_net_dette > 0) "+" else "", format_montant(dernier$flux_net_dette, unite)))
    )),
    graphique_barres(
      ex,
      list(list(nom = "Nouveaux emprunts", valeurs = ind$emprunts, couleur = COULEURS_DETTE[["emprunts"]],
                detail = sprintf("Nouveaux emprunts %s\n%s · %s", ex, format_montant(ind$emprunts, unite), source_annee)),
           list(nom = "Capital remboursé", valeurs = -ind$capital_rembourse, couleur = COULEURS_DETTE[["remboursements"]],
                detail = sprintf("Capital remboursé %s\n%s · %s", ex, format_montant(ind$capital_rembourse, unite), source_annee))),
      points = list(nom = "Endettement net", valeurs = ind$flux_net_dette, couleur = COULEURS_DETTE[["net"]],
                    detail = sprintf("Endettement net %s : %s%s\n%s", ex, ifelse(ind$flux_net_dette > 0, "+", ""),
                                     format_montant(ind$flux_net_dette, unite),
                                     ifelse(ind$flux_net_dette > 0, "la dette augmente", "la dette diminue"))),
      titre = "Nouveaux emprunts et capital remboursé", unite = unite, superposees = TRUE, reperes = elections
    ),
    NULL,
    dirfi = dirfi(
      analyse = sprintf("En %s, elle a emprunté %s et remboursé %s de capital. %s.",
                        an, format_montant(dernier$emprunts, unite), format_montant(dernier$capital_rembourse, unite),
                        if (identical(format_montant(abs(dernier$flux_net_dette), unite), format_montant(0, unite))) "Sa dette est ainsi restée stable"
                        else if (isTRUE(dernier$flux_net_dette > 0)) sprintf("Sa dette a ainsi augmenté de %s", format_montant(dernier$flux_net_dette, unite))
                        else sprintf("Sa dette a ainsi diminué de %s", format_montant(abs(dernier$flux_net_dette), unite))),
      precautions = paste("Les emprunts figurent au-dessus de zéro, les remboursements en dessous. Le losange, l'endettement net,",
                          "signale une hausse de la dette lorsqu'il est positif et une baisse lorsqu'il est négatif."),
      a_voir = voir("Comment l'investissement est financé", "investissement")
    )
  )

  # 4. Coût et poids de la dette : capital et intérêts (barres empilées),
  #    part des intérêts dans les dépenses, poids de l'annuité dans les
  #    recettes et taux d'intérêt apparent (courbes, en %)
  carte4 <- dt_carte_cout_poids(ind, st, col, elections, unite)

  annees_ofgl <- ind$exercice[ind$source == "OFGL"]
  shiny::tagList(
    entete_pluriannuel(ns, col, "Dette", mention_strate(st_dernier), exercices_disponibles,
                       periode, elections, afficher_elections, unite),
    shiny::div(class = paste("sf-grille", if (afficher_elections) "dt-elections"),
               carte1, carte2, carte3, carte4),
    ic_note_contexte(col, "dette", an),
    pied_sources(sprintf(paste(
      "Balance comptable DGFiP (budget principal, réalisé, définitions OFGL)%s ;",
      "moyennes des collectivités comparables : bases consolidées OFGL ; population de chaque année : OFGL (comptes individuels DGFiP avant 2018). Survolez un point ou une barre pour le détail."),
      if (length(annees_ofgl) > 0) sprintf(", agrégats OFGL pour %s", paste(unique(range(annees_ofgl)), collapse = "-")) else ""))
  )
}

#' Tuile : capacité de désendettement, avec les seuils de la strate (ANAFI)
#' et la moyenne de strate activable ; utilisée par les rubriques Dette et
#' Santé financière
#' @param st strates alignées sur ind (ou NULL)
#' @keywords internal
dt_carte_capacite <- function(ind, st, col, reperes = NULL, unite = "M€", classe = NULL, large = FALSE) {
  ex <- ind$exercice
  dernier <- utils::tail(ind, 1)
  an <- dernier$exercice
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")
  seuils <- SEUILS_DESENDETTEMENT[[col$strate]] %||% SEUILS_DESENDETTEMENT$Commune
  cdd_strate <- if (!is.null(st)) colonne(st, "capacite_desendettement")
  a_strate <- !is.null(cdd_strate) && any(!is.na(cdd_strate))
  series2 <- list(list(
    nom = col$nom, valeurs = ind$capacite_desendettement, couleur = COULEURS_DETTE[["collectivite"]],
    detail = sprintf("Capacité de désendettement %s : %s ans\nDette %s ÷ épargne brute %s · %s", ex,
                     format_nombre(ind$capacite_desendettement, 1), format_montant(ind$encours_dette, unite),
                     format_montant(ind$epargne_brute, unite), source_annee)
  ))
  if (a_strate) series2[[2]] <- list(
    nom = moyenne_groupe(st), valeurs = round(cdd_strate, 1),
    couleur = COULEURS_DETTE[["strate"]], tirets = TRUE, classe = CLASSE_STRATE,
    detail = sprintf("%s %s : %s ans", moyenne_groupe(st), ex, format_nombre(cdd_strate, 1))
  )
  dt_carte(
    "Capacité de désendettement",
    "Le nombre d'années qu'il faudrait pour rembourser toute la dette si la collectivité y consacrait toute son épargne brute.",
    sprintf(paste("Encours de la dette au 31 décembre divisé par l'épargne brute de l'année (définitions OFGL).",
                  "Pour les %s, la vigilance commence au-delà de %s ans et l'alerte au-delà de %s ans.",
                  "Sans épargne brute positive, le ratio n'est pas calculé."),
            strate_pluriel(col$strate), seuils[1], seuils[2]),
    dt_legende(c(
      list(list(nom = col$nom, couleur = COULEURS_DETTE[["collectivite"]],
                valeur = sprintf("%s en %s", format_annees(dernier$capacite_desendettement), an))),
      if (a_strate) list(list(
        nom = moyenne_groupe(st), couleur = COULEURS_DETTE[["strate"]], tirets = TRUE, famille = "strate",
        valeur = format_annees(utils::tail(cdd_strate[!is.na(cdd_strate)], 1))))
    ), strate = a_strate),
    graphique_deux_formats(function(largeur, hauteur) graphique_taux(
      ex, series2, reperes = reperes, titre = "Capacité de désendettement", suffixe = " ans", haut_min = seuils[2] + 3,
      largeur = largeur, hauteur = hauteur, afficher_valeurs = TRUE,
      zones = list(
        list(de = seuils[1], a = seuils[2], couleur = "rgba(217, 164, 65, 0.14)",
             libelle = sprintf("Zone de vigilance, entre %s et %s ans", seuils[1], seuils[2])),
        list(de = seuils[2], a = 1000, couleur = "rgba(201, 73, 59, 0.09)",
             libelle = sprintf("Zone d'alerte, au-delà de %s ans", seuils[2]))
      )), large),
    NULL,
    bascules = bascules_tuile(case_valeurs()),
    classe = paste(classe, if (a_strate) "sf-masque-strate"),
    dirfi = dirfi(
      analyse = if (!is.na(dernier$capacite_desendettement)) sprintf(
        "En %s, sa capacité de désendettement s'établit à %s%s.",
        an, format_annees(dernier$capacite_desendettement),
        switch(niveau_alerte(dernier$capacite_desendettement, "desendettement", col$strate),
               bon = sprintf(", sous le repère de vigilance de %s ans", seuils[1]),
               vigilance = sprintf(", dans la zone de vigilance, entre %s et %s ans", seuils[1], seuils[2]),
               alerte = sprintf(", au-delà du seuil d'alerte de %s ans", seuils[2]), ""))
      else "Son épargne brute est négative, le ratio ne peut donc pas être calculé. Cette situation constitue un signal d'alerte.",
      precautions = c(
        sprintf("Les repères d'usage fixent la vigilance au-delà de %s ans et l'alerte au-delà de %s ans pour les %s.",
                seuils[1], seuils[2], strate_pluriel(col$strate)),
        "Le ratio augmente avec la dette et diminue avec l'épargne. Une baisse ponctuelle de l'épargne peut l'accroître fortement une année donnée."),
      a_voir = list(voir("L'encours et les emprunts", "dette"), voir("L'épargne brute", "sante_financiere"))
    )
  )
}


#' Tuile : coût et poids de la dette
#'
#' Barres empilées (échelle de gauche, en montant) : capital remboursé, puis
#' intérêts, chacun masquable depuis la légende. Courbes (échelle de droite,
#' en %) : part des intérêts dans les dépenses réelles de fonctionnement,
#' poids de l'annuité dans les recettes réelles de fonctionnement, taux
#' d'intérêt apparent ; moyennes de strate à la demande.
#' @param ind indicateurs, avec taux_apparent (taux_apparent())
#' @param st strates alignées sur ind (ou NULL), avec taux_apparent
#' @keywords internal
dt_carte_cout_poids <- function(ind, st, col, reperes = NULL, unite = "M€") {
  ex <- ind$exercice
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")
  montant <- function(x) format_montant(x, unite)
  pop <- population_de(ind, col)
  par_hab <- function(x) ifelse(!is.na(pop) & pop > 0, sprintf(" (%s/hab)", format_euros(x / pop)), "")
  capital <- ind$capital_rembourse
  interets <- ind$interets
  annuite <- capital + interets
  part <- part_interets(interets, ind$drf)
  poids <- ifelse(!is.na(ind$rrf) & ind$rrf > 0, round(100 * annuite / ind$rrf, 2), NA_real_)
  taux <- ind$taux_apparent
  c_capital <- "#d6cdc2"
  c_interets <- COULEURS_DETTE[["barre_collectivite"]]
  c_part <- COULEURS_DETTE[["collectivite"]]
  c_poids <- "#7a4f8a"
  c_taux <- COULEURS_DETTE[["taux"]]
  series <- list(
    list(nom = "Capital remboursé", valeurs = capital, forme = "barres", echelle = 1, couleur = c_capital,
         classe = "gt-serie--capital",
         detail = sprintf("Capital remboursé %s : %s%s\nAnnuité %s (capital + intérêts) · %s", ex, montant(capital),
                          par_hab(capital), montant(annuite), source_annee)),
    list(nom = "Intérêts", valeurs = interets, forme = "barres", echelle = 1, couleur = c_interets,
         classe = "gt-serie--interets",
         detail = sprintf("Intérêts payés %s : %s%s\nAnnuité %s (capital + intérêts) · %s", ex, montant(interets),
                          par_hab(interets), montant(annuite), source_annee)),
    list(nom = "Part des intérêts", valeurs = part, forme = "courbe", echelle = 2, couleur = c_part, figure = "rond",
         classe = "gt-serie--part",
         detail = sprintf("Part des intérêts %s : %s des dépenses de fonctionnement\nIntérêts %s sur %s · %s", ex,
                          format_pct(part), montant(interets), montant(ind$drf), source_annee)),
    list(nom = "Poids de l'annuité", valeurs = poids, forme = "courbe", echelle = 2, couleur = c_poids, figure = "rond",
         classe = "gt-serie--annuite",
         detail = sprintf("Poids de l'annuité %s : %s des recettes de fonctionnement\nAnnuité %s sur %s · %s", ex,
                          format_pct(poids), montant(annuite), montant(ind$rrf), source_annee)),
    list(nom = "Taux d'intérêt apparent", valeurs = taux, forme = "courbe", echelle = 2, couleur = c_taux, figure = "carre",
         classe = "gt-serie--taux",
         detail = sprintf("Taux d'intérêt apparent %s : %s\nIntérêts %s · encours moyen %s · %s", ex, format_pct(taux),
                          montant(interets), montant(interets / taux * 100), source_annee))
  )
  a_strate <- !is.null(st)
  part_strate <- poids_strate <- taux_strate <- NULL
  if (a_strate) {
    part_strate <- part_interets(st$interets, st$drf)
    poids_strate <- ifelse(!is.na(st$rrf) & st$rrf > 0,
                           round(100 * (st$capital_rembourse + st$interets) / st$rrf, 2), NA_real_)
    taux_strate <- st$taux_apparent
    strate <- function(nom, valeurs, couleur, figure, famille, texte) {
      list(nom = nom, valeurs = valeurs, forme = "courbe", echelle = 2, couleur = couleur, tirets = TRUE, figure = figure,
           classe = paste0("gt-serie--", famille, " ", CLASSE_STRATE),
           detail = sprintf("%s %s : %s", moyenne_groupe(st), ex, sprintf(texte, format_pct(valeurs))))
    }
    series <- c(series, list(
      strate("Part des intérêts, même taille", part_strate, c_part, "rond", "part", "intérêts = %s des dépenses de fonctionnement"),
      strate("Poids de l'annuité, même taille", poids_strate, c_poids, "rond", "annuite", "annuité = %s des recettes de fonctionnement"),
      strate("Taux apparent, même taille", taux_strate, c_taux, "carre", "taux", "taux d'intérêt apparent %s")
    ))
  }
  d <- utils::tail(which(!is.na(annuite)), 1)
  valeur <- function(x, f = montant) if (length(d) == 1 && !is.na(x[d])) f(x[d]) else "–"
  dernier_strate <- function(x) format_pct(utils::tail(x[!is.na(x)], 1))
  a_st <- a_strate && any(!is.na(c(part_strate, poids_strate, taux_strate)))
  dt_carte(
    "Coût et poids de la dette",
    paste("Ce que la dette coûte chaque année (intérêts et capital remboursé), ce qu'elle pèse dans le budget",
          "et le taux moyen auquel la collectivité paie ses emprunts."),
    paste("L'annuité additionne le capital remboursé et les intérêts de l'année (hors gestion active de la dette).",
          "Les intérêts (comptes 66) sont une dépense de fonctionnement, le capital une dépense d'investissement.",
          "La part des intérêts les rapporte aux dépenses réelles de fonctionnement. Le poids de l'annuité la",
          "rapporte aux recettes réelles de fonctionnement. Il baisse si la collectivité allonge la durée de ses",
          "emprunts, sans que sa dette diminue. Le taux d'intérêt apparent divise les intérêts par la moyenne des",
          "encours au 31 décembre de l'année et de l'année précédente. C'est une approximation, le détail des",
          "taux (fixe, variable) figurant dans l'état de la dette du compte administratif. Définitions OFGL.",
          "L'échelle de gauche empile capital et intérêts, celle de droite porte les trois taux. Un clic sur",
          "une entrée de la légende la masque ou l'affiche."),
    dt_legende(c(
      list(
        list(nom = "Capital remboursé", couleur = c_capital, barre = TRUE, famille = "capital",
             couleur_valeur = COULEURS_DETTE[["strate"]],
             valeur = sprintf("%s en %s", valeur(capital), if (length(d) == 1) ex[d] else "")),
        list(nom = "Intérêts", couleur = c_interets, barre = TRUE, famille = "interets", valeur = valeur(interets)),
        list(nom = "Part des intérêts dans les dépenses", couleur = c_part, figure = "rond", famille = "part",
             masque = TRUE, valeur = valeur(part, format_pct)),
        list(nom = "Poids de l'annuité dans les recettes", couleur = c_poids, figure = "rond", famille = "annuite",
             valeur = valeur(poids, format_pct)),
        list(nom = "Taux d'intérêt apparent", couleur = c_taux, figure = "carre", famille = "taux",
             masque = TRUE, valeur = valeur(taux, format_pct))),
      if (a_st) list(
        list(nom = "Part, même taille", couleur = c_part, tirets = TRUE, figure = "rond", famille = c("part", "strate"),
             valeur = dernier_strate(part_strate)),
        list(nom = "Poids, même taille", couleur = c_poids, tirets = TRUE, figure = "rond", famille = c("annuite", "strate"),
             valeur = dernier_strate(poids_strate)),
        list(nom = "Taux, même taille", couleur = c_taux, tirets = TRUE, figure = "carre", famille = c("taux", "strate"),
             valeur = dernier_strate(taux_strate)))
    ), strate = a_st),
    graphique_explorer(
      ex, series,
      list(list(unite = "€", unite_montant = unite, couleur = "#8c7d6e"), list(unite = "%", couleur = "#6b6058")),
      titre = "Annuité de la dette (capital et intérêts), part des intérêts, poids de l'annuité et taux d'intérêt apparent",
      reperes = reperes, largeur = 760, hauteur = 300, empilees = TRUE
    ),
    NULL,
    # Au départ : capital, intérêts et poids de l'annuité ; la part des
    # intérêts et le taux apparent se cochent dans la légende
    classe = paste("sf-masque-part sf-masque-taux", if (a_st) "sf-masque-strate"),
    lecture = NULL,
    dirfi = dirfi(
      analyse = if (length(d) == 1) sprintf(
        "En %s, elle a remboursé %s de capital et payé %s d'intérêts.%s", ex[d], montant(capital[d]), montant(interets[d]),
        if (!is.na(poids[d])) sprintf(" Cette annuité représente %s de ses recettes de fonctionnement.", format_pct(poids[d])) else ""),
      precautions = paste("Le taux apparent (intérêts divisés par la dette) agrège des emprunts anciens et récents, à taux fixe",
                          "ou variable. Il diffère donc des taux de marché de l'année."),
      a_voir = voir("Les dépenses obligatoires rapportées aux recettes", "sante_financiere")
    )
  )
}

#' Tuile « Poids de la dette dans les dépenses » : écart entre épargne de
#' gestion et épargne brute, en taux (points de recettes) ou en montant.
#' Retirée du mode citoyen, réservée au mode pro (rubrique Dette à venir).
#' @param ind indicateurs de la période, triés par exercice
#' @param g_taux fonction de tracé (graphique_taux, avec ou sans repères)
#' @keywords internal
dt_carte_poids_dette <- function(ind, g_taux = graphique_taux) {
  ex <- ind$exercice
  dernier <- utils::tail(ind, 1)
  an <- dernier$exercice
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")
  ecart <- round(ind$taux_epargne_gestion - ind$taux_epargne, 1)
  ecart_dernier <- utils::tail(ecart, 1)
  lourd <- !is.na(ecart_dernier) && ecart_dernier > SEUIL_POIDS_DETTE
  negatif <- !is.na(ecart_dernier) && ecart_dernier < 0
  pese <- ifelse(!is.na(ecart) & ecart > SEUIL_POIDS_DETTE, " · pèse lourd", "")
  # Écart négatif : l'épargne brute dépasse l'épargne de gestion, gonflée par
  # un résultat exceptionnel ou financier positif (et non alourdie par la dette)
  origine <- vapply(seq_len(nrow(ind)), function(i) {
    morceaux <- c(
      if (isTRUE(ind$resultat_exceptionnel[i] > 0))
        sprintf("résultat exceptionnel +%s", format_meuros(ind$resultat_exceptionnel[i])),
      if (isTRUE(ind$resultat_financier[i] > 0))
        sprintf("résultat financier +%s", format_meuros(ind$resultat_financier[i]))
    )
    if (length(morceaux) == 0) "résultat exceptionnel ou financier positif" else paste(morceaux, collapse = ", ")
  }, "")
  commentaire <- ifelse(!is.na(ecart) & ecart < 0,
                        sprintf("Épargne brute au-dessus de l'épargne de gestion : %s", origine),
                        sprintf("Intérêts payés %s", format_meuros(ind$interets)))
  zone <- list(series = c(1, 2), seuil = SEUIL_POIDS_DETTE, reference = ecart,
               couleur = "rgba(181, 84, 45, 0.16)", couleur_forte = "rgba(201, 73, 59, 0.42)",
               couleur_negative = "rgba(90, 110, 58, 0.3)")
  couleur_zone <- if (negatif) "rgba(90, 110, 58, 0.35)" else if (lourd) "rgba(201, 73, 59, 0.45)" else "rgba(181, 84, 45, 0.18)"
  nom_ecart <- if (negatif) "Écart dû à un résultat exceptionnel ou financier positif" else "Écart dû aux intérêts"
  couleur_valeur_ecart <- if (negatif) "#5a6e3a" else if (lourd) "#c9493b" else COULEURS_DETTE[["collectivite"]]
  suffixe_point <- function(x) if (!is.na(x) && abs(x) >= 2) "s" else ""

  vue_taux <- shiny::div(
    class = "sf-vue-bloc sf-vue-bloc--taux",
    dt_legende(list(
      list(nom = "Taux d'épargne de gestion", couleur = COULEURS_EPARGNE[["gestion"]],
           valeur = sprintf("%s en %s", format_pct(dernier$taux_epargne_gestion), an)),
      list(nom = "Taux d'épargne brute", couleur = COULEURS_EPARGNE[["brute"]], valeur = format_pct(dernier$taux_epargne)),
      list(nom = nom_ecart, couleur = couleur_zone, barre = TRUE, couleur_valeur = couleur_valeur_ecart,
           valeur = sprintf("%s point%s%s", format_nombre(ecart_dernier, 1), suffixe_point(ecart_dernier),
                            if (lourd) " · pèse lourd" else if (negatif) " · recettes ponctuelles" else ""))
    )),
    g_taux(
      ex,
      list(list(nom = "Taux d'épargne de gestion", valeurs = ind$taux_epargne_gestion,
                couleur = COULEURS_EPARGNE[["gestion"]],
                detail = sprintf("Taux d'épargne de gestion %s : %s\nÉpargne de gestion %s · %s", ex,
                                 format_pct(ind$taux_epargne_gestion), format_meuros(ind$epargne_gestion), source_annee)),
           list(nom = "Taux d'épargne brute", valeurs = ind$taux_epargne, couleur = COULEURS_EPARGNE[["brute"]],
                detail = sprintf("Taux d'épargne brute %s : %s\nÉpargne brute %s · %s", ex,
                                 format_pct(ind$taux_epargne), format_meuros(ind$epargne_brute), source_annee))),
      titre = "Écart entre taux d'épargne de gestion et d'épargne brute",
      ecart = c(zone, list(detail = sprintf("Écart %s : %s points de recettes%s\n%s", ex,
                                             format_nombre(ecart, 1), pese, commentaire)))
    )
  )

  unite5 <- unite_adaptee(c(ind$epargne_gestion, ind$epargne_brute))
  diviseur <- UNITES_MONTANT[[unite5]][1]
  ecart_montant <- ind$epargne_gestion - ind$epargne_brute
  vue_montant <- shiny::div(
    class = "sf-vue-bloc sf-vue-bloc--montant",
    dt_legende(list(
      list(nom = "Épargne de gestion", couleur = COULEURS_EPARGNE[["gestion"]],
           valeur = sprintf("%s en %s", format_montant(dernier$epargne_gestion, unite5), an)),
      list(nom = "Épargne brute", couleur = COULEURS_EPARGNE[["brute"]],
           valeur = format_montant(dernier$epargne_brute, unite5)),
      list(nom = nom_ecart, couleur = couleur_zone, barre = TRUE, couleur_valeur = couleur_valeur_ecart,
           valeur = sprintf("%s%s", format_montant(utils::tail(ecart_montant, 1), unite5),
                            if (lourd) " · pèse lourd" else if (negatif) " · recettes ponctuelles" else ""))
    )),
    g_taux(
      ex,
      list(list(nom = "Épargne de gestion", valeurs = round(ind$epargne_gestion / diviseur, 2),
                couleur = COULEURS_EPARGNE[["gestion"]],
                detail = sprintf("Épargne de gestion %s : %s\n%s des recettes · %s", ex,
                                 format_montant(ind$epargne_gestion, unite5), format_pct(ind$taux_epargne_gestion), source_annee)),
           list(nom = "Épargne brute", valeurs = round(ind$epargne_brute / diviseur, 2), couleur = COULEURS_EPARGNE[["brute"]],
                detail = sprintf("Épargne brute %s : %s\n%s des recettes · %s", ex,
                                 format_montant(ind$epargne_brute, unite5), format_pct(ind$taux_epargne), source_annee))),
      titre = "Écart entre épargne de gestion et épargne brute, en montant",
      suffixe = paste0("\u00a0", unite5), haut_min = 0,
      ecart = c(zone, list(detail = sprintf("Écart %s : %s (%s points de recettes)%s\n%s", ex,
                                             format_montant(ecart_montant, unite5), format_nombre(ecart, 1), pese,
                                             commentaire)))
    )
  )

  dt_carte(
    "Poids de la dette dans les dépenses",
    paste("L'épargne de gestion et l'épargne brute, en part des recettes de fonctionnement ou en montant.",
          "La zone entre les deux courbes est ce que coûtent les intérêts de la dette."),
    paste("L'épargne de gestion est l'écart entre recettes et dépenses de fonctionnement, hors intérêts de la dette et",
          "opérations exceptionnelles. L'épargne brute se calcule de la même façon, intérêts et exceptionnel compris.",
          "L'écart entre les deux mesure donc surtout le poids des intérêts (et, plus rarement, de",
          sprintf("l'exceptionnel). Au-delà de %s points de recettes, le service de la dette pèse lourd.", SEUIL_POIDS_DETTE),
          "Si l'écart est négatif (épargne brute au-dessus), les recettes exceptionnelles ou financières",
          "dépassent les charges correspondantes cette année-là (indemnité, pénalité encaissée, régularisation…)."),
    shiny::tagList(vue_taux, vue_montant),
    NULL,
    sprintf(paste("La zone claire signale un écart inférieur à %s points de recettes. En zone rouge, au-delà, le service de la",
                  "dette pèse lourd. En zone verte, l'épargne brute passe au-dessus de l'épargne de gestion, gonflée",
                  "par des recettes exceptionnelles ou financières ponctuelles."), SEUIL_POIDS_DETTE),
    bascules = shiny::div(
      class = "rd-interrupteur sf-vue", role = "group", `aria-label` = "Affichage",
      shiny::tags$button(type = "button", class = "actif", `data-vue` = "taux", `aria-pressed` = "true", "En taux"),
      shiny::tags$button(type = "button", `data-vue` = "montant", `aria-pressed` = "false", "En montant")
    ),
    classe = "sf-carte--large sf-vue-taux"
  )
}

