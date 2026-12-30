# Rubrique « Impôts locaux » du mode citoyen, et « Fiscalité » du mode pro
# (même module, paramètre mode), deux tuiles par ligne (données :
# R/impots_locaux.R, R/fiscalite_blocs.R, R/palmares_impots.R) :
#   1. quels impôts lui rapportent le plus : classement d'une année, impôt par
#      impôt, total de l'année ; année et tri choisis dans la tuile (en tête
#      dans les deux modes)
#   2. comment se répartissent ses impôts : anneau des quatre catégories d'une
#      année ; un clic sur une catégorie affiche ses impôts. Bouton « Voir les
#      évolutions » : les mêmes catégories année après année (barres empilées,
#      balances DGFiP classées compte par compte) ; en mode pro, cette face
#      porte en plus la fenêtre « Nomenclature »
#   3. qui paie ses impôts : ménages, entreprises, les deux, visiteurs, autres
#      collectivités ; catégories d'impôts choisies dans la tuile
#   4. pourquoi le produit de son impôt principal évolue : effet des bases,
#      effet du taux (fichier REI, base fiscale simplifiée OFGL)
#   5. les taux votés, comparés à la strate (REI)
#   6. les impôts locaux par habitant, comparés à la strate (agrégats OFGL)
# Période, unités et années électorales comme les autres rubriques.

#' Interface de la rubrique Impôts locaux
#' @param id identifiant du module
mod_impots_locaux_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf dt il", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Impôts locaux
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_strates,reference,charger_fiscalite,charger_rei,charger_moyennes,charger_regime,charger_blocs
#'   chargeurs (remplaçables en test)
#' @param mode "citoyen" ou "pro" (le mode pro ajoute la tuile « D'où viennent ses impôts ? »)
mod_impots_locaux_server <- function(id, collectivite_rv, mode = "citoyen",
                                     charger_historique = historique_vue_ensemble,
                                     charger_strates = series_strate_ofgl,
                                     reference = collectivites_reference,
                                     charger_fiscalite = fiscalite_ofgl_collectivite,
                                     charger_rei = rei_collectivite,
                                     charger_moyennes = moyennes_taux_famille,
                                     charger_regime = regime_fiscal_gfp,
                                     charger_blocs = fiscalite_blocs_collectivite,
                                     charger_industrie = industrie_tf_collectivite,
                                     charger_taux = taux_complementaires_collectivite) {
  shiny::moduleServer(id, function(input, output, session) {
    socle <- rubrique_pluriannuelle(input, collectivite_rv, charger_historique, charger_strates, reference)
    # Code Insee (communes) ou numéro (départements) : lignes REI
    collectivite <- shiny::reactive({
      col <- socle$collectivite()
      shiny::req(col)
      ref <- reference()
      col$code_insee <- ref$code_insee[match(col$siren, ref$siren)]
      # Région (parts des locaux professionnels dans la taxe foncière)
      if ("siren_reg" %in% names(ref)) {
        col$region <- ref$nom[match(ref$siren_reg[match(col$siren, ref$siren)], ref$siren)]
      }
      col
    })
    fiscal <- shiny::reactive({
      col <- collectivite()
      dependre_reessai()
      shiny::withProgress(message = "Chargement des impôts locaux", detail = col$nom, value = 0.5, {
        fiscalite <- tryCatch(charger_fiscalite(col$siren, col$famille), error = function(e) NULL)
        rei <- tryCatch(charger_rei(col), error = function(e) NULL)
        # Strate des moyennes de taux : tranche de population (communes),
        # régime fiscal (intercommunalités)
        groupe <- if (identical(col$famille, "communes") && !is.null(rei)) {
          utils::tail(stats::na.omit(rei$tranche), 1)
        } else if (identical(col$famille, "gfp")) {
          tryCatch(charger_regime(col$siren), error = function(e) NULL)
        }
        moyennes <- tryCatch(charger_moyennes(col$famille), error = function(e) NULL)
        blocs <- tryCatch(charger_blocs(col$siren, col$famille), error = function(e) NULL)
        profil <- tryCatch(profil_ofgl(col$siren, col$famille, reference()), error = function(e) NULL)
        industrie <- tryCatch(charger_industrie(col), error = function(e) NULL)
        taux <- tryCatch(charger_taux(col), error = function(e) NULL)
        list(fiscalite = fiscalite, rei = rei, moyennes = moyennes, groupe = groupe, blocs = blocs, profil = profil,
             industrie = industrie, taux = taux)
      })
    })

    output$contenu <- shiny::renderUI({
      col <- socle$collectivite()
      titre <- titre_rubrique_impots(mode)
      if (is.null(col)) {
        return(sf_message_rubrique(titre,
                                   "Choisissez une collectivité dans la barre ci-dessus pour voir ses impôts locaux."))
      }
      d <- socle$donnees()
      f <- fiscal()
      if (is.null(d$ind) || nrow(d$ind) == 0 || is.null(f$fiscalite)) {
        return(sf_message_rubrique(titre,
                                   texte_indisponible(sprintf("Les impôts locaux de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      il_page(d$ind$exercice, d$strates, f, collectivite(), socle$periode(), session$ns, socle$elections(),
              socle$unite(), mode)
    })
  })
}

titre_rubrique_impots <- function(mode) if (identical(mode, "pro")) "Fiscalité" else "Impôts locaux"

COULEUR_TOTAL_IMPOTS <- "#2b2420"
# Libellés courts des quatre catégories (sélecteur de la tuile 3)
LIBELLES_COURTS_BLOCS <- c(leves = "Levés", reversee = "Reversés", nationaux = "Nationaux", indirectes = "Indirects")
# Moyenne nationale de la tuile « Quels taux vote-t-elle ? »
COULEUR_MOYENNE_TAUX <- "#2f6f8f"
COULEURS_IMPOTS <- c(directs = "#b5542d", reversee = "#c08a2e", autres = "#2f6f8f",
                     effet_base = "#c5d1a8", effet_taux = "#b5542d", variation = "#2b2420",
                     departement = "#c08a2e")

il_page <- function(exercices, strates, fiscal, col, periode = range(exercices), ns = shiny::NS(NULL),
                    afficher_elections = FALSE, unite = "M€", mode = "citoyen") {
  strates <- restreindre_periode(strates, periode)
  fisc <- restreindre_periode(fiscal$fiscalite[order(fiscal$fiscalite$exercice), ], periode)
  st <- if (!is.null(strates) && nrow(strates) > 0) strates[match(fisc$exercice, strates$exercice), ] else NULL
  elections <- annees_electorales(col$strate)
  # Classement de chaque exercice, commun aux tuiles 1 à 3
  palmares <- palmares_periode(fiscal$blocs, fiscal$rei, col, periode)
  pro <- identical(mode, "pro")
  shiny::tagList(
    entete_pluriannuel(ns, col, titre_rubrique_impots(mode), mention_strate(strates), exercices, periode, elections,
                       afficher_elections, unite),
    shiny::div(
      class = paste("sf-grille", if (afficher_elections) "dt-elections"),
      il_carte_palmares(palmares, unite),
      # Mode citoyen : quatre tuiles (classement, qui paie, taux, base ou
      # taux) ; les catégories et le montant par habitant restent en mode pro
      if (pro) il_carte_categories(palmares, unite, evolution = list(
        blocs = fiscal$blocs, f = fisc, col = col, periode = periode, reperes = elections,
        # Mode pro : bouton et fenêtre « Nomenclature » sur la face « évolutions »
        nomenclature = TRUE, profil = fiscal$profil, id_dialogue = ns("nomenclature")
      )),
      il_carte_contribuables(palmares, unite, col, fiscal$industrie),
      il_carte_taux(fiscal$rei, fiscal$moyennes, col, periode, elections, fiscal$taux,
                    ids_impots_percus(palmares), fiscal$groupe),
      if (pro) il_carte_par_habitant(fisc, st, col, elections),
      il_carte_base_taux(fiscal$rei, col, periode, elections, unite)
    ),
    if (!pro) ic_note_contexte(col, "impots_locaux"),
    pied_sources(paste(
      "Balances comptables DGFiP (budget principal, réalisé), compte par compte, pour l'origine des impôts ;",
      "agrégats financiers OFGL pour les montants par habitant et les moyennes des collectivités de même taille ;",
      "fichier de recensement des éléments d'imposition (REI, DGFiP), base fiscale simplifiée OFGL, pour les bases",
      "et les taux (impôts mis en recouvrement, qui peuvent différer légèrement des sommes encaissées).",
      "Survolez une barre ou un point pour le détail."))
  )
}

#' « la taxe foncière… », « les droits de mutation… » : libellé précédé de
#' son article, à partir du libellé du palmarès
#' @keywords internal
il_article <- function(libelle) {
  l <- tolower_premiere(libelle)
  mot <- sub("[ '].*$", "", l)
  feminins <- c("taxe", "cotisation", "contribution", "part", "attribution", "compensation", "dotation", "garantie",
                "péréquation", "solidarité", "imposition", "fiscalité", "fraction", "redevance", "surtaxe")
  if (grepl("[sx]$", mot)) paste("les", l)
  else if (grepl("^[aeiouéèêh]", mot)) paste0("l'", l)
  else if (mot %in% feminins) paste("la", l)
  else paste("le", l)
}

#' Montant signé (+ devant les hausses)
#' @keywords internal
montant_signe <- function(x, unite) paste0(ifelse(!is.na(x) & x > 0, "+", ""), format_montant(x, unite))

#' D'où viennent ses impôts (quatre blocs, balances DGFiP) : face
#' « évolutions » de la tuile 2 (il_carte_categories)
#'
#' @param blocs lignes de fiscalite_blocs_collectivite() (tous exercices)
#' @param f agrégats OFGL de la période (recettes de fonctionnement, pour les parts)
#' @param periode période affichée
#' @param profil profil OFGL (fenêtre « Nomenclature »)
#' @param id_dialogue identifiant HTML de la fenêtre « Nomenclature »
#' @param nomenclature FALSE : ni bouton ni fenêtre « Nomenclature » (face
#'   « évolutions » de la tuile 2), la tuile seule est renvoyée
#' @param actions boutons ajoutés en haut de la tuile
il_carte_composition <- function(blocs, f, col, periode, profil = NULL, id_dialogue = "il-nomenclature",
                                 reperes = NULL, unite = "M€", nomenclature = TRUE, actions = NULL) {
  t <- totaux_blocs(blocs)
  if (!is.null(t)) t <- t[t$exercice >= periode[1] & t$exercice <= periode[2], ]
  titre <- "D'où viennent ses impôts ?"
  question <- paste("Ce qu'elle lève sur son territoire, ce qu'elle reçoit sans le voter (fiscalité reversée,",
                    "parts d'impôts nationaux) et ses taxes indirectes.")
  aide <- paste("Balances comptables DGFiP (budget principal, opérations réelles), compte par compte, sur le périmètre des",
                "agrégats OFGL « impôts locaux » et « autres impôts et taxes », dont le total est inchangé.",
                "Le classement en quatre blocs est établi par Mon budget local et se consulte avec le bouton « Nomenclature ».")
  if (is.null(t) || nrow(t) == 0) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::p(class = "sf-explication", "Le détail des impôts et taxes n'est pas disponible pour cette période."),
                    "", classe = "il-carte-composition", actions = actions))
  }
  ex <- t$exercice
  rrf <- if (!is.null(f) && nrow(f) > 0) f$rrf[match(ex, f$exercice)] else rep(NA_real_, length(ex))
  series <- lapply(seq_len(nrow(BLOCS_FISCALITE)), function(i) {
    b <- BLOCS_FISCALITE[i, ]
    x <- t[[b$id]]
    detail <- vapply(seq_along(ex), function(j) {
      comptes <- principaux_comptes_bloc(blocs, ex[j], b$id, unite)
      paste(c(sprintf("%s %s : %s", b$libelle, ex[j], format_montant(x[j], unite)),
              if (!is.na(rrf[j]) && rrf[j] > 0) sprintf("%s des recettes de fonctionnement", format_pct(100 * x[j] / rrf[j])),
              b$vote, if (length(comptes)) paste("·", comptes),
              sprintf("Balance DGFiP (%s) · classement Mon budget local", t$nomenclature[j])),
            collapse = "\n")
    }, "")
    list(nom = b$libelle, valeurs = x, couleur = b$couleur, detail = detail)
  })
  dernier <- nrow(t)
  # Total net : losange au sommet de la pile, utile quand un bloc est négatif
  # (fiscalité reversée d'une intercommunalité) et que la pile ne le montre pas
  total <- list(nom = "Total des impôts et taxes", valeurs = t$total, couleur = COULEUR_TOTAL_IMPOTS,
                detail = sprintf("Total des impôts et taxes %s : %s\n%s des recettes de fonctionnement\nÉgal à l'agrégat OFGL « impôts et taxes »",
                                 ex, format_montant(t$total, unite),
                                 ifelse(!is.na(rrf) & rrf > 0, format_pct(100 * t$total / rrf), "–")))
  explication <- switch(
    col$famille,
    communes = paste("La commune vote le taux des impôts levés sur son territoire et de ses taxes indirectes. Elle ne",
                     "décide ni de la fiscalité que lui reversent l'intercommunalité et les fonds de péréquation, ni des",
                     "parts d'impôts nationaux."),
    gfp = paste("L'intercommunalité vote le taux de la CFE et, le cas échéant, de sa part de taxes foncières. Une",
                "fiscalité reversée négative (sous zéro) correspond surtout aux attributions de compensation qu'elle",
                "verse aux communes ; le losange donne alors le total net. En 2021 (taxe d'habitation) puis en 2023 (CVAE), des impôts levés sur le territoire ont été",
                "remplacés par une part de TVA nationale."),
    departements = paste("Depuis 2021, le département ne vote plus de taux de taxe foncière et reçoit à la place une part de TVA.",
                         "Ses taxes indirectes, surtout les droits de mutation, suivent le marché immobilier,",
                         "et il n'en fixe le taux que dans une marge étroite."),
    regions = paste("La région ne vote presque plus de taux. L'essentiel de ses recettes fiscales est une part",
                    "d'impôts nationaux (TVA, taxe sur les carburants). Elle vote le tarif de la taxe sur les cartes grises."),
    ""
  )
  bouton <- if (nomenclature) shiny::tags$button(
    type = "button", class = "il-bouton-nomenclature", `aria-haspopup` = "dialog",
    title = "Classement de chaque compte d'impôts et taxes",
    onclick = sprintf("document.getElementById('%s').showModal()", id_dialogue),
    mbl_icon("book"), "Nomenclature"
  )
  carte <- dt_carte(
      titre, question, aide,
      dt_legende(c(
        lapply(series, function(s) list(nom = s$nom, couleur = s$couleur, barre = TRUE,
                                        valeur = format_montant(s$valeurs[dernier], unite))),
        list(list(nom = "Total des impôts et taxes", couleur = COULEUR_TOTAL_IMPOTS, figure = "losange",
                  valeur = format_montant(t$total[dernier], unite)))
      )),
      graphique_barres(ex, series, points = total, titre = "Impôts et taxes par origine", unite = unite,
                       reperes = reperes, empilees = TRUE),
      explication, classe = "il-carte-composition", actions = shiny::tagList(actions, bouton)
  )
  if (!nomenclature) return(carte)
  shiny::tagList(carte, il_dialogue_nomenclature(id_dialogue, blocs, col, profil, unite))
}

#' Classements de chaque exercice de la période
#'
#' @return list(annees, tables) : années ayant des données et, pour chacune,
#'   le résultat de palmares_impots()
palmares_periode <- function(blocs, rei, col, periode) {
  annees <- if (!is.null(blocs)) sort(unique(blocs$exercice[blocs$exercice >= periode[1] & blocs$exercice <= periode[2]]))
  tables <- lapply(annees, function(a) palmares_impots(blocs, a, rei, col$famille))
  garder <- !vapply(tables, is.null, TRUE)
  list(annees = annees[garder], tables = tables[garder])
}

#' Impôts perçus sur la période (palmarès), pour le pouvoir de taux
#' @keywords internal
ids_impots_percus <- function(palmares) {
  unique(unlist(lapply(palmares$tables, function(t) t$id[t$montant > 0])))
}

#' Sélecteur d'année propre à une tuile (www/impots_locaux.js)
#' @keywords internal
il_selecteur_annee <- function(annees, courante, libelle) {
  selecteur_annee_tuile(annees, courante, libelle, classe = "il-palmares-annee")
}

#' Tuile 1 : palmarès des impôts et taxes d'une année
#'
#' Tous les exercices de la période sont rendus d'avance ; le sélecteur
#' d'année, le tri (montant ou catégorie puis montant) et le défilement de la
#' liste se font dans le navigateur (www/impots_locaux.js), sans aller-retour
#' avec le serveur.
#'
#' @param palmares résultat de palmares_periode()
il_carte_palmares <- function(palmares, unite = "M€") {
  titre <- "Quels impôts lui rapportent le plus ?"
  question <- "Le classement d'une année, impôt par impôt ; ce qu'elle reverse ferme la marche."
  aide <- paste("Balances comptables DGFiP (budget principal, réalisé). Les comptes d'impôts et taxes sont regroupés",
                "par impôt d'après leur libellé officiel ; un reversement est déduit de l'impôt reversé. Taxes foncières,",
                "taxe d'habitation et CFE, réunies dans un même compte, sont distinguées grâce au fichier REI.",
                "Le total est celui de l'agrégat OFGL « impôts et taxes ».")
  annees <- palmares$annees
  if (length(annees) == 0) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::p(class = "sf-explication", "Le détail des impôts et taxes n'est pas disponible pour cette période."),
                    "", classe = "il-carte-palmares"))
  }
  courante <- utils::tail(annees, 1)
  commandes <- shiny::div(
    class = "il-palmares-commandes",
    il_selecteur_annee(annees, courante, "Année du classement"),
    shiny::div(
      class = "il-palmares-tri", role = "group", `aria-label` = "Classer",
      shiny::tags$button(type = "button", `data-tri` = "montant", `aria-pressed` = "true", "Par montant"),
      shiny::tags$button(type = "button", `data-tri` = "categorie", `aria-pressed` = "false", "Par catégorie")
    )
  )
  # Total de l'année et sous-total de chaque catégorie (couleurs des jauges)
  totaux <- lapply(seq_along(annees), function(k) {
    p <- palmares$tables[[k]]
    shiny::div(
      class = "il-palmares-total", `data-annee` = annees[k], hidden = if (annees[k] != courante) NA,
      shiny::div(class = "il-palmares-total-chiffre",
                 shiny::span(sprintf("Total des impôts et taxes %s", annees[k])),
                 shiny::strong(format_montant(sum(p$montant), unite))),
      shiny::tags$ul(
        class = "il-palmares-categories",
        lapply(seq_len(nrow(BLOCS_FISCALITE)), function(i) {
          b <- BLOCS_FISCALITE[i, ]
          x <- sum(p$montant[p$bloc == b$id])
          shiny::tags$li(style = sprintf("--k:%s", b$couleur), title = b$vote,
                         shiny::span(class = "il-pastille-k"), b$libelle,
                         shiny::strong(format_montant(x, unite)))
        })
      )
    )
  })
  listes <- lapply(seq_along(annees), function(k) {
    il_palmares_annee(palmares$tables[[k]], annees[k], unite, annees[k] == courante)
  })
  defile <- shiny::div(
    class = "il-palmares-cadre",
    shiny::div(class = "il-palmares-defile", tabindex = "0", `aria-label` = "Classement des impôts et taxes", listes),
    shiny::tags$button(
      type = "button", class = "il-palmares-suite", `aria-label` = "Voir la suite du classement",
      shiny::HTML('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M6 9.5l6 6 6-6"/></svg>'),
      shiny::span(class = "il-palmares-suite-texte", "Voir la suite")
    )
  )
  tableau <- do.call(rbind, lapply(seq_along(annees), function(k) {
    p <- palmares$tables[[k]]
    if (nrow(p) == 0) return(NULL)
    data.frame(`Année` = annees[k], `Impôt` = p$libelle,
               `Catégorie` = BLOCS_FISCALITE$libelle[match(p$bloc, BLOCS_FISCALITE$id)],
               `Montant (€)` = round(p$montant, 2), Comptes = p$comptes, check.names = FALSE)
  }))
  dt_carte(titre, question, aide, totaux, shiny::tagList(defile, donnees_tableau(tableau)), NULL,
           bascules = commandes, classe = "il-carte-palmares",
           dirfi = dirfi(
             precautions = paste("Un reversement (attribution de compensation, péréquation) est déduit de l'impôt concerné.",
                                 "Le classement retient ainsi ce que la collectivité perçoit réellement."),
             a_voir = voir("Les impôts et taxes par habitant, comparés", "comparer")))
}

#' Classement d'une année (liste ordonnée, masquée sauf l'année courante)
#' @keywords internal
#' @param percu,part_de base et libellé de la part affichée de chaque impôt
#' @param pied texte sous la liste ; entete : éléments placés avant la liste
il_palmares_annee <- function(p, annee, unite, visible, percu = sum(p$montant[p$montant > 0]),
                              part_de = "des impôts et taxes perçus (avant reversements)",
                              pied = sprintf("%d impôts et taxes en %s", nrow(p), annee), entete = NULL) {
  maximum <- max(abs(p$montant))
  rang_bloc <- match(p$bloc, BLOCS_FISCALITE$id)
  lignes <- lapply(seq_len(nrow(p)), function(i) {
    b <- BLOCS_FISCALITE[rang_bloc[i], ]
    negatif <- p$montant[i] < 0
    part <- if (!negatif && percu > 0) 100 * p$montant[i] / percu
    largeur <- max(1.5, 100 * abs(p$montant[i]) / maximum)
    comptes <- strsplit(p$comptes[i], ", ", fixed = TRUE)[[1]]
    info <- paste(c(
      sprintf("%s %s : %s", p$libelle[i], annee, format_montant(p$montant[i], unite)),
      if (!is.null(part)) sprintf("%s %s", format_pct(part), part_de),
      if (negatif) "Montant reversé ou prélevé, qui vient en déduction",
      sprintf("Catégorie : %s", b$libelle),
      sprintf("Balance DGFiP (%s), %s %s", p$nomenclature[i], if (length(comptes) > 1) "comptes" else "compte",
              p$comptes[i]),
      if (!is.na(p$note[i])) p$note[i]
    ), collapse = "\n")
    shiny::tags$li(
      class = paste("il-palmares-ligne", if (negatif) "il-negatif"),
      style = sprintf("--k:%s", b$couleur), title = info,
      `data-montant` = round(p$montant[i], 2), `data-rang-bloc` = rang_bloc[i],
      `data-bloc` = b$libelle,
      shiny::span(class = "il-palmares-rang", i),
      shiny::span(class = "il-palmares-icone", icone_impot(p$icone[i])),
      shiny::div(
        class = "il-palmares-corps",
        shiny::div(
          class = "il-palmares-tete",
          shiny::span(class = "il-palmares-nom", p$libelle[i]),
          shiny::span(class = "il-palmares-montant", format_montant(p$montant[i], unite))
        ),
        shiny::div(class = "il-palmares-jauge", shiny::span(style = sprintf("width:%.1f%%", largeur))),
        shiny::div(class = "il-palmares-sous", b$libelle,
                   if (!is.null(part) && part >= 0.1) paste0(" · ", format_pct(part)),
                   if (negatif) " · reversé ou prélevé")
      )
    )
  })
  shiny::div(
    class = "il-palmares-annee-bloc", `data-annee` = annee, hidden = if (!visible) NA,
    entete,
    shiny::tags$ol(class = "il-palmares-liste", lignes),
    if (!is.null(pied)) shiny::p(class = "il-palmares-pied", pied)
  )
}

#' Tuile 2 : les quatre catégories d'impôts d'une année (anneau)
#'
#' L'anneau est dessiné dans le navigateur à partir des totaux par catégorie
#' (attribut data-donnees, JSON) ; un clic sur une catégorie (part de
#' l'anneau ou ligne de la légende) affiche ses impôts, rendus d'avance pour
#' chaque année et chaque catégorie (www/impots_locaux.js).
#'
#' Le bouton « Voir les évolutions » retourne la tuile : elle montre alors
#' les quatre catégories année après année (barres empilées, comme la tuile
#' « D'où viennent ses impôts ? » du mode pro), et « Voir une année » la
#' ramène à l'anneau (animation : www/impots_locaux.js).
#'
#' @param palmares résultat de palmares_periode()
#' @param evolution list(blocs, f, col, periode, reperes, et en mode pro
#'   nomenclature = TRUE, profil, id_dialogue) pour la face « évolutions »,
#'   ou NULL (pas de bouton)
il_carte_categories <- function(palmares, unite = "M€", evolution = NULL) {
  titre <- "Comment se répartissent ses impôts ?"
  question <- "Les quatre catégories d'impôts d'une année. Un clic sur une catégorie affiche ses impôts."
  aide <- paste(c(
    "Balances comptables DGFiP (budget principal, réalisé), classées compte par compte par Mon budget local.",
    sprintf("%s, par exemple %s (%s).", BLOCS_FISCALITE$libelle, BLOCS_FISCALITE$exemples, tolower(BLOCS_FISCALITE$vote)),
    "Une catégorie dont le solde est négatif (fiscalité reversée d'une intercommunalité) reste hors de l'anneau."
  ), collapse = " ")
  annees <- palmares$annees
  if (length(annees) == 0) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::p(class = "sf-explication", "Le détail des impôts et taxes n'est pas disponible pour cette période."),
                    "", classe = "il-carte-categories"))
  }
  vers_evolution <- if (!is.null(evolution)) il_bouton_face("evolution", "Les quatre catégories, année après année")
  vers_annee <- il_bouton_face("annee")
  courante <- utils::tail(annees, 1)
  u <- UNITES_MONTANT[[unite]] %||% UNITES_MONTANT[["M€"]]
  totaux <- stats::setNames(lapply(palmares$tables, function(p) {
    as.list(stats::setNames(vapply(BLOCS_FISCALITE$id, function(b) round(sum(p$montant[p$bloc == b]), 2), 0),
                            BLOCS_FISCALITE$id))
  }), annees)
  donnees <- list(unite = list(diviseur = u[1], decimales = u[2], libelle = unite),
                  blocs = BLOCS_FISCALITE[c("id", "libelle", "couleur", "vote")], annees = totaux)
  json <- as.character(jsonlite::toJSON(donnees, auto_unbox = TRUE, dataframe = "rows", digits = NA))
  # Détail de chaque catégorie, année par année
  details <- lapply(seq_len(nrow(BLOCS_FISCALITE)), function(i) {
    b <- BLOCS_FISCALITE[i, ]
    shiny::div(
      class = "il-cat-detail", `data-bloc` = b$id, style = sprintf("--k:%s", b$couleur), hidden = NA,
      shiny::div(
        class = "il-cat-detail-tete",
        shiny::tags$button(type = "button", class = "il-cat-retour", `aria-label` = "Revenir aux quatre catégories",
                           shiny::HTML('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M14.5 6l-6 6 6 6"/></svg>'),
                           "Toutes les catégories"),
        shiny::div(class = "il-cat-detail-nom", shiny::span(class = "il-pastille-k"), b$libelle),
        shiny::p(class = "il-cat-detail-vote", b$vote)
      ),
      lapply(seq_along(annees), function(k) {
        p <- palmares$tables[[k]]
        p <- p[p$bloc == b$id, ]
        if (nrow(p) == 0) {
          return(shiny::div(class = "il-palmares-annee-bloc", `data-annee` = annees[k],
                            hidden = if (annees[k] != courante) NA,
                            shiny::p(class = "il-palmares-pied", sprintf("Aucun impôt de cette catégorie en %s.", annees[k]))))
        }
        il_palmares_annee(p, annees[k], unite, annees[k] == courante,
                          percu = sum(p$montant[p$montant > 0]), part_de = "de la catégorie",
                          pied = sprintf("%d impôt%s en %s", nrow(p), if (nrow(p) > 1) "s" else "", annees[k]),
                          entete = shiny::div(class = "il-cat-detail-total",
                                              shiny::span(sprintf("Total %s", annees[k])),
                                              shiny::strong(format_montant(sum(p$montant), unite))))
      })
    )
  })
  vue <- shiny::div(
    class = "il-contrib-vue",
    shiny::div(class = "il-donut il-cat-donut", role = "img", `aria-label` = "Répartition par catégorie d'impôts"),
    shiny::div(class = "il-cat-droite", shiny::tags$ul(class = "il-contrib-legende il-cat-legende"), details)
  )
  face_annee <- dt_carte(titre, question, aide, NULL, shiny::tagList(vue, shiny::p(class = "il-contrib-note")),
                         "Cliquez sur une part de l'anneau ou sur une catégorie pour voir ses impôts.",
                         bascules = shiny::div(class = "il-palmares-commandes", il_selecteur_annee(annees, courante, "Année")),
                         actions = vers_evolution)
  face_evolution <- dialogue <- NULL
  if (!is.null(evolution)) {
    e <- evolution
    avec_nomenclature <- isTRUE(e$nomenclature) && !is.null(e$blocs)
    face_evolution <- il_carte_composition(e$blocs, e$f, e$col, e$periode, profil = e$profil,
                                           id_dialogue = e$id_dialogue %||% "il-nomenclature", reperes = e$reperes,
                                           unite = unite, nomenclature = avec_nomenclature, actions = vers_annee)
    # Avec la nomenclature : list(tuile, fenêtre) ; la fenêtre reste hors de la tuile
    if (!inherits(face_evolution, "shiny.tag")) {
      dialogue <- face_evolution[[2]]
      face_evolution <- face_evolution[[1]]
    }
  }
  shiny::tagList(il_carte_deux_faces("il-carte-categories", json, face_annee, face_evolution), dialogue)
}

#' Bouton de bascule entre les deux faces d'une tuile (« Voir les
#' évolutions » / « Voir une année » ; animation : www/impots_locaux.js)
#' @keywords internal
il_bouton_face <- function(vers, titre = NULL) {
  if (identical(vers, "evolution")) {
    return(shiny::tags$button(type = "button", class = "il-bouton-nomenclature il-bouton-face", `data-vers` = "evolution",
                              title = titre %||% "Année après année", mbl_icon("bar-chart"), "Voir les évolutions"))
  }
  shiny::tags$button(
    type = "button", class = "il-bouton-nomenclature il-bouton-face", `data-vers` = "annee",
    title = titre %||% "Revenir à l'anneau d'une année",
    shiny::HTML('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" aria-hidden="true"><circle cx="12" cy="12" r="8"/><path d="M12 4v8l6 5" stroke-linecap="round" stroke-linejoin="round"/></svg>'),
    "Voir une année")
}

#' Tuile à deux faces : l'anneau d'une année (visible) et les évolutions
#' (masquée), chacune construite par dt_carte()
#' @keywords internal
il_carte_deux_faces <- function(classe, json, face_annee, face_evolution = NULL) {
  en_face <- function(carte, nom, visible) {
    carte$attribs$class <- "il-face"
    htmltools::tagAppendAttributes(carte, `data-face` = nom, hidden = if (!visible) NA)
  }
  shiny::div(
    class = paste("ve-carte sf-carte", classe), `data-donnees` = json,
    en_face(face_annee, "annee", TRUE),
    if (!is.null(face_evolution)) en_face(face_evolution, "evolution", FALSE)
  )
}

#' Tuile 3 : qui paie ses impôts (anneau par type de contribuable)
#'
#' Les impôts de chaque exercice sont transmis au navigateur (attribut
#' data-donnees, JSON) : l'anneau se redessine selon l'année et les
#' catégories retenues (www/impots_locaux.js). Seuls les montants perçus y
#' figurent ; les montants reversés ou prélevés sont signalés à part.
#'
#' @param palmares résultat de palmares_periode()
il_carte_contribuables <- function(palmares, unite = "M€", col = NULL, industrie = NULL) {
  titre <- "Qui paie ses impôts ?"
  question <- "La part payée par les ménages, par les entreprises ou par les deux, selon les catégories d'impôts retenues."
  aide <- paste("Contribuable qui acquitte l'impôt, pas celui qui en supporte la charge en dernier ressort (la TVA est",
                "versée par les entreprises mais payée par les consommateurs, compte pour les deux). Pour la taxe foncière,",
                "la part des établissements industriels est connue (REI, depuis 2024) et compte pour les entreprises.",
                "Le reste (logements, bureaux, commerces), que les sources ne séparent pas, compte pour les deux, comme",
                "les ordures ménagères et les droits de mutation. Classement établi par Mon budget local, impôt par impôt.")
  annees <- palmares$annees
  if (length(annees) == 0) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::p(class = "sf-explication", "Le détail des impôts et taxes n'est pas disponible pour cette période."),
                    "", classe = "il-carte-contribuables"))
  }
  courante <- utils::tail(annees, 1)
  u <- UNITES_MONTANT[[unite]] %||% UNITES_MONTANT[["M€"]]
  lignes <- stats::setNames(lapply(seq_along(annees), function(k) {
    r <- if (!is.null(col)) tryCatch(repartition_locaux_tf(annees[k], col, industrie), error = function(e) NULL)
    x <- lignes_contribuables(palmares$tables[[k]], r)
    x$m <- round(x$m, 2)
    x
  }), annees)
  donnees <- list(
    unite = list(diviseur = u[1], decimales = u[2], libelle = unite),
    types = TYPES_CONTRIBUABLES[c("id", "libelle", "couleur", "explication")],
    blocs = BLOCS_FISCALITE[c("id", "libelle", "couleur")],
    annees = lignes
  )
  json <- as.character(jsonlite::toJSON(donnees, auto_unbox = TRUE, dataframe = "rows", digits = NA))
  # Sélecteur compact : une capsule à quatre segments, libellés courts, nom
  # complet au survol ; présent sur les deux faces, toujours synchronisé
  filtres <- function() {
    shiny::div(
      class = "il-contrib-filtres", role = "group", `aria-label` = "Catégories d'impôts retenues",
      lapply(seq_len(nrow(BLOCS_FISCALITE)), function(i) {
        b <- BLOCS_FISCALITE[i, ]
        shiny::tags$button(type = "button", `data-bloc` = b$id, `aria-pressed` = "true", style = sprintf("--k:%s", b$couleur),
                           title = sprintf("%s\n%s\nCliquez pour l'inclure ou l'exclure", b$libelle, b$vote),
                           `aria-label` = b$libelle,
                           shiny::span(class = "il-pastille-k"), LIBELLES_COURTS_BLOCS[[b$id]])
      })
    )
  }
  commandes <- shiny::div(class = "il-palmares-commandes", il_selecteur_annee(annees, courante, "Année"), filtres())
  vue <- shiny::div(
    class = "il-contrib-vue",
    shiny::div(class = "il-donut", role = "img", `aria-label` = "Répartition par type de contribuable"),
    shiny::tags$ul(class = "il-contrib-legende")
  )
  # La note « hors de l'anneau » (écrite par www/impots_locaux.js selon
  # l'année et les catégories) est placée dans la Dirfi
  avis <- dirfi(
    precautions = list(
      paste("La tuile retient le contribuable qui acquitte l'impôt. Celui-ci n'en supporte pas toujours la charge.",
            "Un propriétaire peut ainsi répercuter sa taxe foncière dans le loyer."),
      shiny::span(class = "il-contrib-note")),
    a_voir = "La tuile « Quels taux vote-t-elle ? », qui montre la part décidée par la collectivité."
  )
  tableau <- do.call(rbind, lapply(names(lignes), function(a) {
    x <- lignes[[a]]
    if (is.null(x) || nrow(x) == 0) return(NULL)
    data.frame(`Année` = as.integer(a), `Impôt` = x$l,
               `Catégorie` = BLOCS_FISCALITE$libelle[match(x$b, BLOCS_FISCALITE$id)],
               Contribuable = TYPES_CONTRIBUABLES$libelle[match(x$t, TYPES_CONTRIBUABLES$id)],
               `Montant (€)` = x$m, check.names = FALSE)
  }))
  face_annee <- dt_carte(titre, question, aide, NULL, shiny::tagList(vue, donnees_tableau(tableau)), NULL,
                         bascules = commandes, dirfi = avis,
                         actions = il_bouton_face("evolution", "Les types de contribuables, année après année"))
  # Face « évolutions » : barres empilées dessinées dans le navigateur, selon
  # les catégories retenues (www/impots_locaux.js)
  face_evolution <- dt_carte(
    titre, "Année après année, la part des ménages, des entreprises ou des deux, selon les catégories d'impôts retenues.", aide,
    shiny::div(class = "sf-legende il-contrib-legende-barres"),
    shiny::div(class = "il-contrib-barres", role = "img", `aria-label` = "Impôts perçus par type de contribuable, par année"),
    NULL,
    bascules = shiny::div(class = "il-palmares-commandes il-commandes-droite", filtres()),
    actions = il_bouton_face("annee")
  )
  il_carte_deux_faces("il-carte-contribuables", json, face_annee, face_evolution)
}

#' Fenêtre « Nomenclature » : arborescence OFGL croisée avec les quatre blocs
#'
#' Une section par nomenclature suivie par la collectivité (la plus récente
#' ouverte), au dernier exercice de chacune. Trois colonnes : tranche de
#' l'agrégat OFGL (impôts locaux : fiscalité reversée puis le reste ; autres
#' impôts et taxes), comptes du plan avec leur libellé officiel et le montant
#' de la collectivité, bloc de la tuile. Puis les comptes hors périmètre.
#' @keywords internal
il_dialogue_nomenclature <- function(id, blocs, col, profil, unite = "M€") {
  derniers <- stats::aggregate(exercice ~ nomenclature, data = blocs, FUN = max)
  derniers <- derniers[order(-derniers$exercice), ]
  section <- function(k) {
    nomenclature <- derniers$nomenclature[k]
    an <- derniers$exercice[k]
    lignes <- blocs[blocs$exercice == an, ]
    n <- tryCatch(nomenclature_fiscalite(nomenclature, an, profil, lignes), error = function(e) NULL)
    if (is.null(n)) return(NULL)
    contenu <- shiny::tagList(
      shiny::div(
        class = "il-croise",
        shiny::div(class = "il-croise-entete", "Tranche OFGL"),
        shiny::div(class = "il-croise-entete", sprintf("Comptes (%s %s) et montants %s", sub("A$", "", nomenclature), an, an)),
        shiny::div(class = "il-croise-entete", "Bloc de la tuile"),
        lapply(TRANCHES_OFGL_NOMENCLATURE, function(s) {
          rangs <- lapply(s$origines, function(o) {
            lapply(BLOCS_FISCALITE$id, function(b) {
              x <- n[!is.na(n$origine) & n$origine == o & !is.na(n$bloc) & n$bloc == b, ]
              if (nrow(x) > 0) il_tranche_nomenclature(x, o, b, nomenclature, an, unite)
            })
          })
          if (length(unlist(rangs, recursive = FALSE)) == 0) return(NULL)
          shiny::tagList(shiny::div(class = "il-croise-section", s$titre), rangs)
        })
      ),
      {
        x <- n[is.na(n$bloc), ]
        if (nrow(x) > 0) shiny::tags$details(
          class = "il-hors",
          shiny::tags$summary(sprintf("Comptes du chapitre 73 hors périmètre OFGL (%d)", nrow(x))),
          il_lignes_comptes(x, nomenclature, an, unite)
        )
      }
    )
    shiny::tags$details(
      class = "il-nomenclature", open = if (k == 1) NA,
      shiny::tags$summary(sprintf("Nomenclature %s — exercice %s", sub("A$", " abrégée", nomenclature), an)),
      contenu
    )
  }
  shiny::tags$dialog(
    id = id, class = "mbl-dialogue il-dialogue",
    shiny::tags$button(type = "button", class = "mbl-dialogue-fermer", `aria-label` = "Fermer",
                       onclick = sprintf("document.getElementById('%s').close()", id), "×"),
    shiny::tags$h3("Nomenclature des impôts et taxes"),
    shiny::tags$p(class = "mbl-dialogue-note", paste(
      "À gauche, l'arborescence de l'OFGL divise les impôts et taxes en « impôts locaux » (dont la",
      "fiscalité reversée) et « autres impôts et taxes ». Au centre, chaque compte du chapitre 73 avec son",
      "libellé officiel. À droite, le bloc de la tuile qui le reçoit, selon que la collectivité",
      "vote ou non cette ressource. Quand aucune règle ne s'applique, le compte suit son agrégat OFGL ; le",
      "préfixe de compte le plus long l'emporte. Les montants de", col$nom, "sont en gras. Le survol d'un compte",
      "affiche le motif de son classement.")),
    lapply(seq_len(nrow(derniers)), section),
    shiny::tags$p(class = "mbl-dialogue-note", paste(
      "Les libellés viennent des plans de comptes officiels (DGFiP, DGCL, odm-budgetaire.org), les formules de l'OFGL.",
      "Le classement en blocs est propre à Mon budget local et n'a rien d'officiel."))
  )
}

# Sections de l'arborescence OFGL, dans l'ordre d'affichage, et nom des
# tranches selon l'agrégat d'origine et le bloc
TRANCHES_OFGL_NOMENCLATURE <- list(
  list(titre = "Impôts locaux", origines = c("FR", "IL")),
  list(titre = "Autres impôts et taxes", origines = "AU")
)
NOMS_TRANCHES_OFGL <- list(
  FR = c(leves = "Fiscalité reversée", reversee = "Fiscalité reversée", nationaux = "Fiscalité reversée",
         indirectes = "Fiscalité reversée"),
  IL = c(leves = "Impôts directs", reversee = "Péréquation et prélèvements", nationaux = "Frais de gestion",
         indirectes = "Autres impôts locaux"),
  AU = c(leves = "Impôts directs (outre-mer)", reversee = "Péréquation", nationaux = "Parts d'impôts nationaux",
         indirectes = "Taxes indirectes")
)
PRECISIONS_TRANCHES_OFGL <- c(FR = "sous-agrégat OFGL", IL = "hors fiscalité reversée", AU = "")

#' Une ligne du tableau croisé : tranche, comptes, bloc
#' @keywords internal
il_tranche_nomenclature <- function(x, origine, bloc, nomenclature, an, unite) {
  b <- BLOCS_FISCALITE[BLOCS_FISCALITE$id == bloc, ]
  precision <- PRECISIONS_TRANCHES_OFGL[[origine]]
  # Motif le plus fréquent de la tranche, affiché une fois ; les autres en regard du compte
  motifs <- x$motif[!is.na(x$motif) & !startsWith(x$motif, "Comme l'OFGL")]
  principal <- if (length(motifs)) names(sort(table(motifs), decreasing = TRUE))[1] else NA_character_
  total <- sum(x$montant)
  shiny::tagList(
    shiny::div(
      class = "il-croise-tranche", style = sprintf("--k:%s", b$couleur),
      shiny::div(class = "il-croise-nom", NOMS_TRANCHES_OFGL[[origine]][[bloc]]),
      if (nzchar(precision)) shiny::div(class = "il-croise-precision", precision),
      if (total != 0) shiny::div(class = "il-croise-total", format_montant(total, unite)),
      if (!is.na(principal)) shiny::div(class = "il-croise-motif", principal)
    ),
    shiny::div(class = "il-croise-comptes", il_lignes_comptes(x, nomenclature, an, unite, principal)),
    shiny::div(class = "il-croise-bloc",
               shiny::span(class = "il-pilule", style = sprintf("--k:%s", b$couleur), shiny::tags$i(), b$libelle))
  )
}

#' Comptes d'une tranche, regroupés par compte à quatre chiffres quand la
#' liste est longue
#' @keywords internal
il_lignes_comptes <- function(x, nomenclature, an, unite, motif_principal = NA_character_) {
  propre <- function(m) !is.na(m) & !startsWith(m, "Comme l'OFGL") & m != (motif_principal %||% "")
  ligne <- function(i, motif_groupe = NA_character_) {
    autre_motif <- propre(x$motif[i]) && !identical(x$motif[i], motif_groupe)
    shiny::div(
      class = paste("il-compte", if (x$montant[i] != 0) "il-utilise"),
      title = if (!is.na(x$motif[i])) x$motif[i],
      shiny::tags$code(x$compte[i]),
      shiny::span(class = "il-compte-libelle", x$libelle[i],
                  if (autre_motif) shiny::span(class = "il-compte-motif", x$motif[i])),
      shiny::span(class = "il-compte-montant", if (x$montant[i] != 0) format_montant(x$montant[i], unite))
    )
  }
  if (nrow(x) <= 12) return(lapply(seq_len(nrow(x)), ligne))
  groupes <- substr(x$compte, 1, 4)
  lapply(unique(groupes), function(g) {
    i <- which(groupes == g)
    # Motif commun à tout le groupe : affiché une fois, sous son intitulé
    m <- unique(x$motif[i])
    motif_groupe <- if (length(i) > 1 && length(m) == 1 && propre(m)) m else NA_character_
    shiny::tagList(
      if (length(i) > 1) shiny::div(class = "il-compte-groupe", libelle_compte_73(g, nomenclature, an),
                                    if (!is.na(motif_groupe)) shiny::span(class = "il-compte-motif", motif_groupe)),
      lapply(i, ligne, motif_groupe = motif_groupe)
    )
  })
}

# Impôts de la tuile « la base ou le taux ? » : ceux dont le REI publie
# base, taux et produit chaque année (dispositif, destinataire, libellés)
IMPOTS_BASE_TAUX <- list(
  communes = list(
    tfpb = c("TFPB", "Commune", "taxe foncière bâtie", "taxe foncière sur les propriétés bâties"),
    tfpnb = c("TFPNB", "Commune", "taxe foncière non bâtie", "taxe foncière sur les propriétés non bâties"),
    cfe = c("CFE", "Commune", "CFE", "cotisation foncière des entreprises (CFE)")),
  gfp = list(
    cfe = c("CFE", "GFP / hors zone", "CFE", "cotisation foncière des entreprises (CFE)"),
    tfpb = c("TFPB", "GFP", "taxe foncière bâtie", "taxe foncière sur les propriétés bâties"),
    tfpnb = c("TFPNB", "GFP", "taxe foncière non bâtie", "taxe foncière sur les propriétés non bâties")),
  departements = list(
    tfpb = c("TFPB", "Département", "taxe foncière bâtie", "taxe foncière sur les propriétés bâties"))
)

#' Décompositions effet des bases / effet du taux des impôts de la tuile,
#' impôt principal en tête
#' @return liste nommée de list(id, court, long, d) (d : decomposer_produit()
#'   restreint à la période)
#' @keywords internal
il_decompositions <- function(rei, famille, periode) {
  cands <- IMPOTS_BASE_TAUX[[famille %||% ""]]
  if (is.null(cands) || is.null(rei)) return(list())
  ip <- impot_principal(rei, famille)
  if (!is.null(ip)) cands <- cands[order(names(cands) != tolower(ip$dispositif))]
  res <- list()
  for (id in names(cands)) {
    c <- cands[[id]]
    d <- decomposer_produit(rei, c[1], c[2])
    if (!is.null(d)) d <- d[d$exercice >= periode[1] & d$exercice <= periode[2], ]
    if (!is.null(d) && nrow(d) > 0 && any(d$produit > 0, na.rm = TRUE)) {
      res[[id]] <- list(id = id, court = c[3], long = c[4], d = d)
    }
  }
  res
}

#' Somme des décompositions de plusieurs impôts, par exercice
#' @keywords internal
il_somme_decompositions <- function(impots) {
  ex <- sort(unique(unlist(lapply(impots, function(x) x$d$exercice))))
  somme <- function(champ) vapply(ex, function(e) sum(vapply(impots, function(x) {
    v <- x$d[[champ]][x$d$exercice == e]
    if (length(v) == 0 || is.na(v[1])) 0 else v[1]
  }, 0)), 0)
  data.frame(exercice = ex, base = somme("base"), produit = somme("produit"), variation = somme("variation"),
             effet_taux = somme("effet_taux"), effet_base = somme("effet_base"),
             transfert = vapply(ex, function(e) any(vapply(impots, function(x) isTRUE(x$d$transfert[x$d$exercice == e][1]), TRUE)), TRUE),
             revalorisation = unname(REVALORISATION_VALEURS_LOCATIVES[as.character(ex)]))
}

#' Unité d'affichage adaptée à un petit montant : k€ sous 1 M€, € sous 10 k€
#' @param x montant en euros
#' @param unite unité choisie dans la page
#' @keywords internal
il_unite_lisible <- function(x, unite) {
  if (is.na(x) || unite == "€") return(unite)
  if (x < 1e4) return("€")
  if (x < 1e6) return("k€")
  if (unite == "Mds€" && x < 1e8) "M€" else unite
}

#' Bilan et détail année par année d'un ensemble d'impôts
#' @return list(contenu, bilan)
#' @keywords internal
il_bilan_base_taux <- function(impots, unite, reperes) {
  seul <- length(impots) == 1
  d <- if (seul) impots[[1]]$d else il_somme_decompositions(impots)
  ex <- d$exercice
  # Petits montants : unité plus fine que celle de la page, pour ne pas écrire « 0,0 M€ »
  total <- max(abs(c(sum(d$variation, na.rm = TRUE), sum(d$effet_taux, na.rm = TRUE), sum(d$effet_base, na.rm = TRUE))))
  unite <- il_unite_lisible(total, unite)
  noms <- vapply(impots, `[[`, "", "court")
  sujet <- if (seul) paste("de la", impots[[1]]$long) else
    sprintf("des %d impôts retenus (%s)", length(impots), paste(noms, collapse = ", "))
  sujet_titre <- if (seul) impots[[1]]$long else paste(noms, collapse = " + ")
  # Taux de chaque impôt, pour les info-bulles
  taux_texte <- function(e, debut = FALSE) {
    paste(vapply(impots, function(x) {
      k <- match(e, x$d$exercice)
      if (is.na(k)) return("")
      sprintf("%s%s %s → %s", if (seul) "Taux " else "", if (seul) "" else paste0(x$court, " :"),
              format_pct(x$d$taux_precedent[k]), format_pct(x$d$taux[k]))
    }, ""), collapse = "\n")
  }
  note <- ifelse(d$transfert,
                 "\nEn 2021, le taux départemental est transféré à la commune (suppression de la taxe d'habitation), sans hausse de la pression fiscale.",
                 ifelse(ex == 2021, "\nEn 2021, les valeurs locatives des locaux industriels sont divisées par deux (compensé par l'État).", ""))
  revalo <- ifelse(is.na(d$revalorisation), "",
                   sprintf("\nRevalorisation légale des valeurs locatives des logements : +%s %%", format_nombre(d$revalorisation, 1)))
  series <- list(
    list(nom = "Effet des bases", valeurs = d$effet_base, couleur = COULEURS_IMPOTS[["effet_base"]],
         detail = sprintf("Effet des bases %s : %s\nBase taxable %s%s%s", ex, montant_signe(d$effet_base, unite),
                          format_montant(d$base, unite), revalo, note)),
    list(nom = "Effet du taux", valeurs = d$effet_taux, couleur = COULEURS_IMPOTS[["effet_taux"]],
         detail = sprintf("Effet du taux %s : %s\n%s%s", ex, montant_signe(d$effet_taux, unite),
                          vapply(ex, taux_texte, ""), note))
  )
  points <- list(nom = "Variation du produit", valeurs = d$variation, couleur = COULEURS_IMPOTS[["variation"]],
                 detail = sprintf("Variation du produit %s : %s\nProduit %s", ex, montant_signe(d$variation, unite),
                                  format_montant(d$produit, unite)))
  hausse <- sum(d$variation, na.rm = TRUE)
  par_taux <- sum(d$effet_taux, na.rm = TRUE)
  par_base <- hausse - par_taux
  debut <- min(ex) - 1
  sens <- function(x) if (x >= 0) "augmenté" else "diminué"
  bilan <- sprintf("De %s à %s, le produit %s a %s de %s. L'évolution des bases y contribue pour %s et la %s %s pour %s.",
                   debut, max(ex), sujet, sens(hausse), format_montant(abs(hausse), unite),
                   montant_signe(par_base, unite),
                   if (par_taux >= 0) "hausse" else "baisse", if (seul) "du taux voté" else "des taux votés",
                   montant_signe(par_taux, unite))
  if (abs(par_taux) < 0.005 * max(abs(hausse), 1)) {
    bilan <- sprintf("De %s à %s, le produit %s a %s de %s sous le seul effet des bases, %s.",
                     debut, max(ex), sujet, sens(hausse), format_montant(abs(hausse), unite),
                     if (seul) "le taux voté étant resté inchangé" else "les taux votés étant restés inchangés")
  }
  echelle <- max(abs(c(par_base, par_taux)), 1)
  barre <- function(nom, x, couleur, detail) {
    shiny::div(
      class = "il-bilan-ligne", title = detail,
      shiny::span(class = "il-bilan-nom", nom),
      shiny::span(class = "il-bilan-piste",
                  shiny::span(class = paste("il-bilan-barre", if (x < 0) "il-bilan-negatif"),
                              style = sprintf("width:%.1f%%;background:%s", 100 * abs(x) / echelle, couleur))),
      shiny::strong(class = "il-bilan-valeur", montant_signe(x, unite))
    )
  }
  taux_periode <- paste(vapply(impots, function(x) sprintf("%s : %s → %s %s", x$court, format_pct(x$d$taux_precedent[1]),
                                                           max(x$d$exercice), format_pct(utils::tail(x$d$taux, 1))), ""),
                        collapse = " ; ")
  contenu <- shiny::tagList(
    shiny::tags$p(class = "il-bilan-phrase", bilan),
    shiny::div(
      class = "il-bilan",
      barre("Effet des bases", par_base, COULEURS_IMPOTS[["effet_base"]],
            "Revalorisation légale des valeurs locatives, constructions, démolitions, exonérations"),
      barre(if (seul) "Effet du taux" else "Effet des taux", par_taux, COULEURS_IMPOTS[["effet_taux"]],
            paste0("Taux ", taux_periode, " (décision de la collectivité)"))
    ),
    shiny::tags$details(
      class = "sf-plus-loin il-bilan-detail",
      shiny::tags$summary(shiny::span(class = "sf-plus-loin-titre", "Voir année par année")),
      dt_legende(list(
        list(nom = "Effet des bases", couleur = COULEURS_IMPOTS[["effet_base"]], barre = TRUE,
             valeur = montant_signe(utils::tail(d$effet_base, 1), unite)),
        list(nom = if (seul) "Effet du taux" else "Effet des taux", couleur = COULEURS_IMPOTS[["effet_taux"]], barre = TRUE,
             valeur = montant_signe(utils::tail(d$effet_taux, 1), unite)),
        list(nom = sprintf("Variation en %s", max(ex)), couleur = COULEURS_IMPOTS[["variation"]], figure = "rond",
             valeur = montant_signe(utils::tail(d$variation, 1), unite))
      )),
      graphique_barres(ex, series, points = points, titre = sprintf("Variation du produit : %s", sujet_titre),
                       unite = unite, reperes = reperes)
    )
  )
  list(contenu = contenu, bilan = bilan)
}

#' Tuile « la base ou le taux ? » : pourquoi le produit des impôts à taux
#' voté évolue
#'
#' Une case par impôt dont le fichier REI publie base et taux (taxes
#' foncières, CFE), toutes cochées au départ ; chaque combinaison est
#' calculée d'avance (au plus sept), la bascule se fait dans le navigateur
#' (www/impots_locaux.js).
il_carte_base_taux <- function(rei, col, periode, reperes = NULL, unite = "M€") {
  titre <- "Ses impôts augmentent-ils par la base ou par le taux ?"
  question <- paste("Chaque année, ce qui vient de l'évolution des bases (décidée en partie par le Parlement) et ce qui",
                    "vient des taux votés par la collectivité, pour les impôts cochés.")
  aide <- paste("La variation du produit est la somme de l'effet des bases et de l'effet du taux. L'effet du taux vaut la base",
                "de l'année multipliée par la variation du taux. L'effet des bases est le reste, c'est-à-dire l'évolution des bases au taux de l'année précédente",
                "(revalorisation légale des valeurs locatives, constructions, démolitions, exonérations). Fichier REI,",
                "impôts mis en recouvrement. Seuls figurent les impôts dont la base et le taux sont publiés chaque année",
                "(taxes foncières, CFE). La taxe d'habitation sur les résidences secondaires (bases publiées pour",
                "2024 et 2025 seulement) et la TEOM n'y figurent pas.")
  impots <- il_decompositions(rei, col$famille, periode)
  if (length(impots) == 0) {
    texte <- if (identical(col$famille, "regions")) {
      "Les régions ne votent plus de taux d'impôt direct local. Leur produit fiscal ne dépend donc d'aucune décision de taux."
    } else if (identical(col$famille, "departements")) {
      "Depuis 2021, les départements ne perçoivent plus de taxe foncière. Une période antérieure à 2021 permet de voir cette décomposition."
    } else {
      "Les bases et les taux de cette collectivité ne sont pas disponibles pour la période choisie (fichier REI, 2012-2025)."
    }
    return(dt_carte(titre, question, aide, NULL, shiny::tags$p(class = "ex-vide", texte), NULL))
  }
  ids <- names(impots)
  # Toutes les combinaisons d'impôts (ensemble complet en premier, visible)
  combinaisons <- unlist(lapply(rev(seq_along(ids)), function(k) utils::combn(ids, k, simplify = FALSE)), recursive = FALSE)
  rendus <- lapply(combinaisons, function(cle) il_bilan_base_taux(impots[cle], unite, reperes))
  panneaux <- lapply(seq_along(combinaisons), function(i) {
    shiny::div(class = "il-bt-panneau", `data-cle` = paste(combinaisons[[i]], collapse = "+"),
               hidden = if (i > 1) NA, rendus[[i]]$contenu)
  })
  commandes <- if (length(ids) > 1) {
    shiny::div(
      class = "il-bt-impots", role = "group", `aria-label` = "Impôts pris en compte",
      shiny::span(class = "il-bt-impots-titre", "Impôts :"),
      lapply(ids, function(id) shiny::tags$label(
        class = "sf-bascule il-bt-impot", title = impots[[id]]$long,
        shiny::tags$input(type = "checkbox", checked = NA, value = id),
        shiny::span(paste0(toupper(substr(impots[[id]]$court, 1, 1)), substring(impots[[id]]$court, 2)))))
    )
  } else {
    shiny::tags$p(class = "il-bt-impots il-bt-impots--seul",
                  sprintf("Impôt retenu, %s (seul impôt dont la base et le taux sont publiés pour la période).", tolower_premiere(impots[[1]]$long)))
  }
  dt_carte(
    titre, question, aide, NULL, panneaux,
    NULL, bascules = commandes,
    classe = "il-carte-base-taux",
    dirfi = dirfi(
      analyse = rendus[[1]]$bilan,
      precautions = c("Seul l'effet du taux relève d'une décision de la collectivité. Les valeurs locatives sont revalorisées chaque année par la loi.",
                      if (identical(col$famille, "departements") && periode[2] > 2020)
                        "Depuis 2021, le département ne perçoit plus de taxe foncière et la série s'arrête en 2020."),
      hypotheses = c("L'effet des bases regroupe la revalorisation légale, les constructions, les démolitions et les exonérations.",
                     "La taxe d'habitation sur les résidences secondaires et la TEOM restent hors de ce calcul, faute de bases publiées chaque année.")
    )
  )
}

#' Tuile 4 : taux votés, comparés à la strate
il_carte_taux <- function(rei, moyennes, col, periode, reperes = NULL, complements = NULL,
                          ids_percus = character(), groupe = NULL) {
  titre <- "Quels taux vote-t-elle ?"
  aide <- paste("Taux votés par l'assemblée, impôt par impôt (fichier de recensement des éléments d'imposition, REI,",
                "publié par l'OFGL). Le produit d'un impôt est égal à la base multipliée par le taux. Le sélecteur",
                "liste les impôts dont la collectivité fixe le taux ou le tarif ; ceux dont aucune série n'est publiée",
                "sont signalés sous le graphique. Les moyennes portent sur les collectivités de même catégorie qui lèvent l'impôt,",
                "en France puis dans la même strate (communes de même taille ; intercommunalités de même régime",
                "fiscal), pondérées par les bases ; moyenne simple des communes pour la majoration des résidences",
                "secondaires, le coefficient de TASCOM et la taxe d'habitation des intercommunalités.",
                REGLES_LIEN_TAUX)
  pouvoirs <- impots_pouvoir_taux(col$famille, ids_percus, rei, complements)
  # Impôt principal en tête (CFE pour une intercommunalité à fiscalité professionnelle unique)
  ip <- impot_principal(rei, col$famille)
  if (!is.null(ip)) pouvoirs <- pouvoirs[order(pouvoirs$id != tolower(ip$dispositif)), ]
  panneaux <- list()
  for (k in which(pouvoirs$donnees)) {
    p <- il_panneau_taux(pouvoirs$id[k], pouvoirs$libelle[k], rei, moyennes, col, periode, reperes, complements,
                         groupe)
    if (!is.null(p)) panneaux[[length(panneaux) + 1]] <- p
  }
  ids_affiches <- vapply(panneaux, `[[`, "", "id")
  sans <- pouvoirs[!pouvoirs$id %in% ids_affiches, ]
  note_sans <- if (nrow(sans) > 0) {
    sprintf("Taux votés sans série disponible ici, %s.",
            paste(ifelse(is.na(sans$precision), sprintf("%s (hors de la période choisie)", tolower_premiere(sans$libelle)),
                         sprintf("%s (%s)", tolower_premiere(sans$libelle), sans$precision)), collapse = ", "))
  }
  # Impôts sans série : listés dans la tuile, repliés
  autres_pouvoirs <- if (nrow(sans) > 0) shiny::tags$details(
    class = "sf-plus-loin il-taux-autres",
    shiny::tags$summary(shiny::span(class = "sf-plus-loin-titre", if (nrow(sans) == 1) "Elle fixe aussi le taux ou le tarif d'un autre impôt"
      else sprintf("Elle fixe aussi le taux ou le tarif de %d autres impôts", nrow(sans)))),
    shiny::tags$ul(lapply(seq_len(nrow(sans)), function(i) shiny::tags$li(
      shiny::strong(sans$libelle[i]), ", ",
      if (is.na(sans$precision[i])) "pas de taux publié pour la période choisie" else sans$precision[i]))),
    shiny::tags$p(class = "sf-explication", "Pas de série de taux publiée pour ces impôts.", REGLES_LIEN_TAUX)
  )
  note_gemapi <- if ("gemapi" %in% ids_percus) {
    "La taxe GEMAPI n'a pas de taux. L'assemblée en vote le produit, réparti ensuite entre les impôts locaux."
  }
  if (length(panneaux) == 0) {
    texte <- if (identical(col$famille, "regions")) {
      "Les régions ne votent plus de taux d'impôt direct local."
    } else if (identical(col$famille, "departements")) {
      "Depuis 2021, les départements ne votent plus de taux de taxe foncière."
    } else {
      "Les taux de cette collectivité ne sont pas disponibles pour la période choisie (fichier REI, 2012-2025)."
    }
    return(dt_carte(titre, "Les taux des impôts locaux votés par l'assemblée.", aide, NULL,
                    shiny::tagList(shiny::tags$p(class = "ex-vide", texte), autres_pouvoirs),
                    if (!is.null(note_gemapi)) note_gemapi,
                    classe = "il-carte-taux"))
  }
  choix <- shiny::tags$label(
    class = "mbl-annee-tuile il-taux-choix",
    mbl_icon("percent"),
    shiny::tags$select(
      class = "il-taux-impot", `aria-label` = "Impôt dont afficher le taux",
      lapply(panneaux, function(p) shiny::tags$option(value = p$id, p$libelle))
    ),
    shiny::span(class = "il-taux-compte", sprintf("%d impôt%s", length(panneaux), if (length(panneaux) > 1) "s" else ""))
  )
  corps <- lapply(seq_along(panneaux), function(i) {
    p <- panneaux[[i]]
    shiny::div(class = "il-taux-panneau", `data-impot` = p$id, hidden = if (i > 1) NA,
               p$legende, p$graphique)
  })
  notes <- Filter(nzchar, vapply(panneaux, function(p) if (nzchar(p$note)) sprintf("%s. %s", p$libelle, p$note) else "", ""))
  dt_carte(
    titre, "Les taux votés par l'assemblée, impôt par impôt.", aide, NULL, shiny::tagList(corps, autres_pouvoirs),
    NULL,
    dirfi = dirfi(precautions = c(notes, REGLES_LIEN_TAUX), hypotheses = note_gemapi, a_voir = note_sans),
    bascules = shiny::div(class = "il-taux-entete", choix, case_valeurs()),
    classe = paste("il-carte-taux", if (any(vapply(panneaux, `[[`, TRUE, "strate"))) "sf-masque-strate",
                   if (any(vapply(panneaux, `[[`, TRUE, "nationale"))) "sf-masque-nationale")
  )
}

#' Première lettre en minuscule (sauf sigle)
#' @keywords internal
tolower_premiere <- function(x) ifelse(grepl("^[A-Z]{2}", x), x, paste0(tolower(substr(x, 1, 1)), substring(x, 2)))

#' Panneau d'un impôt de la tuile « Quels taux vote-t-elle ? »
#'
#' @return list(id, libelle, legende, graphique, note, strate) ou NULL (pas
#'   de taux sur la période)
#' @keywords internal
il_panneau_taux <- function(id, libelle, rei, moyennes, col, periode, reperes, complements, groupe = NULL) {
  communes <- identical(col$famille, "communes")
  couleur <- COULEURS_DETTE[["collectivite"]]
  dans <- function(x) x[x$exercice >= periode[1] & x$exercice <= periode[2], ]
  if (id %in% c("tfpb", "tfpnb", "cfe")) {
    disp <- toupper(id)
    dest <- switch(col$famille, communes = "Commune", departements = "Département",
                   gfp = if (id == "cfe") "GFP / hors zone" else "GFP")
    s <- dans(serie_rei(rei, disp, dest))
    if (nrow(s) == 0) return(NULL)
    ex <- s$exercice
    # Taux voté (communes) ; intercommunalités et départements : taux moyen
    # effectif (lissages et zones font varier le taux d'une commune à l'autre)
    taux <- if (communes) ifelse(is.na(s$taux_vote), s$taux_net, s$taux_vote) else s$taux_net
    nature <- if (communes) "voté" else "moyen"
    source <- "Base fiscale simplifiée (REI), OFGL, 2012-2025."
  } else {
    s <- if (!is.null(complements)) dans(complements[complements$impot == id, ])
    if (is.null(s) || nrow(s) == 0) return(NULL)
    ex <- s$exercice
    taux <- s$taux
    nature <- if (id == "teom" && !communes) "moyen" else if (id == "tascom") "" else "voté"
    source <- if (id == "teom") "Base fiscale simplifiée (REI), OFGL, 2012-2025, zone à taux plein." else
      "REI détaillé publié par l'OFGL, pour 2024 et 2025 seulement."
  }
  coefficient <- id == "tascom"
  fmt <- function(v) if (coefficient) format_nombre(v, 2) else format_pct(v)
  nom_serie <- if (coefficient) "Coefficient multiplicateur" else sprintf("Taux %s", nature)
  series <- list(list(nom = col$nom, valeurs = taux, couleur = couleur,
                      detail = sprintf("%s %s : %s", nom_serie, ex, fmt(taux))))
  legende <- list(list(nom = nom_serie, couleur = couleur, valeur = sprintf("%s en %s", fmt(utils::tail(taux, 1)), max(ex))))
  notes <- character()
  # Taxe foncière des communes : part départementale ajoutée avant 2021,
  # pour lire le transfert ; moyenne de la strate
  dep <- if (communes && id == "tfpb") serie_rei(rei, "TFPB", "Département")
  if (!is.null(dep) && any(ex <= 2020 & ex %in% dep$exercice)) {
    cumul <- ifelse(ex <= 2020, taux + dep$taux_net[match(ex, dep$exercice)], ifelse(ex == 2021, taux, NA_real_))
    series[[length(series) + 1]] <- list(
      nom = "Avec la part départementale", valeurs = cumul, couleur = COULEURS_IMPOTS[["departement"]], tirets = TRUE,
      detail = ifelse(ex <= 2020,
                      sprintf("%s : taux communal %s + départemental %s = %s", ex, format_pct(taux),
                              format_pct(dep$taux_net[match(ex, dep$exercice)]), format_pct(cumul)),
                      sprintf("%s : la part départementale est intégrée au taux communal (%s)", ex, format_pct(taux))))
    legende[[length(legende) + 1]] <- list(nom = "Avec la part départementale (avant 2021)",
                                           couleur = COULEURS_IMPOTS[["departement"]], tirets = TRUE)
    notes <- c(notes, "Le saut de 2021 correspond au transfert à la commune de l'ancien taux départemental de taxe foncière, sans hausse de la pression fiscale.")
  }
  # Moyennes de la catégorie, en France et dans la strate
  moyenne <- function(g) {
    if (is.null(moyennes) || is.null(g) || length(g) != 1 || is.na(g)) return(NULL)
    x <- moyennes[moyennes$impot == id & moyennes$groupe == as.character(g), ]
    v <- x$taux[match(ex, x$exercice)]
    if (any(!is.na(v))) v
  }
  nom_moyenne <- switch(col$famille, communes = "Moyenne des communes", gfp = "Moyenne des intercommunalités",
                        departements = "Moyenne des départements", "Moyenne nationale")
  if (id == "majoration_thrs") nom_moyenne <- "Moyenne des communes qui l'appliquent"
  nom_moyenne_france <- nom_moyenne
  mn <- moyenne("")
  if (!is.null(mn)) {
    series[[length(series) + 1]] <- list(
      nom = nom_moyenne, valeurs = mn, couleur = COULEUR_MOYENNE_TAUX, tirets = TRUE, classe = CLASSE_NATIONALE,
      detail = sprintf("%s (France) %s : %s", nom_moyenne, ex, fmt(mn)))
    legende[[length(legende) + 1]] <- list(nom = sprintf("%s (France)", nom_moyenne), couleur = COULEUR_MOYENNE_TAUX,
                                           tirets = TRUE, famille = "nationale",
                                           valeur = fmt(utils::tail(mn[!is.na(mn)], 1)))
  }
  ts <- moyenne(groupe)
  a_strate <- !is.null(ts)
  libelle_strate <- if (a_strate) switch(col$famille,
    communes = paste("communes", TRANCHES_COMMUNES[[as.character(groupe)]] %||% ""),
    gfp = REGIMES_GFP[[as.character(groupe)]] %||% "intercommunalités de même régime fiscal")
  if (a_strate) {
    nom_moyenne <- if (col$famille == "communes") "Moyenne des communes de même taille" else paste("Moyenne des", libelle_strate)
    series[[length(series) + 1]] <- list(
      nom = nom_moyenne, valeurs = ts, couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
      classe = CLASSE_STRATE, detail = sprintf("Moyenne des %s %s : %s", libelle_strate, ex, fmt(ts)))
    legende[[length(legende) + 1]] <- list(nom = nom_moyenne, couleur = COULEURS_DETTE[["strate"]],
                                           tirets = TRUE, famille = "strate",
                                           valeur = fmt(utils::tail(ts[!is.na(ts)], 1)))
    notes <- c(notes, sprintf("Comparaison avec les %s.", libelle_strate))
  }
  notes <- c(notes, switch(
    id,
    tfpb = if (identical(col$famille, "departements") && periode[2] > 2020)
      "Depuis 2021, le département ne vote plus de taux de taxe foncière et la série s'arrête en 2020.",
    th = paste("Depuis 2021, la collectivité ne perçoit plus que la taxe d'habitation sur les résidences secondaires",
               "(celle des résidences principales, versée à l'État en 2021 et 2022, est supprimée depuis 2023).",
               "La taxe sur les logements vacants, si elle est instituée, suit ce taux."),
    majoration_thrs = paste("Majoration de la part communale de taxe d'habitation sur les résidences secondaires,",
                            "possible en zone de logement tendu (de 5 à 60 %)."),
    teom = if (!communes) "Taux moyen des communes du territoire, la TEOM pouvant être zonée.",
    tascom = "Coefficient appliqué au tarif national de la taxe, voté entre 0,8 et 1,2 (1,3 dans certains cas).",
    NULL
  ))
  if (!communes && id %in% c("tfpb", "tfpnb", "cfe")) {
    notes <- c(notes, "Le taux moyen rapporte le produit à la base, les taux pouvant différer d'une commune à l'autre.")
  }
  comparer <- menu_comparer(c(
    nationale = if (!is.null(mn)) sprintf("%s (France)", nom_moyenne_france) else NA,
    strate = if (a_strate) nom_moyenne else NA))
  list(
    id = id, libelle = libelle, strate = a_strate, nationale = !is.null(mn),
    legende = shiny::tagAppendChild(dt_legende(legende), comparer),
    graphique = graphique_taux(ex, series, titre = sprintf("%s : %s", libelle, tolower(nom_serie)),
                               suffixe = if (coefficient) "" else " %", haut_min = if (coefficient) 1.2 else 5,
                               reperes = reperes, afficher_valeurs = TRUE, decimales_valeurs = if (coefficient) 2 else 1),
    note = paste(c(notes, source), collapse = " ")
  )
}

#' Tuile 5 : impôts par habitant, face à la strate
#'
#' Communes et intercommunalités : impôts levés sur le territoire (impôts
#' locaux hors fiscalité reversée). Départements et régions, qui ne lèvent
#' presque plus d'impôt direct depuis 2021 : ensemble des impôts et taxes.
il_carte_par_habitant <- function(f, st, col, reperes = NULL) {
  ex <- f$exercice
  tout <- col$famille %in% c("departements", "regions")
  montant <- if (tout) f$impots_locaux + f$autres_impots else f$impots_directs
  quoi <- if (tout) "Impôts et taxes" else "Impôts levés sur le territoire"
  par_hab <- ifelse(!is.na(f$population) & f$population > 0, montant / f$population, NA_real_)
  strate <- if (!is.null(st)) {
    if (tout) colonne(st, "ofgl_impots_locaux") + colonne(st, "ofgl_autres_impots")
    else colonne(st, "ofgl_impots_locaux") - colonne(st, "ofgl_fiscalite_reversee")
  }
  a_strate <- !is.null(strate) && any(!is.na(strate))
  series <- list(list(nom = col$nom, valeurs = round(par_hab), couleur = COULEURS_DETTE[["collectivite"]],
                      detail = sprintf("%s %s : %s par habitant\n%s habitants · agrégats OFGL",
                                       quoi, ex, format_euros(par_hab), format_nombre(f$population))))
  if (a_strate) series[[2]] <- list(
    nom = "Moyenne de la strate", valeurs = round(strate), couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
    classe = CLASSE_STRATE, detail = sprintf("Moyenne de la strate %s : %s par habitant", ex, format_euros(strate)))
  dernier <- utils::tail(which(!is.na(par_hab)), 1)
  dt_carte(
    "Combien par habitant ?",
    if (tout) "L'ensemble de ses impôts et taxes, rapporté au nombre d'habitants, face aux collectivités de même catégorie."
    else "Les impôts levés sur son territoire, rapportés au nombre d'habitants, face aux collectivités de même taille.",
    paste(if (tout) "Impôts locaux et autres impôts et taxes (agrégats OFGL), fractions de TVA comprises,"
          else "Impôts locaux hors fiscalité reversée (agrégats OFGL),",
          "divisés par la population de l'année (population totale INSEE). Ce montant inclut les impôts payés par les",
          "entreprises et ne mesure donc pas ce que paie un ménage."),
    dt_legende(c(
      list(list(nom = col$nom, couleur = COULEURS_DETTE[["collectivite"]],
                valeur = if (length(dernier) == 1) sprintf("%s/hab en %s", format_euros(par_hab[dernier]), ex[dernier]))),
      if (a_strate) list(list(nom = "Moyenne de la strate", couleur = COULEURS_DETTE[["strate"]], tirets = TRUE,
                              famille = "strate", valeur = sprintf("%s/hab", format_euros(utils::tail(strate[!is.na(strate)], 1)))))
    ), strate = a_strate),
    graphique_taux(ex, series, titre = sprintf("%s, par habitant", quoi), suffixe = " €", haut_min = 0,
                   reperes = reperes),
    if (tout) "Depuis 2021, l'essentiel de ces recettes est une part de TVA nationale, que la collectivité ne vote pas."
    else "Un montant élevé peut venir de taux élevés, de bases importantes (locaux d'entreprises, résidences secondaires) ou des deux.",
    classe = if (a_strate) "sf-masque-strate"
  )
}
