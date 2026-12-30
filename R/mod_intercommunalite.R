# Rubrique « Intercommunalité » du mode citoyen, pour une commune ou un EPCI
# (sans objet pour les départements et régions) :
#   1. Qui fait quoi : pour chaque domaine du bloc communal, qui exerce les
#      compétences (l'intercommunalité, un syndicat, la commune), d'après
#      BANATIC (R/intercommunalite.R)
#   2. Intégration de l'intercommunalité : part des dépenses du bloc qu'elle
#      porte, flux financiers avec ses communes (et, pour une commune, ses
#      propres flux), d'après les balances DGFiP

#' Premier exercice proposé (comptes des flux stables depuis la réforme
#' de la M14 en 2016 et les transferts de la loi NOTRe)
PREMIER_EXERCICE_INTERCO <- 2017L

COULEURS_INTERCO <- c(epci = "#b5542d", syndicat = "#2f6f8f", via_epci = "#6f8fa3", commune = "#8c7d6e")

#' Interface de la rubrique Intercommunalité
#' @param id identifiant du module
mod_intercommunalite_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf ic", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Intercommunalité
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param reference,integrer,banatic chargeurs (remplaçables en test)
mod_intercommunalite_server <- function(id, collectivite_rv,
                                        reference = collectivites_reference,
                                        integrer = integration_interco_gardee,
                                        banatic = banatic_donnees) {
  shiny::moduleServer(id, function(input, output, session) {
    collectivite <- shiny::reactive({
      selection <- collectivite_rv()
      if (is.null(selection)) return(NULL)
      ref <- reference()
      ligne <- ref[ref$siren == selection$siren, ]
      c(selection, list(famille = ligne$famille_dgfip[1], population = ligne$population[1],
                        siren_gfp = ligne$siren_gfp[1]))
    })

    # Intercommunalité dont on étudie l'intégration : la sélection (EPCI) ou
    # l'EPCI de la commune
    epci <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      ref <- reference()
      s <- if (identical(col$strate, "Intercommunalité")) col$siren else col$siren_gfp
      if (is.null(s) || is.na(s) || !nzchar(s)) return(NULL)
      e <- ref[ref$siren == s, ]
      if (nrow(e) == 0) return(NULL)
      list(siren = s, nom = e$nom[1], famille = e$famille_dgfip[1], population = e$population[1],
           communes = ref$siren[ref$siren_gfp %in% s & ref$strate == "Commune"])
    })

    exercices <- shiny::reactive({
      a <- annees_balances_dgfip("communes")
      a[a >= PREMIER_EXERCICE_INTERCO]
    })
    annee <- shiny::reactiveVal(NULL)
    shiny::observeEvent(collectivite(), annee(NULL))
    shiny::observeEvent(input$nav, {
      cible <- (annee() %||% max(exercices())) + input$nav
      if (cible %in% exercices()) annee(cible)
    })
    shiny::observeEvent(input$choix, {
      if (input$choix %in% exercices()) annee(as.integer(input$choix))
    })

    # Comptes : le dernier exercice publié pour l'EPCI, à défaut le précédent
    integration <- shiny::reactive({
      e <- epci()
      if (is.null(e)) return(NULL)
      ex <- exercices()
      essais <- if (is.null(annee())) rev(utils::tail(ex, 2)) else annee()
      shiny::withProgress(message = "Chargement des comptes du bloc communal", detail = e$nom, value = 0.3, {
        r <- NULL
        for (an in essais) {
          r <- tryCatch(integrer(e$siren, e$communes, an, e$famille),
                        error = function(err) NULL)
          if (!is.null(r)) break
        }
        r
      })
    })

    output$contenu <- shiny::renderUI({
      col <- collectivite()
      if (is.null(col)) {
        return(sf_message_rubrique("Intercommunalité",
                                   "Choisissez une commune ou une intercommunalité dans la barre ci-dessus."))
      }
      if (col$strate %in% STRATES_SANS_INTERCOMMUNALITE) {
        return(sf_message_rubrique("Intercommunalité", sprintf(
          "Cette rubrique est sans objet pour %s (%s). Ses coopérations figurent dans la vue d'ensemble.",
          col$nom, tolower(col$strate))))
      }
      donnees <- banatic()
      if (is.null(donnees) || is.null(donnees$competences)) {
        return(sf_message_rubrique("Intercommunalité",
                                   "Les données BANATIC ne sont pas disponibles. Exécutez : Rscript data-raw/08_banatic.R"))
      }
      ic_page(col, epci(), gestion_competences(col$siren, col$strate, donnees), integration(),
              exercices(), session$ns, donnees)
    })
  })
}

#' Page de la rubrique
#' @keywords internal
ic_page <- function(col, epci, gestion, integ, exercices, ns = shiny::NS(NULL), donnees = banatic_donnees()) {
  an <- if (!is.null(integ)) integ$exercice else max(exercices)
  commune <- identical(col$strate, "Commune")
  entete <- entete_rubrique(
    col, "Intercommunalité", pastille_annee(ns, an, exercices),
    if (commune && !is.null(epci)) sprintf("Commune membre de %s", epci$nom)
    else if (commune) "Commune sans intercommunalité"
    else sprintf("%s · %s communes membres", col$strate, format_nombre(length(epci$communes))),
    NULL
  )
  shiny::tagList(
    entete,
    shiny::div(class = "sf-grille ic-grille",
               ic_carte_qui_fait_quoi(col, gestion, epci),
               ic_carte_integration(col, epci, integ)),
    pied_sources(sprintf(paste(
      "Compétences : BANATIC (base nationale sur l'intercommunalité, ministère de l'Intérieur), export du %s,",
      "rangées en domaines par Mon budget local. Flux et dépenses : balances comptables DGFiP %s, opérations réelles,",
      "budget principal et budgets annexes additionnés."),
      format(donnees$date_export, "%d/%m/%Y"), an), organismes = c("DGCL", "DGFiP"))
  )
}

# ---- Tuile 1 : qui fait quoi ----

#' Pastille d'un acteur (légendes de la tuile d'intégration)
#' @keywords internal
ic_acteur <- function(nom, lien, titre = NULL) {
  shiny::span(class = paste0("ic-acteur ic-acteur--", lien), title = titre, nom)
}

#' Carré d'une compétence (gestion parmi GESTIONS)
#' @keywords internal
ic_carre <- function(gestion, attributs = list()) {
  do.call(shiny::span, c(list(class = paste0("ic-carre ic-carre--", gestion)), attributs,
                         if (startsWith(gestion, "mixte")) list(shiny::tags$i())))
}

#' Libellés des gestionnaires, pour la légende et les infobulles
#' @keywords internal
ic_libelles_gestion <- function(commune, nom_epci) {
  c(epci = nom_epci,
    mixte = sprintf("%s et un syndicat", nom_epci),
    mixte_incertain = sprintf("%s et un syndicat (sans certitude)", nom_epci),
    syndicat = "Un syndicat",
    incertain = if (commune) "Un syndicat, sans certitude pour la commune" else "Un syndicat à la carte",
    commune = if (commune) "La commune, ou personne" else "Les communes, ou personne")
}

#' Phrase de l'infobulle : qui gère la compétence
#' @keywords internal
ic_phrase_gestion <- function(gestion, detail, commune) {
  reste <- if (commune) "Restée à la commune, ou non exercée sur le territoire."
           else "Restée aux communes, ou non exercée sur le territoire."
  if (gestion == "commune") return(reste)
  incertitude <- if (gestion %in% c("incertain", "mixte_incertain")) {
    if (commune) " La commune n'a peut-être pas confié cette compétence au syndicat."
    else " Les communes n'ont peut-être pas toutes confié cette compétence au syndicat."
  } else ""
  paste0(gsub(" ; ", ", ", detail, fixed = TRUE), ".", incertitude)
}

ic_carte_qui_fait_quoi <- function(col, gestion, epci = NULL) {
  commune <- identical(col$strate, "Commune")
  nom_epci <- if (commune) (epci$nom %||% "L'intercommunalité") else col$nom
  libelles <- ic_libelles_gestion(commune, nom_epci)
  ligne <- function(d) {
    x <- gestion[gestion$domaine == d, , drop = FALSE]
    x <- x[order(match(x$gestion, GESTIONS)), , drop = FALSE]
    shiny::div(
      class = "ic-ligne",
      shiny::span(class = "ic-domaine", d),
      shiny::span(class = "ic-carres", lapply(seq_len(nrow(x)), function(k) ic_carre(x$gestion[k], list(
        tabindex = "0", role = "button",
        `aria-label` = sprintf("%s : %s", x$libelle_court[k], ic_phrase_gestion(x$gestion[k], x$detail[k], commune)),
        `data-titre` = x$libelle_court[k],
        `data-qui` = ic_phrase_gestion(x$gestion[k], x$detail[k], commune),
        `data-officiel` = if (!identical(x$libelle_court[k], x$competence[k])) x$competence[k])))),
      shiny::div(class = "ic-epingle")
    )
  }
  themes <- lapply(THEMES_BLOC, function(t) {
    x <- gestion[gestion$domaine %in% t$domaines, , drop = FALSE]
    groupe <- sum(x$gestion != "commune")
    shiny::tags$section(
      class = "ic-theme",
      shiny::tags$h4(class = "ic-theme-titre",
                     shiny::span(class = "ic-theme-icone", mbl_icon(t$icone)),
                     shiny::span(t$titre),
                     shiny::span(class = "ic-theme-compte",
                                 title = "Compétences confiées à un groupement, sur le total du thème",
                                 sprintf("%s sur %s en commun", groupe, nrow(x)))),
      lapply(t$domaines, ligne)
    )
  })
  n <- function(g) sum(gestion$gestion %in% g)
  n_epci <- n(c("epci", "mixte", "mixte_incertain"))
  n_synd <- n(c("syndicat", "incertain"))
  lecture <- sprintf(
    "%s exerce %s des %s compétences du bloc communal recensées par BANATIC, des syndicats seuls %s%s. Les %s autres restent %s ou ne sont pas exercées.",
    nom_epci, n_epci, nrow(gestion), n_synd,
    if (n("incertain") > 0) sprintf(" (dont %s sans certitude)", n("incertain")) else "",
    n("commune"), if (commune) "à la commune" else "aux communes")
  legende <- shiny::div(
    class = "ic-legende",
    lapply(GESTIONS[GESTIONS %in% c(unique(gestion$gestion), "epci", "commune")], function(g)
      shiny::span(class = "ic-legende-item", ic_carre(g), libelles[[g]]))
  )
  dt_carte(
    "Qui fait quoi",
    "Un carré par compétence, coloré selon qui la gère.",
    paste("Compétences déclarées dans BANATIC par chaque groupement, rangées en 18 domaines et 5 thèmes. BANATIC ne dit rien des communes :",
          "une compétence qu'aucun groupement ne déclare est réputée restée à la commune, qui garde la clause générale de",
          "compétence, ou n'est pas exercée sur le territoire. Un groupement peut n'exercer une compétence que pour une partie",
          "du domaine (« intérêt communautaire »). Survolez ou touchez un carré pour le détail."),
    NULL,
    shiny::tagList(shiny::div(class = "ic-themes", themes), legende),
    NULL,
    classe = "sf-carte--large ic-carte-competences",
    lecture = lecture,
    image = FALSE,
    dirfi = dirfi(
      analyse = lecture,
      precautions = c(
        "BANATIC indique qui détient une compétence. Elle ne renseigne ni sur son financement ni sur l'ampleur de son exercice.",
        "Un syndicat à la carte, ou auquel l'intercommunalité adhère, n'intervient pas toujours pour toutes les communes. Ces carrés figurent en bleu clair.",
        "Une compétence exercée par l'intercommunalité sort des comptes de la commune. La comparaison de deux communes doit donc porter sur les deux niveaux."),
      a_voir = list(rubrique = "comparer", libelle = "Comparer")
    )
  )
}

# ---- Tuile 2 : intégration de l'intercommunalité ----

#' Barre de partage EPCI / communes
#' @keywords internal
ic_barre <- function(titre, part, montant_epci, montant_communes) {
  if (is.na(part)) return(NULL)
  p <- max(0, min(100, part))
  shiny::div(
    class = "ic-barre",
    shiny::div(class = "ic-barre-titre", titre),
    shiny::div(
      class = "ic-barre-piste",
      shiny::div(class = "ic-barre-epci", style = sprintf("width:%.1f%%", p),
                 title = sprintf("Intercommunalité : %s", ic_montant(montant_epci)),
                 if (p >= 12) format_pct(part)),
      shiny::div(class = "ic-barre-communes", style = sprintf("width:%.1f%%", 100 - p),
                 title = sprintf("Communes : %s", ic_montant(montant_communes)),
                 if (100 - p >= 12) format_pct(100 - part))
    )
  )
}

#' Montant en M€, ou en k€ sous le million
#' @keywords internal
ic_montant <- function(x) {
  ifelse(abs(x) >= 1e6, format_meuros(x), paste0(format_nombre(x / 1e3, 0), " k€"))
}

ic_carte_integration <- function(col, epci, integ) {
  commune <- identical(col$strate, "Commune")
  titre <- "Intégration de l'intercommunalité"
  question <- "Ce que l'intercommunalité porte des dépenses du bloc communal."
  aide <- paste(
    "Part : dépenses réelles de l'intercommunalité rapportées à celles de l'intercommunalité et de ses communes membres,",
    "budgets principaux et annexes additionnés. Fonctionnement : débits moins crédits des comptes 6 ; les attributions de",
    "compensation et la dotation de solidarité, comptées en atténuation de recettes, n'y figurent pas. Pour ne rien compter",
    "deux fois, on retire à chacun les services remboursés et les fonds de concours qu'il verse à l'autre, ainsi que les",
    "subventions du budget principal à ses budgets annexes (services : comptes 62875, 62876, 70845, 70846, 70875, 70876 ;",
    "fonds de concours : 204141, 204151). Équipement : comptes 20, 21 et 23, subventions d'équipement comprises.")
  if (is.null(epci)) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ic-vide", "Cette commune n'appartient à aucune intercommunalité."),
                    NULL, image = FALSE))
  }
  if (is.null(integ)) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ic-vide", sprintf("Les comptes de %s ne sont pas disponibles pour cet exercice.", epci$nom)),
                    NULL, image = FALSE))
  }
  # Établissements publics territoriaux du Grand Paris : leurs communes sont
  # rattachées à la métropole, donc pas de total du bloc communal
  if (anyNA(integ$part[c("fonctionnement", "equipement")])) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ic-vide", sprintf(
                      "La part de %s dans les dépenses du territoire n'est pas disponible.", epci$nom)),
                    NULL, image = FALSE))
  }
  an <- integ$exercice
  dep <- integ$depenses
  nb <- format_nombre(integ$nb_communes)
  barres <- shiny::div(
    class = "ic-barres",
    shiny::div(class = "ic-legende",
               ic_acteur(epci$nom, "epci"),
               ic_acteur(sprintf("Ses %s communes", nb), "commune")),
    shiny::div(class = "ic-colonnes",
               ic_barre("Dépenses de fonctionnement", integ$part[["fonctionnement"]], dep$fonctionnement[1], dep$fonctionnement[2]),
               ic_barre("Dépenses d'équipement", integ$part[["equipement"]], dep$equipement[1], dep$equipement[2]))
  )
  lecture <- sprintf("En %s, %s porte %s des dépenses de fonctionnement et %s des dépenses d'équipement du bloc communal.",
                     an, epci$nom, format_pct(integ$part[["fonctionnement"]]), format_pct(integ$part[["equipement"]]))
  ac <- sum(integ$flux$montant[integ$flux$poste == "ac"])
  dt_carte(
    titre, question, aide, NULL,
    shiny::tagList(
      barres,
      if (integ$nb_communes_comptes < integ$nb_communes) shiny::tags$p(class = "ic-note", sprintf(
        "Comptes %s disponibles pour %s communes sur %s.", an, integ$nb_communes_comptes, integ$nb_communes))
    ),
    NULL,
    classe = "sf-carte--large",
    lecture = lecture,
    image = FALSE,
    dirfi = dirfi(
      analyse = c(lecture, if (ac > 0) sprintf(
        "Elle reverse %s d'attributions de compensation aux communes. Ce montant correspond à la fiscalité économique perçue à leur place, diminuée du coût des compétences transférées.",
        ic_montant(ac))),
      precautions = c(
        "Une part élevée signale une intercommunalité qui assure de nombreux services. Elle ne renseigne ni sur leur qualité ni sur leur coût.",
        "Les attributions de compensation sont figées à la date des transferts. Elles ne reflètent pas le coût actuel des compétences."),
      a_voir = list(rubrique = "recettes_depenses", libelle = "Recettes et dépenses")
    )
  )
}

# ---- Avertissement de la rubrique Comparer ----

#' Avertissement quand des communes comparées n'exercent pas les mêmes
#' compétences
#' @param sirens,noms communes comparées (la sélection d'abord) et leurs noms
#' @return NULL si toutes ont fait les mêmes choix
#' @keywords internal
ic_avertissement_comparaison <- function(sirens, noms, donnees = banatic_donnees(), max_lignes = 6) {
  e <- tryCatch(ecarts_competences(sirens, donnees), error = function(err) NULL)
  if (is.null(e) || nrow(e) == 0) return(NULL)
  liste <- function(s) {
    n <- noms[match(s, sirens)]
    if (length(n) <= 1) n else paste(paste(utils::head(n, -1), collapse = ", "), "et", utils::tail(n, 1))
  }
  lignes <- lapply(utils::head(seq_len(nrow(e)), max_lignes), function(i) shiny::tags$li(
    shiny::tags$strong(e$domaine[i]),
    paste0(" · confié, au moins en partie, à un groupement par ", liste(e$avec[[i]]),
           ", exercé par la commune à ", liste(e$sans[[i]]))))
  shiny::div(
    class = "cmp-competences",
    shiny::tags$p(class = "cmp-competences-titre", mbl_icon("users"),
                  "Ces communes n'exercent pas les mêmes compétences"),
    shiny::tags$p(class = "cmp-competences-texte",
                  "Une compétence confiée à l'intercommunalité ou à un syndicat sort du budget de la commune.",
                  " Les écarts ci-dessus s'expliquent en partie ainsi."),
    shiny::tags$ul(lignes),
    if (nrow(e) > max_lignes) shiny::tags$p(class = "cmp-competences-texte",
                                           sprintf("Et %s autres domaines.", nrow(e) - max_lignes)),
    shiny::tags$p(class = "cmp-competences-texte",
                  shiny::tags$a(href = "#", class = "dirfi-lien", `data-rubrique` = "intercommunalite",
                                "Voir qui fait quoi dans la rubrique Intercommunalité"))
  )
}

# ---- Notes de contexte des autres rubriques ----

#' Note sur l'intercommunalité, en bas d'une rubrique, sous les tuiles
#'
#' @param col collectivité (siren, nom, strate)
#' @param rubrique "recettes_depenses", "impots_locaux", "investissement" ou
#'   "dette"
#' @param an exercice affiché (investissement, dette)
#' @return NULL si sans objet ou si les données manquent
ic_note_contexte <- function(col, rubrique, an = NULL, donnees = banatic_donnees(),
                             reference = collectivites_reference, charger = montants_echantillon_bruts,
                             charger_balance = balance_dgfip) {
  if (is.null(col) || !col$strate %in% c("Commune", "Intercommunalité") || is.null(donnees$competences)) return(NULL)
  texte <- tryCatch(ic_texte_contexte(col, rubrique, an, donnees, reference(), charger, charger_balance),
                    error = function(e) NULL)
  if (is.null(texte) || !nzchar(texte)) return(NULL)
  shiny::div(
    class = "ic-note-contexte",
    mbl_icon("users"),
    shiny::span(texte, " ", shiny::tags$a(href = "#", class = "dirfi-lien", `data-rubrique` = "intercommunalite",
                                          "Voir la rubrique Intercommunalité"))
  )
}

#' Texte de la note (voir ic_note_contexte())
#' @keywords internal
ic_texte_contexte <- function(col, rubrique, an, donnees, ref, charger, charger_balance) {
  commune <- identical(col$strate, "Commune")
  ligne <- ref[ref$siren == col$siren, ]
  s_epci <- if (commune) ligne$siren_gfp[1] else col$siren
  if (is.na(s_epci) || !nzchar(s_epci)) return(NULL)
  e <- ref[ref$siren == s_epci, ]
  nom_epci <- if (nrow(e) > 0) e$nom[1] else "l'intercommunalité"
  g <- donnees$groupements[donnees$groupements$siren == s_epci, ]
  montant <- function(x) ic_montant(x)

  switch(
    rubrique,
    recettes_depenses = {
      if (!commune) return(paste(
        "Une partie des recettes de l'intercommunalité est reversée à ses communes (attributions de compensation,",
        "dotation de solidarité) et figure parmi ses dépenses de fonctionnement."))
      q <- qui_fait_quoi(col$siren, "Commune", donnees)
      d <- intersect(DOMAINES_BLOC, q$acteurs$domaine[q$acteurs$lien %in% c("epci", "syndicat")])
      if (length(d) == 0) return(NULL)
      d <- tolower(sub(" \\(GEMAPI\\)$", "", d))
      liste <- if (length(d) > 5) paste0(paste(utils::head(d, 5), collapse = " · "), "…") else paste(d, collapse = " · ")
      sprintf(paste("Une partie des services publics est assurée par %s ou par des syndicats (%s).",
                    "Leurs dépenses ne figurent pas, ou seulement en partie, dans le budget de la commune."),
              nom_epci, liste)
    },
    impots_locaux = {
      if (!commune || nrow(g) == 0) return(NULL)
      fisc <- switch(
        g$financement[1],
        FPU = sprintf(paste("Les entreprises paient la cotisation foncière des entreprises (CFE) à %s, qui en vote le taux",
                            "(fiscalité professionnelle unique). La commune reçoit en échange une attribution de compensation."), nom_epci),
        FISCADD = sprintf(paste("%s vote ses propres taux de taxes foncières et de CFE, qui s'ajoutent à ceux de la commune",
                                "(fiscalité additionnelle)."), nom_epci),
        NULL)
      q <- qui_fait_quoi(col$siren, "Commune", donnees)
      dechets <- unique(q$acteurs$siren[q$acteurs$domaine == "Déchets"])
      teom <- donnees$groupements[donnees$groupements$siren %in% dechets & isTRUE_vec(donnees$groupements$teom), ]
      t <- if (nrow(teom) > 0) sprintf("La taxe d'enlèvement des ordures ménagères est votée par %s.",
                                       paste(teom$nom, collapse = " et "))
      paste(c(fisc, t), collapse = " ")
    },
    investissement = {
      if (is.null(an)) return(NULL)
      b <- charger(col$siren, if (commune) "communes" else ligne$famille_dgfip[1], an,
                   section = "investissement", budgets = "tous")
      f <- flux_interco(b, if (commune) "commune" else "epci")
      cote <- if (commune) "commune" else "epci"
      fc <- f$poste %in% c("fonds_concours", "fonds_concours_inverse")
      recu <- sum(f$montant[fc & f$vers == cote])
      verse <- sum(f$montant[fc & f$vers != cote])
      if (recu + verse < 1000) return(NULL)
      autre <- if (commune) nom_epci else "ses communes"
      sujet <- if (commune) "la commune" else "l'intercommunalité"
      phrase <- if (recu >= 1000 && verse >= 1000) {
        sprintf("%s a reçu %s de fonds de concours de %s et %s en a versé %s", sujet, montant(recu), autre,
                if (commune) "lui" else "leur", montant(verse))
      } else if (recu >= 1000) {
        sprintf("%s a reçu %s de fonds de concours de %s", sujet, montant(recu), autre)
      } else sprintf("%s a versé %s de fonds de concours à %s", sujet, montant(verse), autre)
      sprintf("En %s, %s. Ces subventions d'équipement financent des projets d'intérêt commun.", an, phrase)
    },
    dette = {
      if (!commune || is.null(an) || nrow(e) == 0) return(NULL)
      bal <- charger_balance(s_epci, e$famille_dgfip[1], an)
      if (is.null(bal) || nrow(bal) == 0) return(NULL)
      enc <- indicateurs_vue_ensemble(bal)$encours_dette[1]
      if (is.na(enc) || enc <= 0) return(NULL)
      sprintf("La dette de %s s'y ajoute, %s fin %s (budget principal), soit %s par habitant de son territoire.",
              nom_epci, montant(enc), an, format_euros(enc / e$population[1]))
    },
    NULL
  )
}
