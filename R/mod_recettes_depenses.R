# Rubrique « Recettes & dépenses » du mode citoyen : le budget en mondrian,
# en agrégats de l'OFGL recalculés depuis la balance DGFiP (R/budget_arbre.R).
# Premier écran : fonctionnement | investissement (aires proportionnelles),
# chacun coupé en recettes | dépenses ; un clic zoome sur la zone choisie,
# qui prend toute la place, et ainsi de suite jusqu'au dernier agrégat. Commandes :
# exercice, unité, section, sens, axe (nature ou fonction), et un
# historique propre (retour / avance) à côté du mondrian.

#' Interface de la rubrique Recettes & dépenses
#' @param id identifiant du module
mod_recettes_depenses_ui <- function(id) {
  ns <- shiny::NS(id)
  # shiny-report-size : Shiny transmet la largeur du conteneur
  # (session$clientData), qui décide de la scène en hauteur sur smartphone
  shiny::div(class = "rd", shiny::uiOutput(ns("contenu"), class = "shiny-report-size"))
}

#' Logique de la rubrique Recettes & dépenses
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_balances,charger_balance_fonction,charger_publies,reference
#'   chargeurs de données et référentiel (remplaçables dans les tests)
#' @param profondeur niveaux de détail sous recettes / dépenses
mod_recettes_depenses_server <- function(id, collectivite_rv,
                                         charger_balances = balances_dgfip,
                                         charger_balance_fonction = balance_fonction_dgfip,
                                         charger_publies = agregats_publies_ofgl,
                                         reference = collectivites_reference,
                                         profondeur = PROFONDEUR_CITOYEN) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    annee <- shiny::reactiveVal(NULL)
    unite <- shiny::reactiveVal("M€")
    # Par fonction par défaut ; par nature si la balance par fonction manque
    axe <- shiny::reactiveVal(AXE_DEFAUT)
    aller_a <- shiny::reactiveVal(NULL)
    demandes_pro <- 0
    affichage <- shiny::reactiveVal("graphique")   # ou "tableau"
    # Écran étroit (smartphone) : scène en hauteur. Ne change qu'au passage
    # du seuil, pour ne pas redessiner la page à chaque redimensionnement.
    portrait <- shiny::reactiveVal(FALSE)
    shiny::observe({
      largeur <- session$clientData[[paste0("output_", ns("contenu"), "_width")]]
      v <- !is.null(largeur) && largeur > 0 && largeur < LARGEUR_PORTRAIT
      if (!identical(v, shiny::isolate(portrait()))) portrait(v)
    })
    # Historique des états visités et position courante
    historique <- shiny::reactiveVal(list(ETAT_BUDGET_CITOYEN))
    position <- shiny::reactiveVal(1)
    etat <- shiny::reactive(historique()[[position()]])

    aller_vers <- function(nouvel_etat) {
      if (is.null(nouvel_etat) || identical(nouvel_etat, etat())) return(invisible())
      if (length(nouvel_etat$chemin) >= profondeur) return(invisible())  # détail réservé au mode pro
      h <- historique()[seq_len(position())]
      historique(c(h, list(nouvel_etat)))
      position(length(h) + 1)
    }

    collectivite <- shiny::reactive({
      selection <- collectivite_rv()
      if (is.null(selection)) return(NULL)
      ref <- reference()
      ligne <- ref[ref$siren == selection$siren, ]
      c(selection, list(famille = ligne$famille_dgfip[1], population = ligne$population[1]))
    })
    profil <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      profil_ofgl(col$siren, col$famille, reference())
    })

    # Balances de tous les exercices publiés (cache commun avec la vue d'ensemble)
    balances <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      dependre_reessai()
      shiny::withProgress(message = "Chargement des comptes", detail = col$nom, value = 0.3, {
        tryCatch(charger_balances(col$siren, col$famille, annees_balances_dgfip(col$famille)),
                 error = function(e) NULL)
      })
    })

    # Exercices couverts par les formules de l'OFGL (2012 et après)
    exercices <- shiny::reactive({
      b <- balances()
      if (is.null(b)) return(integer())
      sort(unique(b$exercice[b$exercice >= PREMIER_EXERCICE_OFGL]))
    })

    shiny::observeEvent(balances(), {
      ex <- exercices()
      annee(if (length(ex) == 0) NULL else max(ex))
      historique(list(ETAT_BUDGET_CITOYEN))
      position(1)
    }, ignoreNULL = FALSE)

    arbre_nature <- shiny::reactive({
      b <- balances()
      shiny::req(b, annee())
      arbre_ofgl(b[b$exercice == annee(), ], profil(), "nature")
    })

    arbre_fonction <- shiny::reactive({
      col <- collectivite()
      shiny::req(col, annee(), axe() == "fonction")
      bf <- tryCatch(charger_balance_fonction(col$siren, annee()), error = function(e) NULL)
      if (is.null(bf) || nrow(bf) == 0) return(NULL)
      arbre_ofgl(bf, profil(), "fonction")
    })

    # Par fonction : seules les dépenses se ventilent par politique ; les
    # recettes restent par nature (impôts, dotations, services…), plus
    # parlantes qu'un grand bloc « ressources générales »
    arbre <- shiny::reactive({
      if (axe() == "fonction" && !is.null(arbre_fonction())) {
        arbre_mixte(arbre_nature(), arbre_fonction())
      } else arbre_nature()
    })

    # Contrôle : agrégats recalculés comparés aux montants publiés par l'OFGL
    publies <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      tryCatch(charger_publies(col$siren, profil()), error = function(e) NULL)
    })
    controle <- shiny::reactive({
      a <- arbre()
      shiny::req(a, annee())
      p <- publies()
      if (is.null(p)) return(NULL)
      controle_ofgl(attr(a, "totaux"), p, annee())
    })

    # Commandes ----------------------------------------------------------
    shiny::observeEvent(input$nav, {
      b <- balances()
      shiny::req(b, annee())
      cible <- annee() + input$nav
      if (cible %in% exercices()) annee(cible)
    })
    shiny::observeEvent(input$choix, {
      b <- balances()
      shiny::req(b)
      if (input$choix %in% exercices()) annee(as.integer(input$choix))
    })
    shiny::observeEvent(input$unite, {
      if (input$unite %in% names(UNITES_BUDGET)) unite(input$unite)
    })
    shiny::observeEvent(input$axe, {
      if (input$axe %in% c("nature", "fonction") && !identical(input$axe, axe())) {
        axe(input$axe)
        e <- etat()
        aller_vers(list(section = e$section, sens = e$sens, chemin = character()))
      }
    })
    # Renvoi d'un poste vers sa rubrique (Impôts locaux, Dette)
    shiny::observeEvent(input$renvoi, {
      rubriques <- vapply(RUBRIQUES_LIEES, `[[`, "", "rubrique")
      shiny::req(input$renvoi %in% rubriques)
      demandes_pro <<- demandes_pro + 1
      aller_a(list(rubrique = input$renvoi, jeton = demandes_pro))
    })
    shiny::observeEvent(input$affichage, {
      if (input$affichage %in% c("graphique", "tableau")) affichage(input$affichage)
    })
    shiny::observeEvent(input$section, {
      e <- etat()
      section <- if (input$section %in% names(SECTIONS_BUDGET)) input$section
      aller_vers(list(section = section, sens = e$sens, chemin = character()))
    })
    shiny::observeEvent(input$sens, {
      e <- etat()
      sens <- if (input$sens %in% names(SENS_BUDGET)) input$sens
      aller_vers(list(section = e$section, sens = sens, chemin = character()))
    })
    shiny::observeEvent(input$aller, {
      aller_vers(lire_cible_budget(input$aller))
    })
    shiny::observeEvent(input$histo, {
      cible <- position() + input$histo
      if (cible >= 1 && cible <= length(historique())) position(cible)
    })

    # Rendu --------------------------------------------------------------
    output$contenu <- shiny::renderUI({
      col <- collectivite()
      if (is.null(col)) {
        return(rd_message("Choisissez une collectivité dans la barre ci-dessus pour explorer son budget."))
      }
      b <- balances()
      if (is.null(b) || length(exercices()) == 0) {
        return(rd_message(texte_indisponible(sprintf("Les comptes de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      an <- annee()
      shiny::req(an)
      fonction_indisponible <- axe() == "fonction" && is.null(arbre_fonction())
      rd_page(arbre(), etat(), an, exercices(), col, unite(), axe(),
              fonction_indisponible, position() > 1, position() < length(historique()), ns,
              profondeur, affichage(), portrait(), controle())
    })

    list(aller_a = aller_a)
  })
}

# Rendu ----------------------------------------------------------------------

# Classement affiché à l'ouverture de la rubrique
AXE_DEFAUT <- "fonction"

# Premier exercice couvert par les formules publiées de l'OFGL
PREMIER_EXERCICE_OFGL <- 2012

# Scène en hauteur sous cette largeur (px) ; rapport largeur / hauteur
# correspondant (environ 340 px sur 560 px)
LARGEUR_PORTRAIT <- 560
ASPECT_PORTRAIT <- 0.6

rd_message <- function(texte) {
  shiny::div(class = "mbl-section-placeholder",
             shiny::tags$h2("Recettes & dépenses"),
             shiny::tags$p(class = "mbl-section-contexte", texte))
}

#' Interrupteur à plusieurs positions (boutons accolés)
#' @param options vecteur nommé valeur = libellé
#' @keywords internal
#' État initial du mode citoyen : la section de fonctionnement
ETAT_BUDGET_CITOYEN <- list(section = "fonctionnement", sens = NULL, chemin = character())

# Définition de chaque section (bulle « ? ») et avis de la Dirfi
EXPLICATIONS_SECTIONS <- list(
  fonctionnement = paste(
    "Le fonctionnement regroupe les dépenses courantes de chaque année (salaires, entretien, aides, intérêts de la dette)",
    "et les recettes qui les financent (impôts, dotations de l'État, services vendus)."),
  investissement = paste(
    "L'investissement regroupe les dépenses durables (écoles, voirie, équipements, subventions à d'autres projets)",
    "et leur financement par les subventions reçues, les emprunts et l'épargne dégagée par le fonctionnement.")
)
DIRFI_SECTIONS <- list(
  fonctionnement = function() dirfi(
    analyse = "L'épargne, ce qui reste des recettes une fois les dépenses courantes payées, sert à rembourser la dette et à investir.",
    precautions = "Les recettes et les dépenses retenues sont celles encaissées et payées dans l'année (compte réalisé), hors écritures d'ordre.",
    a_voir = voir("L'épargne et la santé financière", "sante_financiere")),
  investissement = function() dirfi(
    analyse = "L'investissement se finance par l'épargne du fonctionnement, les subventions reçues et l'emprunt.",
    precautions = "Les montants d'une année dépendent du rythme des chantiers. Une lecture sur plusieurs exercices est plus significative.",
    a_voir = list(voir("Comment l'investissement est financé", "investissement"), voir("La dette", "dette")))
)


rd_interrupteur <- function(ns, champ, options, valeur, libelle_groupe,
                            classe = "rd-interrupteur", desactives = character(), motif = NULL) {
  shiny::div(
    class = classe, role = "group", `aria-label` = libelle_groupe,
    lapply(names(options), function(v) {
      inactif <- v %in% desactives && !identical(v, valeur)
      shiny::tags$button(
        type = "button", class = if (identical(v, valeur)) "actif",
        `aria-pressed` = if (identical(v, valeur)) "true" else "false",
        disabled = if (inactif) NA, title = if (inactif) motif,
        onclick = ve_js(ns, champ, sprintf("'%s'", v)),
        options[[v]]
      )
    })
  )
}

rd_page <- function(arbre, etat, an, exercices, col, unite, axe, fonction_indisponible,
                    peut_reculer, peut_avancer, ns, profondeur = PROFONDEUR_CITOYEN,
                    affichage = "graphique", portrait = FALSE, controle = NULL) {
  base <- function(sens) total_budget(arbre, etat$section, sens)
  # Ensemble auquel se rapportent les parts (« des dépenses de fonctionnement »)
  attr(base, "portee") <- function(sens) {
    if (is.null(etat$section)) paste(tolower(SENS_BUDGET[[sens]]), "du budget")
    else tolower(libelle_section_sens(etat$section, sens))
  }
  # En hauteur sur smartphone (rapport de la scène, voir .rd-scene--portrait)
  scene <- if (portrait) {
    scene_budget(arbre, etat, aspect = ASPECT_PORTRAIT, profondeur = profondeur, vertical = TRUE)
  } else {
    scene_budget(arbre, etat, profondeur = profondeur)
  }

  # Barre de contexte (R/barre_contexte.R) : exercice en pastille ; section,
  # sens, présentation, vue et unités dans « Affichage » ; export en icône
  choix <- function(libelle, champ, options, valeur) {
    ligne_affichage(libelle, rd_interrupteur(ns, champ, options, valeur, libelle,
                                             classe = "mbl-segments rd-segments"))
  }
  entete <- entete_rubrique(
    col, "Recettes et dépenses", pastille_annee(ns, an, exercices),
    sprintf("%s · budget principal", col$strate),
    menu_affichage(
      choix("Montants", "sens", c(tous = "Recettes et dépenses", recettes = "Recettes", depenses = "Dépenses"),
            etat$sens %||% "tous"),
      choix("Dépenses", "axe", c(nature = "Par nature", fonction = "Par politique"), axe),
      choix("Vue", "affichage", c(graphique = "Graphique", tableau = "Tableau"), affichage),
      ligne_affichage("Unités", choix_unite(ns, unite, names(UNITES_BUDGET),
                                            c("€", "k€", "M€", "Mds€", "pour 1 000 €"))),
      actifs = sum(axe != AXE_DEFAUT, affichage != "graphique", unite != "M€")),
    feuille = feuille_annee(ns, an, exercices)
  )

  commandes <- shiny::div(
    class = "rd-commandes",
    if (fonction_indisponible) {
      petite <- identical(col$famille, "communes") && isTRUE(col$population < 3500)
      shiny::span(class = "rd-note", if (petite) {
        "La présentation par fonction n'est pas publiée pour les communes de moins de 3 500 habitants, d'où l'affichage par nature."
      } else {
        "La présentation par fonction n'est pas publiée pour cet exercice, d'où l'affichage par nature."
      })
    }
  )

  # Une section à la fois, choisie par une bascule bien visible
  section <- etat$section %||% "fonctionnement"
  bascule <- shiny::div(
    class = "rd-bascule-section",
    rd_interrupteur(ns, "section", c(fonctionnement = "Fonctionnement", investissement = "Investissement"),
                    section, "Partie du budget", classe = "mbl-segments mbl-segments--grand rd-segments rd-segments--section"),
    shiny::span(class = "rd-bascule-aides", comprendre(EXPLICATIONS_SECTIONS[[section]], DIRFI_SECTIONS[[section]](), zoom = FALSE))
  )
  fil <- fil_budget(arbre, etat, an)
  # Le fil part de la section : « Budget 2025 » (tout le budget) n'est plus proposé
  if (!is.null(etat$section)) fil <- fil[-1]
  navigation <- shiny::div(
    class = "rd-navigation",
    shiny::div(
      class = "mbl-historique",
      shiny::tags$button(class = "mbl-icon-btn", type = "button", disabled = if (!peut_reculer) NA,
                         onclick = ve_js(ns, "histo", "-1"),
                         title = "Retour à la vue précédente", `aria-label` = "Retour", mbl_icon("chevron-left")),
      shiny::tags$button(class = "mbl-icon-btn", type = "button", disabled = if (!peut_avancer) NA,
                         onclick = ve_js(ns, "histo", "1"),
                         title = "Vue suivante (annule le retour)", `aria-label` = "Avancer", mbl_icon("chevron-right"))
    ),
    shiny::tags$nav(
      class = "rd-fil", `aria-label` = "Fil d'Ariane",
      lapply(seq_along(fil), function(i) {
        f <- fil[[i]]
        shiny::tagList(
          if (i > 1) shiny::span(class = "rd-fil-sep", "›"),
          if (i < length(fil)) {
            shiny::tags$button(type = "button", class = "rd-fil-lien",
                               onclick = ve_js(ns, "aller", sprintf("'%s'", f$cible)), f$libelle)
          } else {
            shiny::span(class = "rd-fil-courant", f$libelle)
          }
        )
      })
    ),
    shiny::span(class = "rd-total", rd_total(arbre, etat, unite))
  )

  corps <- if (scene$vide) {
    shiny::div(class = "rd-scene rd-scene--vide", shiny::p("Aucun montant pour cette sélection."))
  } else if (affichage == "tableau") {
    rd_tableau(scene$elements, ns, unite, base)
  } else {
    shiny::div(class = paste("rd-scene", if (portrait) "rd-scene--portrait"),
               lapply(scene$elements, rd_element, ns = ns, unite = unite, base = base))
  }

  negatifs <- rd_negatifs(arbre, etat, unite)
  source <- pied_sources(rd_source(arbre, an, axe, fonction_indisponible, controle, affichage))

  shiny::tagList(entete, bascule, commandes, navigation, corps,
                 negatifs, ic_note_contexte(col, "recettes_depenses"), source)
}

#' Texte de provenance sous le mondrian : source, formules OFGL, contrôle
rd_source <- function(arbre, an, axe, fonction_indisponible, controle, affichage) {
  nomenclature <- attr(arbre, "nomenclature")
  formules <- if (!is.null(nomenclature)) {
    sprintf(" (formules OFGL %s, %s)", attr(arbre, "annee_formules"), sub("A$", "", nomenclature))
  } else ""
  verif <- rd_verification(controle)
  sprintf(paste(
    "Balance comptable DGFiP %s (budget principal, opérations réelles, réalisé)%s ;",
    "agrégats de l'OFGL recalculés compte par compte%s%s. %s"),
    an, if (axe == "fonction" && !fonction_indisponible) ", dépenses par politique (présentation croisée nature × fonction), recettes par nature" else "",
    formules, verif,
    if (affichage == "tableau") "Cliquez sur une ligne pour le détail."
    else "Survolez une zone pour son détail (formule de l'agrégat) ; cliquez pour zoomer.")
}

#' Résultat du contrôle avec les montants publiés par l'OFGL (texte)
rd_verification <- function(controle) {
  if (is.null(controle)) return("")
  c <- controle[!is.na(controle$publie), ]
  if (nrow(c) == 0) return(" — montants OFGL non encore publiés pour cet exercice")
  ecart <- max(abs(c$ecart))
  if (ecart < 1) return(" — identiques au centime aux montants publiés par l'OFGL")
  sprintf(" — écart maximal de %s avec les montants publiés par l'OFGL", format_euros(ecart))
}

#' Montants négatifs du nœud affiché, hors du mondrian (une aire ne peut
#' pas être négative) : signalés sous la scène
rd_negatifs <- function(arbre, etat, unite) {
  if (is.null(etat$section) || is.null(etat$sens)) return(NULL)
  e <- enfants_budget(arbre, etat$section, etat$sens, etat$chemin, positifs = FALSE)
  e <- e[e$montant < 0, , drop = FALSE]
  if (nrow(e) == 0) return(NULL)
  base <- total_budget(arbre, etat$section, etat$sens)
  shiny::tags$p(
    class = "rd-negatifs",
    "Montants négatifs, absents du graphique, ",
    paste(sprintf("%s (%s)", e$libelle, formater_valeur(e$montant, base, unite)), collapse = " ; "),
    "."
  )
}

#' Total affiché à droite du fil d'Ariane
rd_total <- function(arbre, etat, unite) {
  if (is.null(etat$sens)) {
    r <- total_budget(arbre, etat$section, "recettes")
    d <- total_budget(arbre, etat$section, "depenses")
    return(sprintf("Recettes %s · Dépenses %s",
                   formater_valeur(r, r, if (unite == "pour1000") "M€" else unite),
                   formater_valeur(d, d, if (unite == "pour1000") "M€" else unite)))
  }
  total <- total_budget(arbre, etat$section, etat$sens)
  if (length(etat$chemin) > 0) {
    noeud <- enfants_budget(arbre, etat$section, etat$sens, utils::head(etat$chemin, -1))
    total <- noeud$montant[noeud$id == utils::tail(etat$chemin, 1)][1]
  }
  paste("Total", formater_valeur(total, total_budget(arbre, etat$section, etat$sens), unite))
}

#' Style de position (en %) d'un élément
rd_position <- function(e) {
  sprintf("left:%.3f%%;top:%.3f%%;width:%.3f%%;height:%.3f%%;", e$x, e$y, e$l, e$h)
}

#' Texte d'info-bulle d'un élément
rd_info <- function(e, unite, base) {
  titre <- if (e$type == "cadre") e$titre else if (is.null(e$section) || is.null(e$sens)) e$libelle else {
    zone <- libelle_section_sens(e$section, e$sens)
    if (e$libelle %in% SENS_BUDGET) zone else paste0(e$libelle, " — ", zone)
  }
  if (e$type == "cadre" && is.null(e$sens)) {
    return(titre)
  }
  part <- base(e$sens)
  texte <- sprintf("%s\n%s · %s", titre, formater_valeur(e$montant, part, unite),
                   if (part > 0) paste0(format_pct(100 * e$montant / part), " des ", attr(base, "portee")(e$sens)) else "")
  # Traçabilité : code et libellé officiels de la nomenclature
  if (!is.null(e$officiel)) texte <- paste0(texte, "\n", e$officiel)
  texte
}

#' Cadre ou tuile de la scène (rendu récursif des cadres)
rd_element <- function(e, ns, unite, base) {
  clic <- if (!is.null(e$cible)) {
    sprintf("event.stopPropagation(); rdZoom(this, '%s', '%s')", ns("aller"), e$cible)
  }
  if (e$type == "cadre") {
    montant <- if (!is.null(e$sens)) {
      formater_valeur(e$montant, base(e$sens), unite)
    } else {
      formater_valeur(e$montant, e$montant, if (unite == "pour1000") "M€" else unite)
    }
    return(shiny::div(
      class = paste("rd-cadre", if (!is.null(e$sens)) paste0("rd-cadre--", e$sens)),
      style = rd_position(e), onclick = clic, `data-info` = rd_info(e, unite, base),
      role = "button", tabindex = "0",
      shiny::div(class = "rd-cadre-titre", shiny::span(e$titre), shiny::span(class = "rd-cadre-montant", montant)),
      shiny::div(class = "rd-cadre-corps", lapply(e$enfants, rd_element, ns = ns, unite = unite, base = base))
    ))
  }
  shiny::div(
    class = paste("rd-tuile", if (e$petite) "rd-tuile--petite", if (e$minuscule) "rd-tuile--minuscule",
                  if (is.null(e$cible)) "rd-tuile--feuille"),
    style = paste0(rd_position(e), sprintf("background:%s;color:%s;", e$fond, e$texte)),
    onclick = clic, `data-info` = rd_info(e, unite, base),
    role = if (!is.null(e$cible)) "button", tabindex = if (!is.null(e$cible)) "0",
    rd_apercu(e$apercu),
    if (!is.null(e$icone)) shiny::span(class = "rd-tuile-icone", `aria-hidden` = "true", mbl_icon(e$icone)),
    if (!is.null(e$lien)) rd_renvoi(e$lien, ns),
    shiny::span(class = "rd-tuile-libelle", e$libelle),
    shiny::span(class = "rd-tuile-montant", formater_valeur(e$montant, base(e$sens), unite))
  )
}

#' Filigrane du niveau suivant dans une tuile (décoratif : invite au clic)
rd_apercu <- function(apercu) {
  if (is.null(apercu) || nrow(apercu) == 0) return(NULL)
  shiny::div(
    class = "rd-apercu", `aria-hidden` = "true",
    lapply(seq_len(nrow(apercu)), function(k) {
      shiny::span(style = sprintf("left:%.2f%%;top:%.2f%%;width:calc(%.2f%% - 3px);height:calc(%.2f%% - 3px);",
                                  apercu$x[k], apercu$y[k], apercu$l[k], apercu$h[k]),
                  if (!is.null(apercu$libelle) && !is.na(apercu$libelle[k])) {
                    shiny::span(class = "rd-apercu-libelle", apercu$libelle[k])
                  })
    })
  )
}

# Tableau ---------------------------------------------------------------------

#' Tableau de la scène : mêmes éléments et même granularité que le
#' mondrian ; chaque cadre devient une ligne de groupe suivie de ses postes,
#' et un clic sur une ligne zoome comme sur la tuile correspondante.
rd_tableau <- function(elements, ns, unite, base) {
  ligne <- function(e, groupe = FALSE) {
    part <- if (!is.null(e$sens)) {
      b <- base(e$sens)
      if (b > 0) 100 * e$montant / b
    }
    clic <- if (!is.null(e$cible)) ve_js(ns, "aller", sprintf("'%s'", e$cible))
    montant <- if (is.null(e$sens)) {
      formater_valeur(e$montant, e$montant, if (unite == "pour1000") "M€" else unite)
    } else {
      formater_valeur(e$montant, base(e$sens), unite)
    }
    shiny::tags$tr(
      class = paste(if (groupe) "rd-ligne-groupe", if (!is.null(e$sens)) paste0("rd-ligne--", e$sens),
                    if (!is.null(clic)) "rd-ligne--active"),
      onclick = clic, tabindex = if (!is.null(clic)) "0",
      onkeydown = if (!is.null(clic)) sprintf("if (event.key === 'Enter') { %s }", clic),
      shiny::tags$td(
        class = "rd-col-poste",
        shiny::div(
          class = "rd-poste",
          if (!is.null(e$icone)) shiny::span(class = "rd-ligne-icone", `aria-hidden` = "true", mbl_icon(e$icone)),
          shiny::span(title = e$officiel, if (groupe) e$titre else e$libelle),
          if (!is.null(e$lien)) rd_renvoi(e$lien, ns)
        )
      ),
      shiny::tags$td(class = "rd-col-montant", montant),
      shiny::tags$td(
        class = "rd-col-part",
        if (!is.null(part)) shiny::div(
          class = "rd-part",
          shiny::span(class = "rd-part-barre", shiny::span(style = sprintf("width:%.1f%%", min(100, part)))),
          shiny::span(format_pct(part))
        )
      ),
      shiny::tags$td(class = "rd-col-zoom", if (!is.null(clic)) "›")
    )
  }
  lignes <- lapply(elements, function(e) {
    if (e$type == "cadre") shiny::tagList(ligne(e, groupe = TRUE), lapply(e$enfants, ligne)) else ligne(e)
  })
  shiny::div(
    class = "rd-tableau-cadre",
    shiny::tags$table(
      class = "rd-tableau",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th("Poste"), shiny::tags$th(class = "rd-col-montant", "Montant"),
        shiny::tags$th(class = "rd-col-part", "Part"), shiny::tags$th()
      )),
      shiny::tags$tbody(lignes)
    )
  )
}

#' Bouton de renvoi d'un poste vers sa rubrique (« Impôts locaux → »), avec
#' info-bulle noire au survol (attribut data-info) ; le clic n'ouvre pas le
#' zoom de la tuile ou de la ligne qui le porte.
rd_renvoi <- function(lien, ns) {
  shiny::tags$button(
    type = "button", class = "rd-renvoi", `data-info` = lien$bulle,
    `aria-label` = lien$bulle,
    onclick = paste0("event.stopPropagation(); ", ve_js(ns, "renvoi", sprintf("'%s'", lien$rubrique))),
    onkeydown = "event.stopPropagation()",
    paste(lien$titre, "→")
  )
}
