# Mise en page commune aux modes (citoyen, exploration) : topbar,
# bascule de mode, menu dépliable, barre de sélection de collectivité
# (optionnelle), grille de rubriques. Les modules de chaque mode ne portent
# que leurs rubriques propres et appellent ce module pour le reste.
#
# Contrat d'une rubrique (élément des listes mod_<mode>_rubriques()) :
#   list(
#     id = "dette",                    # identifiant [a-z_], unique dans le mode
#     icone = "trending-down",         # nom accepté par mbl_icon()
#     titre = "Dette", description = "…",
#     module = list(                   # facultatif : à défaut, rubrique « à venir »
#       ui = function(id) …,
#       server = function(id, collectivite_rv) …  # collectivite_rv : reactiveVal
#     )                                           # partagé, ou NULL (mode sans barre)
#   )
# Le serveur d'une rubrique peut renvoyer list(aller_a = reactiveVal) :
# chaque list(rubrique = <id>, jeton = <n°>) ouvre cette rubrique du mode ;
# list(mode = <id>, rubrique = <id>, jeton) ouvre une rubrique d'un autre mode.

#' Modes de l'application, dans l'ordre d'affichage de la bascule
#'
#' L'id de chaque mode est aussi l'id de son module Shiny et le suffixe de
#' sa classe CSS (mbl-page--<id>, qui fixe la couleur d'accent).
#' libelle : bascule de mode ; titre : accueil global et sections du menu ;
#' rubriques : fonction renvoyant les rubriques du mode (pour le menu commun).
mbl_modes <- function() {
  list(
    list(id = "citoyen", libelle = "Citoyen·ne", titre = "Citoyen·ne",
         icone = "compass", rubriques = mod_citoyen_rubriques),
    list(id = "exploration", libelle = "Exploration", titre = "Explorateur·ice",
         icone = "map",
         rubriques = function() rubriques_publiees("exploration", mod_exploration_rubriques()))
  )
}

#' Modes ouverts au public ; les autres sont annoncés « bientôt » sur
#' l'accueil et dans le menu. Exploration fermée pour la livraison de la
#' version citoyenne (21 décembre 2026), code conservé pour une prochaine
#' version.
MODES_OUVERTS <- c("citoyen")

#' Rubriques publiées par mode (version bêta) : pour le mode
#' exploration, seules les rubriques abouties ; un mode absent de la liste
#' publie toutes ses rubriques. Les autres restent dans le code.
RUBRIQUES_OUVERTES <- list(
  exploration = c("echantillon_dynamique", "echantillon_dynamique_fonction",
                  "echantillon_investissement", "echantillon_investissement_fonction", "comparer_sante")
)

#' Rubriques d'un mode effectivement publiées
#' @param mode id du mode
#' @param rubriques liste complète des rubriques du mode
rubriques_publiees <- function(mode, rubriques) {
  ids <- RUBRIQUES_OUVERTES[[mode]]
  if (is.null(ids)) return(rubriques)
  Filter(function(r) r$id %in% ids, rubriques)
}

#' Liens voir() dont la rubrique est publiée dans le mode (les autres, et
#' les NULL, sont retirés)
#' @param mode id du mode des rubriques visées
#' @param liens liste de voir()
liens_publies <- function(mode, liens) {
  m <- Filter(function(x) identical(x$id, mode), mbl_modes())
  ids <- if (length(m) == 0) character() else vapply(m[[1]]$rubriques(), `[[`, "", "id")
  Filter(function(l) !is.null(l) && l$rubrique %in% ids, liens)
}

#' Identifiant du lien de menu vers une rubrique d'un autre mode
#' @keywords internal
id_lien_autre_mode <- function(mode, rubrique) {
  paste0("autre__", mode, "__", rubrique)
}

#' Interface commune d'un mode
#'
#' @param id identifiant du module, qui doit être l'un des ids de
#'   mbl_modes() (sert aussi de suffixe aux ids DOM du menu latéral, pour
#'   qu'il n'entre pas en collision avec celui des autres modes, tous
#'   restant montés simultanément dans le DOM)
#' @param rubriques liste des rubriques du mode (voir mod_citoyen_rubriques)
#' @param libelle_accueil_mode libellé du bouton de retour à l'accueil du mode
#' @param avec_selecteur afficher la barre de sélection de collectivité
#' @param recherche_d_abord accueil du mode sans collectivité choisie : une
#'   grande question au-dessus de la barre de recherche, des exemples, et les
#'   tuiles des rubriques seulement une fois la collectivité choisie
mod_mode_ui <- function(id, rubriques, libelle_accueil_mode, avec_selecteur = TRUE,
                        recherche_d_abord = FALSE) {
  ns <- shiny::NS(id)
  modes <- mbl_modes()
  mode_actuel <- Filter(function(m) identical(m$id, id), modes)[[1]]

  # Pas de bascule de mode dans la barre : le menu latéral liste les
  # rubriques de chaque mode et permet d'en changer.

  shiny::tagList(
    shiny::div(id = paste0("mbl-backdrop-", id), class = "mbl-backdrop", `data-mode` = id),
    shiny::tags$nav(
      id = paste0("mbl-sidebar-", id), class = "mbl-sidebar", `data-mode` = id,
      shiny::div(class = "mbl-sidebar-header", "Menu"),
      # Une section par mode, dans l'ordre de la bascule : les rubriques du
      # mode courant (menu_<rubrique>) et celles des autres modes
      # (autre__<mode>__<rubrique>, qui basculent de mode).
      lapply(modes, function(m) {
        courant <- identical(m$id, id)
        ferme <- !courant && !m$id %in% MODES_OUVERTS
        rubriques_m <- if (courant) rubriques else if (ferme) list() else m$rubriques()
        shiny::div(
          class = paste0("mbl-nav-section mbl-nav-section--", m$id,
                         if (courant) " mbl-nav-section--courant"),
          shiny::div(
            class = "mbl-nav-section-titre",
            mbl_icon(m$icone), shiny::span(m$titre),
            if (courant) shiny::span(class = "mbl-nav-section-ici", "vous êtes ici"),
            if (ferme) shiny::span(class = "mbl-nav-section-ici", "bientôt")
          ),
          lapply(rubriques_m, function(r) {
            shiny::actionLink(
              inputId = ns(if (courant) paste0("menu_", r$id) else id_lien_autre_mode(m$id, r$id)),
              label = shiny::tagList(
                shiny::div(class = "mbl-navlink-icon", mbl_icon(r$icone)),
                r$titre
              ),
              class = "mbl-navlink"
            )
          })
        )
      }),
      shiny::div(class = "mbl-nav-section mbl-nav-section--infos", liens_information("mbl-navlink"))
    ),
    shiny::div(
      class = paste0("mbl-page mbl-page--", id),
      shiny::div(
        class = "mbl-topbar-wrap",
        shiny::div(
          class = "mbl-topbar",
          shiny::div(
            class = "mbl-topbar-left",
            shiny::tags$button(
              class = "mbl-icon-btn mbl-menu-toggle", `data-mode` = id,
              type = "button", `aria-label` = "Ouvrir le menu",
              mbl_icon("menu")
            ),
            # Page précédente / suivante : historique du navigateur
            # (voir R/navigation.R)
            shiny::div(
              class = "mbl-historique",
              shiny::tags$button(
                class = "mbl-icon-btn", type = "button", onclick = "history.back()",
                title = "Page précédente", `aria-label` = "Page précédente",
                mbl_icon("chevron-left")
              ),
              shiny::tags$button(
                class = "mbl-icon-btn", type = "button", onclick = "history.forward()",
                title = "Page suivante (annule le retour)", `aria-label` = "Page suivante",
                mbl_icon("chevron-right")
              )
            ),
            shiny::div(class = "mbl-topbar-divider"),
            shiny::actionButton(
              ns("btn_accueil_globale"),
              label = shiny::tagList(mbl_icon("home"), shiny::span(class = "mbl-topbar-libelle", "Accueil")),
              class = "mbl-topbar-btn", title = "Accueil", `aria-label` = "Accueil"
            ),
            shiny::actionButton(
              ns("btn_accueil_mode"),
              label = shiny::tagList(mbl_icon(mode_actuel$icone),
                                     shiny::span(class = "mbl-topbar-libelle", libelle_accueil_mode)),
              class = "mbl-topbar-btn", title = libelle_accueil_mode, `aria-label` = libelle_accueil_mode
            ),
            # Smartphone : titre d'une ligne affiché quand l'en-tête se
            # réduit au défilement (rempli par www/mode.js)
            shiny::tags$button(
              type = "button", class = "mbl-topbar-compact",
              title = "Revenir en haut de la page", onclick = "window.scrollTo({top: 0, behavior: 'smooth'})"
            )
          )
        ),
        if (avec_selecteur && recherche_d_abord) {
          shiny::conditionalPanel(
            "output.rubrique == 'accueil' && !output.selection_faite", ns = ns,
            class = "mbl-recherche-hero",
            shiny::tags$h1("Quelle collectivité voulez-vous découvrir ?"),
            shiny::tags$p("Tapez le nom d'une commune, d'une intercommunalité, d'un département ou d'une région.")
          )
        },
        if (avec_selecteur) {
          shiny::div(
            class = "mbl-selecteur-bar",
            mod_selecteur_collectivite_ui(ns("selecteur"))
          )
        }
      ),
      # Toutes les rubriques sont montées une fois pour toutes ; seul leur
      # affichage bascule. Chacune garde ainsi son état (filtres, exercice
      # choisi…) quand on la quitte puis qu'on y revient. Les sorties d'une
      # rubrique masquée ne sont pas recalculées (comportement par défaut de
      # Shiny pour les sorties cachées).
      shiny::div(
        class = "mbl-body",
        if (avec_selecteur && recherche_d_abord) {
          shiny::conditionalPanel(
            "output.rubrique == 'accueil' && !output.selection_faite", ns = ns,
            class = "mbl-exemples",
            shiny::div(class = "mbl-exemples-titre", "Par exemple"),
            # Tirés au hasard à chaque session (et à la demande) : voir tirer_exemples()
            shiny::uiOutput(ns("exemples"), class = "mbl-exemples-liste"),
            # Collectivités du lieu où se trouve l'utilisateur (sur demande) :
            # géolocalisation du navigateur, puis commune par geo.api.gouv.fr
            # (www/mode.js) ; seul le code INSEE remonte au serveur
            shiny::div(
              class = "mbl-autour",
              shiny::tags$button(
                type = "button", class = "mbl-autour-bouton", `data-autour` = ns(""),
                title = "Votre position est demandée par le navigateur et transmise à geo.api.gouv.fr (API de l'État) pour trouver votre commune ; elle n'est ni envoyée à Mon budget local ni conservée.",
                mbl_icon("locate"), "Les collectivités autour de moi"),
              shiny::uiOutput(ns("autour"), class = "mbl-exemples-liste mbl-autour-liste")
            )
          )
        },
        shiny::conditionalPanel(
          if (recherche_d_abord) "output.rubrique == 'accueil' && output.selection_faite"
          else "output.rubrique == 'accueil'", ns = ns,
          shiny::div(
            class = "tiles-row",
            lapply(rubriques, function(r) {
              shiny::actionLink(
                inputId = ns(paste0("tuile_", r$id)),
                label = shiny::tagList(
                  shiny::div(class = "tile-icon", mbl_icon(r$icone)),
                  shiny::tags$h2(r$titre),
                  shiny::tags$p(r$description)
                ),
                class = "tile-card tile-card--section"
              )
            })
          )
        ),
        lapply(rubriques, function(r) {
          shiny::conditionalPanel(
            sprintf("output.rubrique == '%s'", r$id), ns = ns,
            module_de_rubrique(r)$ui(ns(paste0("rubrique_", r$id)))
          )
        })
      )
    )
  )
}

#' Module d'une rubrique : le sien, ou le module « à venir » par défaut
#' @keywords internal
module_de_rubrique <- function(rubrique) {
  rubrique$module %||% module_rubrique_a_venir(rubrique)
}

#' Logique commune d'un mode
#'
#' @param id identifiant du module (un des ids de mbl_modes())
#' @param rubriques liste des rubriques du mode
#' @param collectivite_rv reactiveVal partagé portant la collectivité
#'   sélectionnée (défini dans app.R, pour persister entre pages et modes)
#' @param avec_selecteur le mode affiche-t-il la barre de sélection
#' @return une liste :
#'   - retour_accueil_globale : reactiveVal incrémenté à la demande de retour
#'     à l'accueil global
#'   - changer_mode : reactiveVal list(mode = <id cible>, rubrique = <id ou
#'     NULL>, jeton = <n° de demande>) à chaque demande de bascule (bascule
#'     ou lien du menu vers un autre mode) ; le jeton garantit que deux
#'     demandes identiques successives sont bien vues comme deux changements
#'   - ouvrir_rubrique : function(rubrique) affichant une rubrique du mode
#'   - rubrique : reactive, rubrique affichée ("accueil" = tuiles du mode)
mod_mode_server <- function(id, rubriques, collectivite_rv, avec_selecteur = TRUE,
                            reference = collectivites_reference) {
  shiny::moduleServer(id, function(input, output, session) {
    if (avec_selecteur) {
      mod_selecteur_collectivite_server("selecteur", collectivite_rv)
    }

    rubrique_active <- shiny::reactiveVal("accueil")
    retour_accueil_globale <- shiny::reactiveVal(0)
    changer_mode <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_accueil_globale, {
      retour_accueil_globale(retour_accueil_globale() + 1)
    })

    demandes <- 0
    demander_mode <- function(mode, rubrique = NULL) {
      demandes <<- demandes + 1
      changer_mode(list(mode = mode, rubrique = rubrique, jeton = demandes))
    }
    autres_modes <- Filter(function(m) !identical(m$id, id), mbl_modes())
    lapply(autres_modes, function(m) {
      shiny::observeEvent(input[[paste0("vers_", m$id)]], {
        demander_mode(m$id)
      }, ignoreInit = TRUE)
      lapply(m$rubriques(), function(r) {
        shiny::observeEvent(input[[id_lien_autre_mode(m$id, r$id)]], {
          demander_mode(m$id, r$id)
        }, ignoreInit = TRUE)
      })
    })

    shiny::observeEvent(input$btn_accueil_mode, {
      rubrique_active("accueil")
    })

    # Rubriques sans objet pour la collectivité choisie (champ sans_objet :
    # strates exclues) : menu et tuile désactivés (www/mode.js), ouverture
    # refusée
    sans_objet <- shiny::reactive({
      if (!avec_selecteur) return(character())
      strate <- collectivite_rv()$strate
      ids <- vapply(Filter(function(r) isTRUE(strate %in% r$sans_objet), rubriques), `[[`, "", "id")
      unname(ids)
    })
    ouvrir <- function(rubrique) {
      if (!rubrique %in% shiny::isolate(sans_objet())) rubrique_active(rubrique)
    }
    shiny::observe({
      session$sendCustomMessage("mbl-rubriques-sans-objet", list(
        prefixe = session$ns(""),
        toutes = I(vapply(Filter(function(r) length(r$sans_objet) > 0, rubriques), `[[`, "", "id")),
        ids = I(sans_objet())))
    })
    shiny::observeEvent(sans_objet(), {
      if (rubrique_active() %in% sans_objet()) rubrique_active("accueil")
    })

    lapply(rubriques, function(r) {
      shiny::observeEvent(input[[paste0("menu_", r$id)]], {
        ouvrir(r$id)
      }, ignoreInit = TRUE)
      shiny::observeEvent(input[[paste0("tuile_", r$id)]], {
        ouvrir(r$id)
      }, ignoreInit = TRUE)
    })

    output$rubrique <- shiny::renderText(rubrique_active())
    shiny::outputOptions(output, "rubrique", suspendWhenHidden = FALSE)

    if (avec_selecteur) {
      # Chaîne vide (fausse pour les conditionalPanel) tant que rien n'est choisi
      output$selection_faite <- shiny::renderText(if (is.null(collectivite_rv())) "" else "oui")
      shiny::outputOptions(output, "selection_faite", suspendWhenHidden = FALSE)
      # Exemples de l'accueil « recherche d'abord » : un tirage par session,
      # renouvelé par le bouton ↻
      exemples <- shiny::reactive({
        input$exemples_autres
        tirer_exemples(reference())
      })
      output$exemples <- shiny::renderUI({
        ns <- session$ns
        ref_ex <- reference()
        ex <- exemples()
        shiny::tagList(
          lapply(seq_len(nrow(ex)), function(i) shiny::tags$button(
            type = "button", class = "mbl-exemple", `data-siren` = ex$siren[i],
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("exemple"), ex$siren[i]),
            shiny::span(class = "mbl-exemple-nom", nom_avec_complement(ex$nom[i], ref_ex$complement[match(ex$siren[i], ref_ex$siren)])),
            shiny::span(class = "mbl-exemple-type", ex$type[i]))),
          shiny::tags$button(
            type = "button", class = "mbl-exemple mbl-exemples-autres",
            title = "Tirer d'autres exemples", `aria-label` = "Tirer d'autres exemples",
            onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("exemples_autres")),
            mbl_icon("reset"))
        )
      })
      # Collectivités autour de l'utilisateur (code INSEE envoyé par www/mode.js)
      autour <- shiny::reactiveVal(NULL)
      shiny::observeEvent(input$autour_insee, autour(list(code = as.character(input$autour_insee$code))))
      shiny::observeEvent(input$autour_erreur, autour(list(erreur = as.character(input$autour_erreur$message))))
      output$autour <- shiny::renderUI({
        a <- autour()
        shiny::req(a)
        ns <- session$ns
        if (!is.null(a$erreur)) return(shiny::span(class = "mbl-autour-message", a$erreur))
        ref_ex <- reference()
        ex <- collectivites_autour(ref_ex, a$code)
        if (nrow(ex) == 0) return(shiny::span(class = "mbl-autour-message",
                                               "Votre commune n'a pas été trouvée dans le référentiel."))
        shiny::tagList(lapply(seq_len(nrow(ex)), function(i) shiny::tags$button(
          type = "button", class = "mbl-exemple", `data-siren` = ex$siren[i],
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("exemple"), ex$siren[i]),
          shiny::span(class = "mbl-exemple-nom", nom_avec_complement(ex$nom[i], ref_ex$complement[match(ex$siren[i], ref_ex$siren)])),
          shiny::span(class = "mbl-exemple-type", ex$type[i]))))
      })
      shiny::observeEvent(input$exemple, {
        ref <- reference()
        ligne <- ref[ref$siren == input$exemple, , drop = FALSE]
        shiny::req(nrow(ligne) >= 1)
        collectivite_rv(list(siren = ligne$siren[1], nom = ligne$nom[1], strate = ligne$strate[1]))
      })
    }

    # Chaque module de rubrique est instancié une seule fois, à l'ouverture
    # de la session ; les modes sans barre de sélection lui passent NULL.
    # Chargement à la demande : une rubrique ne voit la collectivité choisie
    # qu'une fois ouverte (collectivite_a_la_demande) ; les rubriques jamais
    # ouvertes, et les modes jamais visités, ne calculent donc rien.
    lapply(rubriques, function(r) {
      retour <- module_de_rubrique(r)$server(
        paste0("rubrique_", r$id),
        if (avec_selecteur) collectivite_a_la_demande(collectivite_rv, rubrique_active, r$id) else NULL
      )
      if (is.list(retour) && is.function(retour$aller_a)) {
        shiny::observeEvent(retour$aller_a(), {
          demande <- retour$aller_a()
          if (!is.null(demande$mode) && !identical(demande$mode, id)) {
            demander_mode(demande$mode, demande$rubrique)
          } else {
            ouvrir(demande$rubrique)
          }
        })
      }
    })

    list(
      retour_accueil_globale = retour_accueil_globale,
      changer_mode = changer_mode,
      ouvrir_rubrique = ouvrir,
      rubrique = shiny::reactive(rubrique_active())
    )
  })
}

#' Collectivité vue par une rubrique : suit la sélection seulement quand la
#' rubrique est affichée
#'
#' Renvoie une fonction qui se lit comme un reactiveVal (sans argument :
#' collectivité connue de la rubrique) ; appelée avec une valeur, elle écrit
#' dans la sélection partagée.
#' @keywords internal
collectivite_a_la_demande <- function(collectivite_rv, rubrique_active, id_rubrique) {
  vue <- shiny::reactiveVal(NULL)
  shiny::observe({
    if (identical(rubrique_active(), id_rubrique)) {
      v <- collectivite_rv()
      if (!identical(v, shiny::isolate(vue()))) vue(v)
    }
  })
  function(valeur) {
    if (missing(valeur)) vue() else collectivite_rv(valeur)
  }
}

#' Catégories d'exemples de l'accueil « recherche d'abord » : strate du
#' référentiel, bornes de population [min, max), libellé affiché
CATEGORIES_EXEMPLES <- list(
  list(strate = "Commune", min = 100000, max = Inf, type = "commune de plus de 100 000 hab."),
  list(strate = "Commune", min = 0, max = 100000, type = "commune de moins de 100 000 hab."),
  list(strate = "Intercommunalité", min = 0, max = Inf, type = "intercommunalité"),
  list(strate = "Département", min = 0, max = Inf, type = "département"),
  list(strate = "Région", min = 0, max = Inf, type = "région")
)

#' Collectivités dont relève une commune : la commune, son établissement
#' public territorial (Grand Paris), son intercommunalité, son département
#' et sa région (sans doublon : Paris, Métropole de Lyon, collectivités
#' uniques)
#' @param ref référentiel (siren, nom, strate, code_insee, siren_gfp,
#'   siren_ept, siren_dep, siren_reg)
#' @param insee code INSEE de la commune
#' @return data.frame(siren, nom, strate, type)
collectivites_autour <- function(ref, insee) {
  vide <- data.frame(siren = character(), nom = character(), strate = character(), type = character())
  i <- which(ref$strate == "Commune" & ref$code_insee == insee)
  if (length(i) == 0) return(vide)
  c1 <- ref[i[1], ]
  champ <- function(n) if (n %in% names(c1)) as.character(c1[[n]]) else NA_character_
  sirens <- c(c1$siren, champ("siren_ept"), champ("siren_gfp"), champ("siren_dep"), champ("siren_reg"))
  types <- c("votre commune", "votre territoire", "votre intercommunalité", "votre département", "votre région")
  garde <- !is.na(sirens) & !duplicated(sirens)
  sirens <- sirens[garde]; types <- types[garde]
  j <- match(sirens, ref$siren)
  ok <- !is.na(j)
  if (!any(ok)) return(vide)
  data.frame(siren = sirens[ok], nom = ref$nom[j[ok]], strate = ref$strate[j[ok]], type = types[ok],
             stringsAsFactors = FALSE)
}

#' Tire au hasard une collectivité par catégorie d'exemple
#' @param ref référentiel (siren, nom, strate, population)
#' @return data.frame(siren, nom, strate, type), une ligne par catégorie
#'   représentée dans le référentiel
tirer_exemples <- function(ref, categories = CATEGORIES_EXEMPLES) {
  lignes <- lapply(categories, function(k) {
    pop <- if (is.null(ref$population)) rep(NA_real_, nrow(ref)) else ref$population
    i <- which(ref$strate == k$strate & (is.na(pop) & k$min == 0 & is.infinite(k$max) | (!is.na(pop) & pop >= k$min & pop < k$max)))
    if (length(i) == 0) return(NULL)
    j <- if (length(i) == 1) i else sample(i, 1)
    data.frame(siren = ref$siren[j], nom = ref$nom[j], strate = ref$strate[j], type = k$type, stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, lignes)
  if (is.null(res)) data.frame(siren = character(), nom = character(), strate = character(), type = character()) else res
}

#' Lien texte vers une autre rubrique, avec bulle noire au survol
#'
#' @param onclick appel JavaScript à exécuter au clic
#' @param texte libellé du lien ; bulle texte de la bulle
mbl_lien_texte <- function(texte, bulle, onclick) {
  shiny::tags$button(
    type = "button", class = "mbl-lien-texte", onclick = onclick,
    texte,
    shiny::span(class = "ve-bulle ve-bulle--courte", role = "tooltip", bulle)
  )
}

