library(shiny)

# Les fichiers de R/ sont chargés automatiquement par Shiny avant app.R.

# Les trois pages restent toujours montées dans le DOM (affichage/masquage
# via conditionalPanel) : un remontage via renderUI perdrait l'état des
# boutons (compteurs de clic) et des champs de chaque page à chaque
# changement de mode.
ui <- tagList(
  tags$head(
    tags$title("Mon budget local"),
    # Langue de la page : lecteurs d'écran et césure des mots (hyphens: auto)
    tags$script(HTML("document.documentElement.lang = 'fr';")),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = url_asset("accueil.css")),
    tags$link(rel = "stylesheet", href = url_asset("mode.css")),
    tags$link(rel = "stylesheet", href = url_asset("vue_ensemble.css")),
    tags$link(rel = "stylesheet", href = url_asset("recettes_depenses.css")),
    tags$link(rel = "stylesheet", href = url_asset("sante_financiere.css")),
    tags$link(rel = "stylesheet", href = url_asset("explorer.css")),
    tags$link(rel = "stylesheet", href = url_asset("comparer.css")),
    tags$link(rel = "stylesheet", href = url_asset("intercommunalite.css")),
    tags$link(rel = "stylesheet", href = url_asset("dirfi.css")),
    tags$link(rel = "stylesheet", href = url_asset("commandes.css")),
    tags$link(rel = "stylesheet", href = url_asset("export_image.css")),
    tags$link(rel = "stylesheet", href = url_asset("export_pdf.css")),
    tags$link(rel = "stylesheet", href = url_asset("animations.css")),
    tags$link(rel = "stylesheet", href = url_asset("analyse_dynamique.css")),
    tags$link(rel = "stylesheet", href = url_asset("pages_information.css")),
    tags$script(src = url_asset("mode.js")),
    tags$script(src = url_asset("recettes_depenses.js")),
    tags$script(src = url_asset("infobulles_tactiles.js")),
    tags$script(src = url_asset("impots_locaux.js")),
    tags$script(src = url_asset("comparer.js")),
    tags$script(src = url_asset("intercommunalite.js")),
    tags$script(src = url_asset("dirfi.js")),
    tags$script(src = url_asset("export_donnees.js")),
    tags$script(src = url_asset("export_image.js")),
    tags$script(src = url_asset("export_pdf.js")),
    tags$script(src = url_asset("animations.js")),
    tags$script(src = url_asset("analyse_dynamique.js")),
    tags$script(src = url_asset("sante_comparee.js")),
    tags$script(src = url_asset("retour_lecteur.js")),
    # Remarques des testeurs, voir R/beta_test.R
    beta_ui()
  ),
  bandeau_beta(),
  conditionalPanel("output.page == 'accueil'", mod_accueil_ui("accueil")),
  conditionalPanel("output.page == 'citoyen'", mod_citoyen_ui("citoyen")),
  conditionalPanel("output.page == 'methode'", page_methode("tableau_sources")),
  conditionalPanel("output.page == 'mentions'", page_mentions()),
  pied_de_page()
  # Mode exploration fermé pour la version citoyenne (MODES_OUVERTS) : le
  # rouvrir, c'est remettre ici mod_exploration_ui("exploration") et, plus
  # bas, mod_exploration_server()
)

server <- function(input, output, session) {
  app_page <- reactiveVal("accueil")
  collectivite_selectionnee <- reactiveVal(NULL)

  beta_server(input, session)

  output$page <- renderText(app_page())
  outputOptions(output, "page", suspendWhenHidden = FALSE)

  # Calculé à l'ouverture de la page seulement (dates demandées aux portails)
  output$tableau_sources <- renderUI(tableau_sources())

  mode <- mod_accueil_server("accueil")
  observeEvent(mode(), {
    req(mode())
    app_page(mode()$mode)
  })

  modes <- list(
    citoyen = mod_citoyen_server("citoyen", collectivite_selectionnee)
  )
  # Historique : la page et la rubrique affichées sont inscrites dans
  # l'adresse (#mode/rubrique) ; une adresse modifiée par les boutons
  # précédent / suivant (ou ceux du navigateur) ramène à la page voulue.
  etat <- reactive({
    page <- app_page()
    etat_navigation(page, if (page %in% names(modes)) modes[[page]]$rubrique())
  })
  # ignoreInit : une adresse ouverte directement (#citoyen/dette) n'est pas
  # écrasée par l'état initial ; une adresse sans ancre vaut l'accueil.
  observeEvent(etat(), {
    if (!identical(session$clientData$url_hash, etat())) {
      updateQueryString(etat(), mode = "push")
    }
  }, ignoreInit = TRUE)
  # Rubrique en surbrillance dans les menus latéraux (www/mode.js)
  observeEvent(etat(), {
    session$sendCustomMessage("mbl-rubrique-active", etat())
  })
  observeEvent(session$clientData$url_hash, {
    ancre <- session$clientData$url_hash
    demande <- if (nzchar(ancre)) lire_etat_navigation(ancre) else list(page = "accueil", rubrique = NULL)
    # Adresse inconnue ou mode fermé : retour à l'accueil, adresse corrigée
    if (is.null(demande)) {
      app_page("accueil")
      updateQueryString("#accueil", mode = "replace")
      return()
    }
    if (!is.null(demande$rubrique)) modes[[demande$page]]$ouvrir_rubrique(demande$rubrique)
    app_page(demande$page)
    # Rubrique refusée (sans objet pour la collectivité choisie) : l'adresse
    # revient à la page réellement affichée
    session$onFlushed(function() {
      actuel <- shiny::isolate(etat())
      ancre_vue <- shiny::isolate(session$clientData$url_hash)
      if (nzchar(ancre_vue) && !identical(ancre_vue, actuel)) {
        updateQueryString(actuel, mode = "replace")
      }
    }, once = TRUE)
  })

  lapply(modes, function(m) {
    observeEvent(m$retour_accueil_globale(), {
      app_page("accueil")
    }, ignoreInit = TRUE)
    # Bascule de mode ; depuis le menu, ouvre aussi la rubrique demandée.
    observeEvent(m$changer_mode(), {
      demande <- m$changer_mode()
      req(demande$mode %in% names(modes))
      if (!is.null(demande$rubrique)) modes[[demande$mode]]$ouvrir_rubrique(demande$rubrique)
      app_page(demande$mode)
    })
  })
}

shinyApp(ui, server)
