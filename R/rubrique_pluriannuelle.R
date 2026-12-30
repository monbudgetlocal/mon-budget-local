# Socle des rubriques pluriannuelles du mode citoyen (Santé financière,
# Dette, Explorer les comptes) : collectivité sélectionnée, historique
# (balance DGFiP complétée par l'OFGL) et moyennes de strate, période
# affichée (input$debut, input$fin), années électorales (input$elections) et
# unité des montants (input$unite : €, k€, M€ ou Mds€, M€ par défaut).

#' État partagé d'une rubrique pluriannuelle, à appeler dans moduleServer()
#'
#' @param input input du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_strates,reference chargeurs
#'   (remplaçables en test) ; charger_strates(siren, famille, exercices)
#'   renvoie le data.frame de series_strate_ofgl()
#' @param completer fonction appliquée aux indicateurs et aux strates
#'   (completer_ratios, par exemple)
#' @return list(collectivite, donnees, periode, elections, unite) de réactifs ;
#'   donnees() = list(ind, strates) ; periode() = c(début, fin)
rubrique_pluriannuelle <- function(input, collectivite_rv, charger_historique, charger_strates, reference,
                                   completer = identity) {
  collectivite <- shiny::reactive({
    selection <- collectivite_rv()
    if (is.null(selection)) return(NULL)
    ref <- reference()
    ligne <- ref[ref$siren == selection$siren, ]
    c(selection, list(famille = ligne$famille_dgfip[1], population = ligne$population[1]))
  })

  donnees <- shiny::reactive({
    col <- collectivite()
    shiny::req(col)
    dependre_reessai()
    shiny::withProgress(message = "Chargement des comptes", detail = col$nom, value = 0.3, {
      ind <- charger_historique(col$siren, col$famille)
      strates <- if (!is.null(ind) && nrow(ind) > 0) {
        tryCatch(charger_strates(col$siren, col$famille, ind$exercice), error = function(e) NULL)
      }
      list(ind = completer(ind), strates = completer(strates))
    })
  })

  # Période affichée : par défaut, tous les exercices disponibles
  choix_periode <- shiny::reactiveVal(NULL)
  shiny::observeEvent(donnees(), choix_periode(NULL))
  changer_periode <- function(debut = NULL, fin = NULL) {
    ex <- donnees()$ind$exercice
    shiny::req(length(ex) > 0)
    p <- choix_periode() %||% range(ex)
    if (!is.null(debut) && debut %in% ex) p[1] <- debut
    if (!is.null(fin) && fin %in% ex) p[2] <- fin
    choix_periode(sort(p))
  }
  shiny::observeEvent(input$debut, changer_periode(debut = as.integer(input$debut)))
  shiny::observeEvent(input$fin, changer_periode(fin = as.integer(input$fin)))
  # Les deux bornes d'un coup (raccourcis du panneau mobile : « 5 dernières
  # années », « mandat en cours », « tout »)
  shiny::observeEvent(input$periode, {
    ex <- donnees()$ind$exercice
    p <- as.integer(input$periode)
    if (length(p) == 2 && all(p %in% ex)) choix_periode(sort(p))
  })
  periode <- shiny::reactive(choix_periode() %||% range(donnees()$ind$exercice))

  elections <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(input$elections, elections(isTRUE(input$elections)))

  unite <- shiny::reactiveVal("M€")
  shiny::observeEvent(input$unite, if (input$unite %in% names(UNITES_MONTANT)) unite(input$unite))

  list(collectivite = collectivite, donnees = donnees, periode = periode, elections = elections, unite = unite)
}

#' Restreint indicateurs et strates à la période
#' @keywords internal
restreindre_periode <- function(x, periode) {
  if (is.null(x) || nrow(x) == 0) return(x)
  x[x$exercice >= periode[1] & x$exercice <= periode[2], ]
}
