rubriques_test <- function(module_essai = NULL) {
  list(
    list(id = "dette", icone = "trending-down", titre = "Dette", description = "Encours."),
    list(id = "essai", icone = "map", titre = "Essai", description = "Rubrique de test.",
         module = module_essai)
  )
}

test_that("tuiles, menu et bouton d'accueil changent la rubrique affichée", {
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = rubriques_test(), collectivite_rv = shiny::reactiveVal(NULL),
                avec_selecteur = FALSE),
    {
      session$flushReact()
      expect_equal(output$rubrique, "accueil")

      session$setInputs(tuile_dette = 1)
      expect_equal(output$rubrique, "dette")

      session$setInputs(btn_accueil_mode = 1)
      expect_equal(output$rubrique, "accueil")

      session$setInputs(menu_essai = 1)
      expect_equal(output$rubrique, "essai")
    }
  )
})

test_that("le module d'une rubrique est instancié une seule fois, malgré les allers-retours", {
  instanciations <- 0
  module_essai <- list(
    ui = function(id) NULL,
    server = function(id, collectivite_rv) {
      instanciations <<- instanciations + 1
      shiny::moduleServer(id, function(input, output, session) NULL)
    }
  )

  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = rubriques_test(module_essai), collectivite_rv = shiny::reactiveVal(NULL),
                avec_selecteur = FALSE),
    {
      for (i in 1:3) {
        session$setInputs(tuile_essai = i)
        session$setInputs(btn_accueil_mode = i)
      }
      expect_equal(instanciations, 1)
    }
  )
})

test_that("un mode sans barre de sélection passe NULL aux modules de rubrique", {
  recu <- "non appelé"
  module_essai <- list(
    ui = function(id) NULL,
    server = function(id, collectivite_rv) {
      recu <<- collectivite_rv
      shiny::moduleServer(id, function(input, output, session) NULL)
    }
  )
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = rubriques_test(module_essai), collectivite_rv = shiny::reactiveVal(NULL),
                avec_selecteur = FALSE),
    expect_null(recu)
  )
})

test_that("une rubrique à venir rappelle la collectivité sélectionnée", {
  selection <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_rubrique_a_venir_server,
    args = list(collectivite_rv = selection),
    {
      expect_match(output$contexte$html, "Aucune collectivité sélectionnée")

      selection(list(siren = "216901231", nom = "Lyon", strate = "Commune"))
      session$flushReact()
      expect_match(output$contexte$html, "Lyon")
      expect_match(output$contexte$html, "SIREN 216901231")
    }
  )
})

test_that("une rubrique à venir n'affiche rien sans sélection possible", {
  shiny::testServer(
    mod_rubrique_a_venir_server,
    args = list(collectivite_rv = NULL),
    expect_null(output$contexte)
  )
})

test_that("changer de mode ne ramène pas aux tuiles : on retrouve la dernière rubrique", {
  # Choix du projet : en revenant dans un mode, on retrouve la rubrique
  # qu'on y avait laissée (et non les tuiles d'accueil du mode).
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = rubriques_test(), collectivite_rv = shiny::reactiveVal(NULL),
                avec_selecteur = FALSE),
    {
      session$flushReact()  # premier cycle réactif, comme au démarrage d'une session
      session$setInputs(tuile_dette = 1)
      session$setInputs(vers_exploration = 1)
      expect_equal(session$returned$changer_mode()$mode, "exploration")
      expect_equal(output$rubrique, "dette")
    }
  )
})

test_that("le menu d'un mode ouvre les rubriques des autres modes", {
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = rubriques_test(), collectivite_rv = shiny::reactiveVal(NULL),
                avec_selecteur = FALSE),
    {
      session$flushReact()
      session$setInputs(autre__exploration__comparer_sante = 1)
      expect_equal(session$returned$changer_mode()[c("mode", "rubrique")],
                   list(mode = "exploration", rubrique = "comparer_sante"))
      jeton <- session$returned$changer_mode()$jeton

      # Même lien vers une autre rubrique, puis bascule simple : deux nouvelles demandes
      session$setInputs(autre__exploration__echantillon_dynamique = 1)
      expect_equal(session$returned$changer_mode()$rubrique, "echantillon_dynamique")
      session$setInputs(vers_citoyen = 1)
      expect_null(session$returned$changer_mode()$rubrique)
      expect_equal(session$returned$changer_mode()$jeton, jeton + 2)
      expect_equal(output$rubrique, "accueil")   # la rubrique du mode courant ne change pas
    }
  )
})

test_that("le menu liste les rubriques des modes ouverts, et annonce les autres", {
  html <- as.character(mod_mode_ui("citoyen", mod_citoyen_rubriques(), "Accueil citoyen"))
  for (m in mbl_modes()) {
    expect_match(html, m$titre, fixed = TRUE)
    for (r in m$rubriques()) {
      lien <- if (m$id == "citoyen") paste0("citoyen-menu_", r$id) else paste0("citoyen-", id_lien_autre_mode(m$id, r$id))
      if (m$id == "citoyen" || m$id %in% MODES_OUVERTS) {
        expect_match(html, sprintf('id="%s"', lien), fixed = TRUE)
      } else {
        expect_no_match(html, sprintf('id="%s"', lien), fixed = TRUE)
      }
    }
  }
})

test_that("exploration ne publie que ses rubriques abouties", {
  ids <- function(m) vapply(Filter(function(x) x$id == m, mbl_modes())[[1]]$rubriques(), `[[`, "", "id")
  expect_equal(vapply(mbl_modes(), `[[`, "", "id"), c("citoyen", "exploration"))
  expect_equal(ids("exploration"), c("echantillon_dynamique", "echantillon_dynamique_fonction",
                                    "echantillon_investissement", "echantillon_investissement_fonction", "comparer_sante"))
  expect_equal(length(ids("citoyen")), length(mod_citoyen_rubriques()))
  html <- as.character(mod_citoyen_ui("citoyen"))
  expect_no_match(html, "citoyen-autre__exploration__cartographier", fixed = TRUE)
  expect_no_match(html, "autre__pro__", fixed = TRUE)
  # Les liens « À voir » ne visent que des rubriques publiées
  liens <- liens_publies("exploration", list(voir("a", "comparer_sante"), NULL, voir("b", "dette")))
  expect_equal(vapply(liens, `[[`, "", "rubrique"), "comparer_sante")
})

test_that("accueil citoyen : recherche d'abord, exemples tirés au hasard, tuiles après le choix", {
  html <- as.character(mod_citoyen_ui("citoyen"))
  expect_match(html, "Quelle collectivité voulez-vous découvrir ?", fixed = TRUE)
  expect_match(html, "output.rubrique == &#39;accueil&#39; &amp;&amp; output.selection_faite", fixed = TRUE)
  expect_match(html, 'id="citoyen-exemples"', fixed = TRUE)
  ref <- data.frame(siren = c("1", "2", "3", "4", "5", "6"),
                    nom = c("Marseille", "Lyon", "Vézelay", "Gironde", "Bretagne", "Métropole de Lyon"),
                    strate = c("Commune", "Commune", "Commune", "Département", "Région", "Intercommunalité"),
                    population = c(870000, 520000, 430, 1650000, 3400000, 1400000))
  sel <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = list(), collectivite_rv = sel, reference = function() ref),
    {
      expect_equal(output$selection_faite, "")
      html <- as.character(output$exemples$html)
      expect_match(html, "commune de plus de 100 000 hab.", fixed = TRUE)
      expect_match(html, "Vézelay", fixed = TRUE)   # seule commune de moins de 100 000 hab.
      session$setInputs(exemple = "4")
      expect_equal(sel()$siren, "4")
      expect_equal(output$selection_faite, "oui")
    }
  )
})

test_that("les collectivités autour de l'utilisateur : commune, EPT, interco, département, région", {
  ref <- data.frame(
    siren = c("c1", "c2", "e1", "g1", "d1", "r1", "p1"),
    nom = c("Bordeaux", "Pantin", "Est Ensemble", "Bordeaux Métropole", "Gironde", "Nouvelle-Aquitaine", "Paris"),
    strate = c("Commune", "Commune", "Intercommunalité", "Intercommunalité", "Département", "Région", "Commune"),
    code_insee = c("33063", "93055", NA, NA, "33", "75", "75056"),
    siren_gfp = c("g1", "gx", NA, NA, NA, NA, "gp"), siren_ept = c(NA, "e1", NA, NA, NA, NA, NA),
    siren_dep = c("d1", "dx", NA, NA, NA, NA, "p1"), siren_reg = c("r1", "rx", NA, NA, NA, NA, "rx"),
    stringsAsFactors = FALSE)
  a <- collectivites_autour(ref, "33063")
  expect_equal(a$nom, c("Bordeaux", "Bordeaux Métropole", "Gironde", "Nouvelle-Aquitaine"))
  expect_equal(a$type, c("votre commune", "votre intercommunalité", "votre département", "votre région"))
  # EPT gardé, collectivités absentes du référentiel ignorées
  expect_equal(collectivites_autour(ref, "93055")$type, c("votre commune", "votre territoire"))
  # Paris : commune et département confondus, une seule ligne
  expect_equal(collectivites_autour(ref, "75056")$siren, "p1")
  expect_equal(nrow(collectivites_autour(ref, "99999")), 0)
  sel <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = list(), collectivite_rv = sel, reference = function() ref),
    {
      session$setInputs(autour_insee = list(code = "33063", n = 1))
      html <- as.character(output$autour$html)
      expect_match(html, "Bordeaux Métropole", fixed = TRUE)
      expect_match(html, "votre région", fixed = TRUE)
      session$setInputs(exemple = "g1")
      expect_equal(sel()$nom, "Bordeaux Métropole")
      session$setInputs(autour_erreur = list(message = "Localisation refusée", n = 2))
      expect_match(as.character(output$autour$html), "Localisation refusée", fixed = TRUE)
    }
  )
  expect_match(as.character(mod_citoyen_ui("citoyen")), 'data-autour="citoyen-"', fixed = TRUE)
})

test_that("les exemples : une collectivité par catégorie, tirée au hasard", {
  ref <- data.frame(siren = as.character(1:7), nom = letters[1:7],
                    strate = c("Commune", "Commune", "Commune", "Commune", "Intercommunalité", "Département", "Région"),
                    population = c(150000, 250000, 99999, 500, 30000, 500000, 2e6))
  set.seed(1)
  tirages <- replicate(40, tirer_exemples(ref)$siren)
  expect_equal(dim(tirages), c(5, 40))
  expect_setequal(unique(tirages[1, ]), c("1", "2"))    # plus de 100 000 hab.
  expect_setequal(unique(tirages[2, ]), c("3", "4"))    # moins de 100 000 hab.
  expect_equal(unique(tirages[5, ]), "7")
  expect_equal(tirer_exemples(ref)$type[1:2], c("commune de plus de 100 000 hab.", "commune de moins de 100 000 hab."))
  # Catégorie absente du référentiel : pas de ligne
  expect_equal(nrow(tirer_exemples(ref[ref$strate == "Commune", ])), 2)
})

test_that("accueil général : citoyen cliquable, exploration annoncée et non cliquable", {
  html <- as.character(mod_accueil_ui("accueil"))
  expect_match(html, 'id="accueil-mode_citoyen"', fixed = TRUE)
  expect_no_match(html, 'id="accueil-mode_exploration"', fixed = TRUE)
  expect_no_match(html, "mode_pro", fixed = TRUE)
  expect_match(html, "tile-card--bientot tile-card--exploration", fixed = TRUE)
  expect_match(html, "Bientôt", fixed = TRUE)
  expect_equal(MODES_OUVERTS, "citoyen")
})

test_that("une rubrique peut ouvrir une rubrique d'un autre mode", {
  module_essai <- list(
    ui = function(id) NULL,
    server = function(id, collectivite_rv) {
      shiny::moduleServer(id, function(input, output, session) {
        aller <- shiny::reactiveVal(NULL)
        shiny::observeEvent(input$go, aller(list(mode = "exploration", rubrique = "comparer_sante", jeton = input$go)))
        list(aller_a = aller)
      })
    }
  )
  shiny::testServer(
    mod_mode_server,
    args = list(rubriques = rubriques_test(module_essai), collectivite_rv = shiny::reactiveVal(NULL),
                avec_selecteur = FALSE),
    {
      session$flushReact()
      session$setInputs(`rubrique_essai-go` = 1)
      expect_equal(session$returned$changer_mode()[c("mode", "rubrique")],
                   list(mode = "exploration", rubrique = "comparer_sante"))
    }
  )
})
