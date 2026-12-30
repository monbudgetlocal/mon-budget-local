test_that("l'axe des années affiche toutes les années, abrégées si la place manque", {
  compter <- function(x) lengths(regmatches(x, gregexpr("<text", x)))
  # 16 années sur un graphique habituel : toutes, en entier
  html <- as.character(shiny::tagList(annees_axe(2010:2025, function(i) 50 + (i - 1) * 43, 260)))
  expect_equal(compter(html), 16)
  expect_match(html, ">2011<", fixed = TRUE)
  # Écart trop étroit pour « 2011 » : abrégées, toujours toutes
  html <- as.character(shiny::tagList(annees_axe(2010:2025, function(i) 50 + (i - 1) * 26, 260)))
  expect_equal(compter(html), 16)
  expect_match(html, ">’11<", fixed = TRUE)
  # Barres et courbes : plus d'une année sur deux
  svg <- as.character(graphique_barres(2010:2025, list(list(nom = "A", valeurs = 1:16, couleur = "#000"))))
  for (a in 2010:2025) expect_match(svg, sprintf(">%d<", a), fixed = TRUE)
  svg <- as.character(graphique_taux(2010:2025, list(list(nom = "A", valeurs = 1:16, couleur = "#000"))))
  for (a in 2010:2025) expect_match(svg, sprintf(">%d<", a), fixed = TRUE)
})

test_that("la case Valeurs écrit la valeur de chaque année", {
  svg <- as.character(graphique_barres(2010:2025, list(list(nom = "A", valeurs = 1e6 * (1:16) * 101.37, couleur = "#000")),
                                       afficher_valeurs = TRUE))
  valeurs <- regmatches(svg, regexpr("<g class=\"gt-valeurs\".*?</g>", svg))
  expect_equal(lengths(regmatches(valeurs, gregexpr("<text", valeurs))), 16)
  # Valeurs trop larges : police réduite, puis quinconce
  d <- disposition_valeurs(c("1 412,9", "1 607,0"), 30)
  expect_equal(d$taille, 8)
  expect_true(d$quinconce)
  expect_false(disposition_valeurs("12,5", 43)$quinconce)
})

test_that("les graphiques sont dessinés à la largeur des tuiles du visiteur", {
  # Hors session : dimensions prévues
  expect_equal(dimensions_dessin(760, 270), c(760, 270))
  session <- shiny::MockShinySession$new()
  shiny::withReactiveDomain(session, {
    expect_equal(dimensions_dessin(760, 270), c(760, 270))     # largeur inconnue
    session$setInputs(mbl_largeur_tuile = 560)
    d <- shiny::isolate(dimensions_dessin(760, 270))
    expect_equal(d[1], 560)
    expect_true(d[2] < 270 && d[2] >= 220)
    session$setInputs(mbl_largeur_tuile = 200)                 # téléphone : borne basse
    expect_equal(shiny::isolate(dimensions_dessin(760, 270))[1], LARGEUR_DESSIN_MIN)
    session$setInputs(mbl_largeur_tuile = 1200)                # jamais élargi
    expect_equal(shiny::isolate(dimensions_dessin(760, 270)), c(760, 270))
    session$setInputs(mbl_largeur_tuile = 400)
    withr::with_options(list(mbl.dessin_large = TRUE),         # dessin allongé intact
                        expect_equal(shiny::isolate(dimensions_dessin(1100, 320)), c(1100, 320)))
  })
})

test_that("les titres gardent leur « ? » avec le dernier mot", {
  expect_equal(espaces_insecables("Qui paie ses impôts ?"), "Qui paie ses impôts\u00a0?")
  expect_equal(espaces_insecables("« Bonjour »"), "«\u00a0Bonjour\u00a0»")
  expect_identical(espaces_insecables(shiny::tags$b("x")), shiny::tags$b("x"))
})
