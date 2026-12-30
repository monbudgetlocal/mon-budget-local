# Panneau « Comprendre » : un bouton par tuile, quatre sections (définition,
# analyse, précautions de lecture, voir aussi), liens vers les rubriques

test_that("le panneau range son contenu en sections et ignore les vides", {
  html <- as.character(dirfi(analyse = "En 2025, 7 %.", precautions = c("Repère A.", "Repère B."),
                             hypotheses = NULL, a_voir = list("Une tuile.", voir("La dette", "dette"))))
  expect_match(html, "class=\"dirfi\"", fixed = TRUE)
  expect_match(html, ">Comprendre<", fixed = TRUE)
  for (t in c("Analyse", "Précautions de lecture", "Voir aussi")) expect_match(html, t, fixed = TRUE)
  expect_no_match(html, "Hypothèses", fixed = TRUE)
  expect_no_match(html, "dirfi-section--definition", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<p>", html))), 5)
  expect_match(html, "class=\"dirfi-lien\" data-rubrique=\"dette\"", fixed = TRUE)
  # Pictogrammes : bouton, en-tête, et un par section (analyse, précautions, voir aussi)
  expect_equal(lengths(regmatches(html, gregexpr("<svg", html))), 5)
  expect_null(dirfi())
  expect_null(dirfi(analyse = NULL, precautions = character(), a_voir = NA_character_))
})

test_that("les hypothèses rejoignent les précautions, le calcul se replie sous la définition", {
  html <- as.character(dirfi(definition = "Ce que c'est.", precautions = "P.", hypotheses = "H.",
                             calcul = "Comptes 16."))
  expect_equal(lengths(regmatches(html, gregexpr("dirfi-section--precautions", html))), 1)
  expect_match(html, "<p>P.</p>\\s*<p>H.</p>", perl = TRUE)
  expect_match(html, "dirfi-section--definition[\\s\\S]*Ce que c[\\s\\S]*<details class=\"dirfi-calcul\">[\\s\\S]*Comptes 16.",
               perl = TRUE)
  # Le calcul seul suffit à ouvrir la section Définition
  expect_match(as.character(dirfi(calcul = "X.")), "dirfi-section--definition", fixed = TRUE)
})

test_that("comprendre() complète un avis d'une définition sans répéter les précautions", {
  avis <- dirfi(analyse = "A.", precautions = "Repère.", a_voir = voir("La dette", "dette"))
  html <- as.character(comprendre("Déf.", avis, precautions = c("Nouvelle.", "Repère."), calcul = "Détail."))
  expect_match(html, "dirfi-section--definition[\\s\\S]*Déf.", perl = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("Repère.", html, fixed = TRUE))), 1)
  expect_match(html, "<p>Nouvelle.</p>\\s*<p>Repère.</p>", perl = TRUE)
  expect_match(html, "data-rubrique=\"dette\"", fixed = TRUE)
  expect_match(as.character(comprendre("Déf.", NULL, zoom = FALSE)), "data-zoom=\"non\"", fixed = TRUE)
})

test_that("les tuiles prennent leur définition dans le tableau et masquent la phrase grise", {
  html <- as.character(dt_carte("Capacité de désendettement", "Phrase grise.", "Aide technique.", NULL,
                                shiny::div(), NULL))
  expect_no_match(html, "ve-question", fixed = TRUE)
  expect_no_match(html, "ve-aide", fixed = TRUE)
  expect_match(html, "rembourser toute la dette en y consacrant", fixed = TRUE)
  expect_match(html, "Sans épargne brute positive", fixed = TRUE)
  expect_match(html, "dirfi-calcul[\\s\\S]*Aide technique.", perl = TRUE)
  # Tuile non recensée : la phrase grise reste et sert de définition
  html <- as.character(dt_carte("Inconnue", "Phrase grise.", "Aide.", NULL, shiny::div(), NULL))
  expect_match(html, "<p class=\"ve-question\">Phrase grise.</p>", fixed = TRUE)
  expect_match(html, "dirfi-section--definition[\\s\\S]*Phrase grise.", perl = TRUE)
  # Contexte propre à la collectivité : la phrase reste visible
  html <- as.character(dt_carte("Face à face", "X et ses voisines.", "Aide.", NULL, shiny::div(), NULL))
  expect_match(html, "ve-question", fixed = TRUE)
  # « À garder en tête » : texte visible, pas de bouton
  html <- as.character(dt_carte("À garder en tête", "Q.", "Précaution visible.", NULL, shiny::div(), NULL))
  expect_no_match(html, "class=\"dirfi\"", fixed = TRUE)
  expect_match(html, "Précaution visible.", fixed = TRUE)
})

test_that("les champs des définitions se remplissent ou disparaissent", {
  e <- definition_tuile("Quelle est sa dette ?", list(vigilance = 9, alerte = 12))
  expect_match(e$precautions, "au-delà de 9 ans et l'alerte au-delà de 12 ans", fixed = TRUE)
  expect_length(definition_tuile("Quelle est sa dette ?")$precautions, 0)
  expect_equal(definition_tuile("Inconnue"), list())
  expect_equal(definition_tuile(shiny::span("x")), list())
  # Chaque entrée a une définition, sauf les tuiles sans bouton
  for (n in names(DEFINITIONS_TUILES)) {
    e <- DEFINITIONS_TUILES[[n]]
    expect_true(isTRUE(e$sans_bouton) || nzchar(e$definition %||% ""), info = n)
  }
})

test_that("les tuiles ne gardent plus de texte sous le graphique", {
  ind <- data.frame(exercice = 2023:2024, encours_dette = c(100, 120), epargne_brute = c(20, 10),
                    capacite_desendettement = c(5, 12), source = "balance DGFiP")
  html <- as.character(dt_carte_capacite(ind, NULL, list(nom = "X", strate = "Commune")))
  expect_no_match(html, "sf-lecture", fixed = TRUE)
  expect_no_match(html, "sf-explication", fixed = TRUE)
  expect_match(html, "sa capacité de désendettement s'établit à 12,0 ans", fixed = TRUE)          # dans le panneau
  expect_match(html, "data-rubrique=\"sante_financiere\"", fixed = TRUE)
})
