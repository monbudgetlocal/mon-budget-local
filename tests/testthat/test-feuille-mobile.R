test_that("le panneau d'exercice propose chaque année et marque l'année affichée", {
  ns <- shiny::NS("x")
  html <- as.character(feuille_annee(ns, 2024, 2020:2025))
  expect_match(html, "mbl-feuille", fixed = TRUE)
  expect_match(html, "mbl-flottant", fixed = TRUE)
  for (e in 2020:2025) expect_match(html, sprintf("Shiny.setInputValue(&#39;x-choix&#39;, %d", e), fixed = TRUE)
  expect_match(html, 'class="actif" aria-pressed="true"[^>]*>2024<')
})

test_that("le panneau de période a des raccourcis à deux bornes et le mandat en cours", {
  ns <- shiny::NS("x")
  el <- annees_electorales("Commune")
  html <- as.character(feuille_periode(ns, 2012:2025, c(2021, 2025), el))
  expect_match(html, "2021 → 2025", fixed = TRUE)
  expect_match(html, "Shiny.setInputValue(&#39;x-periode&#39;, [2021, 2025]", fixed = TRUE)
  expect_match(html, "Shiny.setInputValue(&#39;x-periode&#39;, [2020, 2025]", fixed = TRUE)
  expect_match(html, "Shiny.setInputValue(&#39;x-periode&#39;, [2012, 2025]", fixed = TRUE)
  expect_match(html, "Mandat en cours (depuis 2020)", fixed = TRUE)
  expect_match(html, "x-debut", fixed = TRUE)
  expect_match(html, "x-fin", fixed = TRUE)
})

test_that("sans élection dans la période, pas de raccourci « mandat en cours »", {
  html <- as.character(feuille_periode(shiny::NS("x"), 2021:2025, c(2021, 2025), character()))
  expect_no_match(html, "Mandat", fixed = TRUE)
})

test_that("sur grand écran, la pastille de période propose les mêmes choix que le panneau mobile", {
  ns <- shiny::NS("x")
  el <- annees_electorales("Commune")
  html <- as.character(pastille_periode(ns, 2012:2025, c(2012, 2025), el))
  expect_match(html, "<details class=\"mbl-pastille-annee mbl-pastille-periode mbl-periode\"", fixed = TRUE)
  expect_match(html, "2012 → 2025", fixed = TRUE)
  expect_match(html, "5 dernières années", fixed = TRUE)
  expect_match(html, "Mandat en cours (depuis 2020)", fixed = TRUE)
  expect_match(html, 'class="actif" aria-pressed="true"[^>]*>Tout \\(depuis 2012\\)<')
  expect_match(html, "x-debut", fixed = TRUE)
  expect_match(html, "x-fin", fixed = TRUE)
})
