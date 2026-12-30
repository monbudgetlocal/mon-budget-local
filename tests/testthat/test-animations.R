test_that("les animations d'ouverture des rubriques sont chargées", {
  racine <- testthat::test_path("..", "..")
  app <- paste(readLines(file.path(racine, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(app, "animations.css", fixed = TRUE)
  expect_match(app, "animations.js", fixed = TRUE)
  js <- paste(readLines(file.path(racine, "www", "animations.js"), warn = FALSE), collapse = "\n")
  # Respect du réglage « réduire les animations » du système
  expect_match(js, "prefers-reduced-motion", fixed = TRUE)
  # Anneau des impôts : fonction partagée avec www/impots_locaux.js
  il <- paste(readLines(file.path(racine, "www", "impots_locaux.js"), warn = FALSE), collapse = "\n")
  expect_match(il, "window.ilDeroulerAnneau", fixed = TRUE)
})

test_that("l'export en image n'a jamais la question grise sous le titre", {
  js <- paste(readLines(testthat::test_path("..", "..", "www", "export_image.js"), warn = FALSE), collapse = "\n")
  expect_match(js, "exi-cadre ve exi-sans-question", fixed = TRUE)
  expect_false(grepl("Question sous le titre", js, fixed = TRUE))
})
