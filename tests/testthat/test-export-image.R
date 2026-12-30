test_that("chaque tuile porte le bouton d'export en image, sauf exception", {
  html <- as.character(dt_carte("Titre", "Question", "Aide", NULL, shiny::div("graphique"), NULL))
  expect_match(html, "class=\"ve-image\"", fixed = TRUE)
  html <- as.character(dt_carte("Titre", "Question", "Aide", NULL, shiny::div(), NULL, image = FALSE))
  expect_false(grepl("ve-image", html, fixed = TRUE))
  # « Comprendre » avant l'export
  html <- as.character(dt_carte("T", "Q", "A", NULL, shiny::div(), NULL))
  expect_lt(regexpr("class=\"dirfi\"", html), regexpr("ve-image", html))
})

test_that("la tuile « À garder en tête » de Comparer n'a pas d'export", {
  corps <- paste(deparse(cmp_carte_groupe), collapse = "\n")
  expect_match(corps, "image = FALSE", fixed = TRUE)
})

test_that("la feuille et le script d'export sont chargés", {
  app <- paste(readLines(testthat::test_path("..", "..", "app.R"), warn = FALSE), collapse = "\n")
  expect_match(app, "export_image.css", fixed = TRUE)
  expect_match(app, "export_image.js", fixed = TRUE)
  js <- paste(readLines(testthat::test_path("..", "..", "www", "export_image.js"), warn = FALSE), collapse = "\n")
  # Bibliothèque servie par l'application, pas par un site tiers
  expect_match(js, "lib/html-to-image-1.11.11.js", fixed = TRUE)
  expect_false(grepl("cdn.jsdelivr", js, fixed = TRUE))
  expect_true(file.exists(testthat::test_path("..", "..", "www", "lib", "html-to-image-1.11.11.js")))
  expect_match(js, "DGFiP", fixed = TRUE)
})
