test_that("la casse et les accents sont ignorés", {
  expect_equal(normaliser_texte("Évry-Courcouronnes"), "evry courcouronnes")
  expect_equal(normaliser_texte("CHÂTEAU-THIERRY"), "chateau thierry")
  expect_equal(normaliser_texte("Haÿ-les-Roses"), "hay les roses")
})

test_that("la ponctuation devient un simple espace", {
  expect_equal(normaliser_texte("L'Île-Saint-Denis"), "l ile saint denis")
  expect_equal(normaliser_texte("Côte-d’Or"), "cote d or")
  expect_equal(normaliser_texte("  CA  du Pays -- Nord.  "), "ca du pays nord")
})

test_that("les ligatures sont développées", {
  expect_equal(normaliser_texte("Crèvecœur-le-Grand"), "crevecoeur le grand")
  expect_equal(normaliser_texte("Lætitia"), "laetitia")
})

test_that("St et Ste sont développés, seulement comme mots entiers", {
  expect_equal(normaliser_texte("St-Étienne"), "saint etienne")
  expect_equal(normaliser_texte("Ste Foy lès Lyon"), "sainte foy les lyon")
  expect_equal(normaliser_texte("Stains"), "stains")
  expect_equal(normaliser_texte("Ouistreham"), "ouistreham")
})

test_that("la normalisation est vectorisée", {
  expect_equal(normaliser_texte(c("Lyon", "Saint-Étienne")), c("lyon", "saint etienne"))
})
