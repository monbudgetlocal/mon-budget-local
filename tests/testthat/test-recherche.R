test_that("la recherche tolère casse, accents, ponctuation et abréviations", {
  ref <- reference_test()
  expect_equal(rechercher_collectivites(ref, "ile st denis")$nom, "L'Île-Saint-Denis")
  expect_equal(rechercher_collectivites(ref, "ILE-SAINT-DENIS")$nom, "L'Île-Saint-Denis")
})

test_that("un mot doit correspondre au début d'un mot du nom", {
  ref <- reference_test()
  # "ile" ne doit pas trouver "Saint-Denis-de-Pile"
  expect_false("Saint-Denis-de-Pile" %in% rechercher_collectivites(ref, "ile")$nom)
  expect_equal(rechercher_collectivites(ref, "lyo")$nom, "Lyon")
})

test_that("les mots peuvent être tapés dans n'importe quel ordre", {
  ref <- reference_test()
  expect_setequal(
    rechercher_collectivites(ref, "denis saint")$nom,
    rechercher_collectivites(ref, "saint denis")$nom
  )
})

test_that("classement : exact, puis début du nom, puis le reste, par population", {
  ref <- reference_test()
  res <- rechercher_collectivites(ref, "saint denis")
  expect_equal(res$siren[1:2], c("219740115", "219300662"))
  expect_equal(res$nom[3], "Saint-Denis-de-Pile")
  expect_setequal(res$nom[4:5], c("Vert-Saint-Denis", "L'Île-Saint-Denis"))

  res <- rechercher_collectivites(ref, "mars")
  expect_equal(res$nom, c("Mars", "Marseille"))
})

test_that("une recherche vide ou sans résultat renvoie zéro ligne", {
  ref <- reference_test()
  expect_equal(nrow(rechercher_collectivites(ref, "")), 0)
  expect_equal(nrow(rechercher_collectivites(ref, " - ' ")), 0)
  expect_equal(nrow(rechercher_collectivites(ref, "xyzzy")), 0)
  expect_named(rechercher_collectivites(ref, "xyzzy"), names(ref))
})
