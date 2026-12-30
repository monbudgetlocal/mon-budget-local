# Taxe foncière bâtie et TEOM : part des logements et des locaux professionnels

reference_tf_test <- function() {
  parts <- data.frame(
    annee = 2024, niveau = "communes",
    region = c("Provence-Alpes-Côte d'Azur", "Provence-Alpes-Côte d'Azur", "France entière"),
    taille = c("De 10 000 à 20 000 hab.", "Ensemble", "Ensemble"),
    part_entreprises = c(0.30, 0.25, 0.20),
    pop_min = c(10000, NA, NA), pop_max = c(20000, NA, NA)
  )
  industrie <- data.frame(
    annee = 2024L, niveau = "communes",
    region = c("PROVENCE-ALPES-COTE D'AZUR", "France entière"),
    taille = c("De 10 000 à 20 000 hab.", "Ensemble"),
    part_industrie = c(0.10, 0.08)
  )
  list(parts = parts, industrie = industrie)
}

test_that("les noms de région se comparent d'une source à l'autre", {
  expect_equal(normaliser_region(c("LES-HAUTS-DE-FRANCE", "Hauts-de-France", "Provence-Alpes-Côte d'Azur")),
               c("HAUTSDEFRANCE", "HAUTSDEFRANCE", "PROVENCEALPESCOTEDAZUR"))
})

test_that("la part industrielle exacte s'ajoute à l'estimation DGCL, hors industrie moyenne", {
  col <- list(famille = "communes", population = 15000, region = "Provence-Alpes-Côte d'Azur")
  ind <- data.frame(exercice = 2024L, base = 1000, industrie = 50)
  r <- repartition_locaux_tf(2024, col, ind, reference_tf_test())
  expect_true(r$industrie_exacte)
  expect_equal(r$industrie, 0.05)
  # (0,30 − 0,10) / 0,90 = 0,2222 hors industrie ; × 0,95
  expect_equal(r$bureaux_teom, 0.2 / 0.9)
  expect_equal(r$bureaux, 0.95 * 0.2 / 0.9)
  expect_equal(r$industrie + r$bureaux + r$habitation, 1)
  expect_match(r$source, "REI 2024", fixed = TRUE)
  # 2025 : part industrielle 2024 reprise, annoncée comme telle
  r25 <- repartition_locaux_tf(2025, col, ind, reference_tf_test())
  expect_equal(r25$industrie, 0.05)
  expect_match(r25$source, "reprise pour 2025", fixed = TRUE)
  # Avant 2024 : toute la part professionnelle vient de la DGCL
  r22 <- repartition_locaux_tf(2022, col, ind, reference_tf_test())
  expect_false(r22$industrie_exacte)
  expect_equal(c(r22$industrie, r22$bureaux, r22$habitation), c(0, 0.30, 0.70))
  # Région inconnue : France entière ; régions : rien
  r_fr <- repartition_locaux_tf(2022, list(famille = "communes", population = 15000, region = "Ailleurs"),
                                NULL, reference_tf_test())
  expect_equal(r_fr$bureaux, 0.20)
  expect_null(repartition_locaux_tf(2024, list(famille = "regions"), NULL, reference_tf_test()))
})

test_that("la taxe foncière et la TEOM se partagent entre entreprises et ménages", {
  p <- data.frame(id = c("tfpb", "teom", "cfe"), libelle = c("Taxe foncière", "Ordures ménagères", "CFE"),
                  bloc = "leves", montant = c(1000, 200, 300), stringsAsFactors = FALSE)
  r <- list(industrie = 0.05, bureaux = 0.2, habitation = 0.75, industrie_exacte = TRUE, bureaux_teom = 0.25,
            source = "Source test.")
  x <- lignes_contribuables(p, r, estimer = TRUE)
  expect_equal(sum(x$m), 1500)
  expect_equal(x$t, c("entreprises", "entreprises", "menages", "entreprises", "menages", "entreprises"))
  expect_equal(x$m, c(50, 200, 750, 50, 150, 300))
  expect_equal(x$e, c(0L, 1L, 1L, 1L, 1L, 0L))
  expect_match(x$s[4], "Les usines étant exonérées de TEOM", fixed = TRUE)
  # Sans répartition : taxes foncières « ménages et entreprises »
  expect_equal(lignes_contribuables(p)$t, c("mixte", "mixte", "entreprises"))
  # Par défaut (tuile citoyenne) : seule la part industrielle exacte est isolée
  r$source_industrie <- "REI test."
  y <- lignes_contribuables(p, r)
  expect_equal(y$t, c("entreprises", "mixte", "mixte", "entreprises"))
  expect_equal(y$m, c(50, 950, 200, 300))
  expect_true(all(y$e == 0L))
  expect_equal(y$s[1], "REI test.")
  # Sans part industrielle exacte (avant 2024) : rien n'est réparti
  r$industrie_exacte <- FALSE
  expect_equal(lignes_contribuables(p, r)$t, c("mixte", "mixte", "entreprises"))
})
