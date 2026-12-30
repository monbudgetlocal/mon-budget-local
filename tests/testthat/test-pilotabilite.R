# Pilotabilité des comptes M57 (R/pilotabilite.R) et son usage dans le cadran

montants_pil <- function() {
  data.frame(
    compte = rep(c("6411", "60611", "6574", "6511", "6419"), each = 2),
    chapitre = rep(c("012", "011", "65", "65", "013"), each = 2),
    exercice = rep(c(2020, 2023), 5),
    montant = c(500, 560,     # personnel : inertie
                200, 260,     # eau : inertie
                100, 70,      # subventions : court terme
                300, 360,     # aide sociale légale : subi
                -10, -15),    # atténuation de charges
    stringsAsFactors = FALSE
  )
}

test_that("la table par défaut couvre tout le plan M57, avec un motif par compte", {
  t <- pilotabilite_m57()
  expect_true(all(t$niveau %in% names(NIVEAUX_PILOTABILITE)))
  expect_false(anyNA(t$motif))
  expect_true(all(c("6411", "6574", "6511", "73111") %in% t$compte))
  expect_equal(t$niveau[t$compte == "6574"], "court")
  expect_equal(t$niveau[t$compte == "6511"], "subi")
  expect_equal(t$niveau[t$compte == "73111"], "inertie")
})

test_that("choix sur un compte > choix sur un chapitre > table par défaut ; héritage aux sous-comptes", {
  s <- c("chap:011" = "subi", "65" = "court", "6511" = "inertie")
  r <- niveau_comptes(c("60611", "6574", "65111", "6411", "6511999"), c("011", "65", "65", "012", "65"), s)
  expect_equal(r$niveau, c("subi", "court", "inertie", "inertie", "inertie"))
  expect_equal(r$origine, c("chapitre", "compte", "compte", "defaut", "compte"))
  # Subdivision locale absente du plan : niveau de son parent
  expect_equal(niveau_comptes("657499")$niveau, "court")
})

test_that("la décomposition par niveau reproduit exactement l'évolution du total", {
  m <- pilotabilite_montants(montants_pil())
  d <- donnees_cadran(m, 2020, 2023, "chapitre", seuil = 0)
  dec <- attr(d, "pilotabilite")
  expect_equal(sum(dec$contribution), attr(d, "taux_total"))
  expect_equal(dec$contribution[dec$niveau == "court"], (70 - 100) / attr(d, "total0"))
  # Répartition du chapitre 65 : subi 360 / (360 + 70), court terme 70 / (360 + 70)
  p65 <- d[d$code == "65", ]
  expect_equal(p65$r_subi, 360 / 430)
  expect_equal(p65$r_court, 70 / 430)
})

test_that("filtrer par niveaux garde le total de la collectivité comme dénominateur", {
  m <- pilotabilite_montants(montants_pil())
  tout <- donnees_cadran(m, 2020, 2023, "chapitre", seuil = 0)
  court <- donnees_cadran(m, 2020, 2023, "chapitre", seuil = 0, niveaux = "court")
  expect_equal(attr(court, "total0"), attr(tout, "total0"))
  expect_equal(court$code, "65")
  expect_equal(court$part0, 100 / attr(tout, "total0"))
  expect_equal(court$r_court, 1)
  expect_equal(attr(court, "niveaux"), "court")
  # Sans colonne niveau : pas de répartition
  expect_null(attr(donnees_cadran(montants_pil(), 2020, 2023), "pilotabilite"))
})

test_that("anneaux, barre de décomposition et bandeau de sélection", {
  m <- pilotabilite_montants(montants_pil())
  d <- donnees_cadran(m, 2020, 2023, "chapitre", seuil = 0, niveaux = c("subi", "court"))
  svg <- as.character(graphique_cadran(d, "depenses"))
  expect_match(svg, "cad-anneau--subi", fixed = TRUE)
  expect_match(svg, "pathLength=\"100\"", fixed = TRUE)
  expect_match(svg, "Pilotabilit", fixed = TRUE)   # ligne de l'infobulle
  barre <- as.character(barre_pilotabilite(d, "DRF"))
  expect_match(barre, "cad-pil-segment cad-pil--inertie cad-pil--estompe", fixed = TRUE)
  expect_match(barre, "Postes affichés (subi + court terme)", fixed = TRUE)
  # Contribution négative (court terme) à gauche du zéro
  expect_match(barre, "cad-pil--court cad-pil--estompe|cad-pil-segment cad-pil--court\" style=\"left:0.00%")
})

test_that("la carte propose l'activation, les niveaux et l'accès à la table", {
  p <- list(debut = 2020, fin = 2023, hypothese = "H2", taux = "taux", lisser = FALSE, seuil = 0, maille = "chapitre",
            filtre = list(), pilote = TRUE, niveaux = c("subi", "inertie"))
  d <- donnees_cadran(pilotabilite_montants(montants_pil()), 2020, 2023, niveaux = p$niveaux, seuil = 0)
  html <- as.character(cad_carte(d, "depenses", p, shiny::NS("x"), 2020:2023, n_choix = 2))
  expect_match(html, "x-pilote_depenses", fixed = TRUE)
  expect_match(html, "x-niveau_depenses", fixed = TRUE)
  expect_match(html, "data-pil-ouvrir=\"x-pil_zoom\"", fixed = TRUE)
  expect_match(html, "cad-pil-compte", fixed = TRUE)
  expect_match(html, "cad-pil-bandeau", fixed = TRUE)
  # Inactif : ni barre ni niveaux
  p$pilote <- FALSE
  html <- as.character(cad_carte(donnees_cadran(montants_pil(), 2020, 2023), "depenses", p, shiny::NS("x"), 2020:2023))
  expect_no_match(html, "cad-pil-niveau ", fixed = TRUE)
  expect_no_match(html, "cad-pil-piste", fixed = TRUE)
})
