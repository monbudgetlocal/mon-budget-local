# Échantillon de collectivités (R/echantillon.R) et rubrique du mode Explorateur·ice

ref_test <- function() {
  data.frame(
    siren = c("C1", "C2", "C3", "C4", "D1", "D2", "D3", "G1"),
    nom = c("Alpha", "Beta", "Gamma", "Delta", "Nord", "Rhône", "La Réunion", "CA Test"),
    strate = c(rep("Commune", 4), rep("Département", 3), "Intercommunalité"),
    code_insee = c("59001", "59002", "69001", "97401", "59", "69", "974", NA),
    siren_gfp = c("G1", "G1", NA, NA, NA, NA, NA, NA),
    siren_dep = c("D1", "D1", "D2", "D3", NA, NA, NA, "D1"),
    siren_reg = c("R1", "R1", "R2", "R3", "R1", "R2", "R3", "R1"),
    famille_dgfip = c(rep("communes", 4), rep("departements", 3), "gfp"),
    population = c(150, 12000, 60000, 30000, 2600000, 1900000, 870000, 40000),
    nom_normalise = c("alpha", "beta", "gamma", "delta", "nord", "rhone", "la reunion", "ca test"),
    stringsAsFactors = FALSE
  )
}

test_that("composition : tranches, territoire, outre-mer, ajouts et retraits", {
  r <- ref_test()
  expect_setequal(composer_echantillon(r, "communes")$siren, c("C1", "C2", "C3", "C4"))
  expect_setequal(composer_echantillon(r, "communes", mode = "gfp", valeur = "G1")$siren, c("C1", "C2"))
  expect_setequal(composer_echantillon(r, "communes", tranches = c("7", "8"))$siren, c("C2", "C4"))  # 10-20k et 20-50k
  expect_setequal(composer_echantillon(r, "departements", mode = "outremer", valeur = "outremer")$siren, "D3")
  expect_setequal(composer_echantillon(r, "departements", mode = "outremer", valeur = "metropole")$siren, c("D1", "D2"))
  e <- composer_echantillon(r, "communes", mode = "choix", ajouts = "C3")
  expect_equal(e$siren, "C3"); expect_equal(e$origine, "ajout")
  expect_false("C2" %in% composer_echantillon(r, "communes", retraits = "C2")$siren)
  # Ordre : population décroissante
  expect_equal(composer_echantillon(r, "communes")$siren[1], "C3")
  expect_equal(tranche_population(c(99, 100, 150000), "communes"), c("0", "1", "10"))
  expect_equal(tranche_population(c(200000, 800000, 1e6), "departements"), c("0", "3", "4"))
  expect_true(all(is.na(tranche_population(1e6, "regions"))))
  expect_equal(unname(valeurs_territoire(r, "communes", "departement")), c("D3", "D1", "D2"))   # ordre alphabétique
})

test_that("panel constant : en M57 sur tous les exercices", {
  n <- data.frame(siren = c("A", "A", "B", "B", "C"), exercice = c(2023, 2024, 2023, 2024, 2024),
                  nomen = c("M57", "M57A", "M14", "M57", "M57"))
  expect_equal(panel_m57(n, c("A", "B", "C"), 2023:2024), "A")
  expect_setequal(panel_m57(n, c("A", "B", "C"), 2024), c("A", "B", "C"))
})

test_that("les montants sont demandés par lots, puis lus dans le cache", {
  dossier <- tempfile()
  appels <- 0
  faux <- function(urls) {
    appels <<- appels + length(urls)
    lapply(urls, function(u) data.frame(
      siren = c("A", "A", "B"), compte = c("6411", "7411", "6411"), nomen = "M57",
      obnetdeb = c("100", "0", "50"), oobdeb = c("10", "0", "0"), obnetcre = c("0", "80", "5"), oobcre = "0",
      stringsAsFactors = FALSE))
  }
  b <- montants_echantillon_bruts(c("A", "B"), "departements", 2024, dossier_cache = dossier, telecharger = faux)
  expect_equal(appels, 1)
  expect_equal(b$debit[b$siren == "A" & b$compte == "6411"], 90)
  b2 <- montants_echantillon_bruts(c("A", "B"), "departements", 2024, dossier_cache = dossier, telecharger = faux)
  expect_equal(appels, 1)
  expect_equal(nrow(b2), 3)
  m <- montants_echantillon(b, "depenses", "H2")
  expect_equal(m$montant[m$siren == "B"], 45)   # 50 − 5 (crédit)
  expect_true(grepl("siren in \\('A','B'\\)", utils::URLdecode(url_montants_echantillon("departements", c("A", "B"), 2024))))
})

# Trois collectivités : personnel en hausse partout, subventions en baisse chez deux sur trois
montants_ech <- function() {
  data.frame(
    siren = rep(c("A", "B", "C"), each = 4),
    compte = rep(c("6411", "6411", "6574", "6574"), 3),
    chapitre = rep(c("012", "012", "65", "65"), 3),
    exercice = rep(c(2020, 2024), 6),
    montant = c(100, 120, 50, 40,
                200, 210, 30, 35,
                1000, 1300, 20, 10),
    stringsAsFactors = FALSE
  )
}

test_that("diffusion : part des collectivités en hausse et évolution médiane", {
  m <- montants_ech()
  d <- donnees_cadran(agreger_echantillon(m), 2020, 2024, "chapitre", seuil = 0)
  d <- diffusion_postes(d, m, "chapitre")
  p012 <- d[d$code == "012", ]
  expect_equal(p012$n_ct, 3L); expect_equal(p012$part_hausse, 1)
  expect_equal(p012$mediane, 0.2)    # +20 %, +5 %, +30 %
  p65 <- d[d$code == "65", ]
  expect_equal(p65$n_hausse, 1L)
  expect_equal(p65$mediane, -0.2)    # −20 %, +16,7 %, −50 %
  # Somme : contributions exactes, comme en mode pro
  expect_equal(sum(d$contribution), attr(d, "taux_total"))
  expect_equal(attr(d, "diffusion_total")[["n_ct"]], 3)
  # Marque de hausse générale et lignes d'infobulle
  svg <- as.character(graphique_cadran(d, "depenses"))
  expect_match(svg, "cad-generale--hausse", fixed = TRUE)
  expect_match(svg, "En hausse chez", fixed = TRUE)
})

test_that("vue par collectivité : part dans le total de chacune, ligne = échantillon", {
  m <- montants_ech()
  d <- donnees_cadran(agreger_echantillon(m), 2020, 2024, "chapitre", seuil = 0)
  r <- data.frame(siren = c("A", "B", "C"), nom = c("Alpha", "Beta", "Gamma"), population = c(1, 2, 3))
  v <- donnees_par_collectivite(m, d, "chapitre", list(), "012", r)
  expect_equal(nrow(v), 3)
  expect_equal(v$part0[v$code == "A"], 100 / 150)
  expect_equal(v$contribution[v$code == "A"], 20 / 150)
  expect_equal(attr(v, "taux_total"), (120 + 210 + 1300) / (100 + 200 + 1000) - 1)
  svg <- as.character(graphique_cadran(v, "depenses", libelle_ligne = "Échantillon",
                                       quadrants = QUADRANTS_PAR_COLLECTIVITE$depenses, max_etiquettes = 2))
  expect_match(svg, "Échantillon", fixed = TRUE)
  expect_match(svg, "Poste lourd en forte hausse", fixed = TRUE)
  expect_equal(lengths(regmatches(svg, gregexpr("cad-etiquette-g", svg))), 2)
  html <- as.character(ech_carte_ct(v, diffusion_postes(d, m, "chapitre"), "depenses",
                                    cad_etat_initial(c(2020, 2024)), "012", shiny::NS("x")))
  expect_match(html, "x-par_ct_depenses", fixed = TRUE)
  expect_match(html, "Tableau des collectivités (3)", fixed = TRUE)
})

test_that("la rubrique est proposée en mode Explorateur·ice", {
  ids <- vapply(mod_exploration_rubriques(), `[[`, "", "id")
  expect_true("echantillon_dynamique" %in% ids)
  html <- as.character(ech_composition_ui(list(famille = "communes", tranches = "3", mode = "gfp", valeur = "G1",
                                               ajouts = "C3", retraits = character()), ref_test(), shiny::NS("x")))
  expect_match(html, "500 à 2 000 habitants", fixed = TRUE)
  expect_match(html, "CA Test", fixed = TRUE)
  expect_match(html, "Gamma", fixed = TRUE)
})

test_that("outre_mer classe les collectivités territoriales uniques par leur code région", {
  ref <- data.frame(
    famille_dgfip = c("departements", "departements", "departements", "departements", "regions", "communes"),
    strate = c("Département", "Département", "Région", "Région", "Région", "Commune"),
    code_insee = c("974", "02", "02", "94", "04", "97101"),
    stringsAsFactors = FALSE
  )
  # La Réunion (974), Aisne (02), Martinique (CTU, code région 02), Corse (94), région Réunion, commune 971
  expect_equal(outre_mer(ref), c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE))
})

test_that("zones : Hexagone, Corse, outre-mer, et natures d'intercommunalité", {
  r <- rbind(ref_test(), data.frame(
    siren = c("C5", "R1", "R2", "R3", "200076958", "G2", "G3"), nom = c("Ajaccio", "Hauts", "Auvergne", "Réunion", "Corse", "CC Test", "CC Île"),
    strate = c("Commune", "Région", "Région", "Région", "Région", "Intercommunalité", "Intercommunalité"),
    code_insee = c("2A004", "32", "84", "04", "94", NA, NA), siren_gfp = NA, siren_dep = c(NA, NA, NA, NA, NA, "D1", "D3"),
    siren_reg = c("200076958", NA, NA, NA, NA, "R1", "R3"),
    famille_dgfip = c("communes", "regions", "regions", "regions", "regions", "gfp", "gfp"),
    population = c(70000, 6e6, 8e6, 870000, 340000, 20000, 15000), nom_normalise = NA, stringsAsFactors = FALSE))
  expect_setequal(composer_echantillon(r, "communes", mode = "hexagone")$siren, c("C1", "C2", "C3"))
  expect_setequal(composer_echantillon(r, "communes", mode = "hexagone_corse")$siren, c("C1", "C2", "C3", "C5"))
  expect_setequal(composer_echantillon(r, "communes", mode = "outremer_seul")$siren, "C4")
  expect_setequal(composer_echantillon(r, "regions", mode = "hexagone")$siren, c("R1", "R2"))
  expect_setequal(composer_echantillon(r, "regions", mode = "hexagone_corse")$siren, c("R1", "R2", "200076958"))
  expect_setequal(composer_echantillon(r, "gfp", mode = "outremer_seul")$siren, "G3")   # par la région de rattachement
  r$nature <- c(rep(NA, 7), "CA", rep(NA, 5), "CC", "CC")
  expect_setequal(composer_echantillon(r, "gfp", natures = "CC")$siren, c("G2", "G3"))
  # Choix grisés : moins de deux collectivités
  html <- as.character(ech_composition_ui(list(famille = "regions", tranches = character(), mode = "france", ajouts = character(),
                                               retraits = character()), r, shiny::NS("x"), TERRITOIRES_SANTE, desactiver = TRUE))
  expect_match(html, "disabled[^>]*>Outre-mer<")
  expect_no_match(html, "disabled[^>]*>Hexagone<")
  g <- as.character(ech_composition_ui(list(famille = "gfp", tranches = character(), mode = "france", ajouts = character(),
                                            retraits = character()), r, shiny::NS("x"), TERRITOIRES_SANTE, desactiver = TRUE))
  expect_match(g, "Communautés de communes", fixed = TRUE)
  expect_match(g, "disabled[^>]*>Communautés d'agglomération<")
})
