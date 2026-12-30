# Santé financière comparée d'un échantillon (R/sante_comparee.R,
# R/mod_sante_comparee.R)

agregats_test <- function(famille, exercice) {
  if (famille == "departements") {
    return(data.frame(siren = "M1", rrf = 500, epargne_brute = 100, encours_dette = 200, stringsAsFactors = FALSE))
  }
  data.frame(siren = c("R1", "R2", "R3", "R4"), rrf = c(1000, 1000, 1000, 1000),
             epargne_brute = c(200, 120, 50, -10), encours_dette = c(400, 1200, 900, 300),
             stringsAsFactors = FALSE)
}
echantillon_test <- function() {
  data.frame(siren = c("R1", "R2", "R3", "R4", "M1", "R9"), nom = c("Un", "Deux", "Trois", "Quatre", "Mayotte", "Sans"),
             population = c(5e6, 3e6, 2e6, 1e6, 3e5, 1e5), stringsAsFactors = FALSE)
}

test_that("ratios : taux d'épargne, capacité de désendettement, épargne négative, repli", {
  r <- ratios_sante(echantillon_test(), "regions", 2024, agregats_test)
  expect_equal(r$taux_epargne[1:4], c(20, 12, 5, -1))
  expect_equal(r$desendettement[1:3], c(2, 10, 18))
  expect_true(is.na(r$desendettement[4]))
  expect_equal(r$statut, c("normal", "normal", "normal", "epargne_negative", "normal", "sans_donnees"))
  expect_equal(r$taux_epargne[5], 20)   # Mayotte, publiée avec les départements
  expect_equal(unique(r$seuil_alerte), 12)
  b <- bilan_sante(r)
  expect_equal(c(b$n, b$sans_donnees, b$bonne, b$vigilance, b$alerte, b$epargne_negative), c(5, 1, 2, 1, 2, 1))
  expect_equal(b$mediane_taux, 12)
})

test_that("le graphe place les zones, les seuils, la bande d'épargne négative et les infobulles", {
  r <- ratios_sante(echantillon_test(), "regions", 2024, agregats_test)
  svg <- as.character(graphique_klopfer(r, 2024))
  expect_equal(lengths(regmatches(svg, gregexpr("class=\"cad-point kl-point", svg))), 5)
  expect_match(svg, "kl-zone--4", fixed = TRUE)
  expect_match(svg, "kl-zone--bande", fixed = TRUE)
  expect_match(svg, "non calculable (épargne négative)", fixed = TRUE)
  expect_match(svg, "Capacité de désendettement (années)", fixed = TRUE)
  expect_match(svg, "kl-mediane", fixed = TRUE)
  expect_match(svg, "cad-etiquette", fixed = TRUE)   # peu de points : noms affichés
})

test_that("référentiel : les collectivités uniques passent en régions, les intercos reçoivent leur nature", {
  ref <- data.frame(siren = c("200076958", "G1", "G2", "C1"), strate = c("Région", "Intercommunalité", "Intercommunalité", "Commune"),
                    famille_dgfip = c("departements", "gfp", "gfp", "communes"), stringsAsFactors = FALSE)
  banatic <- list(groupements = data.frame(siren = c("G1", "G2"), nature = c("CA", "MET69"), stringsAsFactors = FALSE))
  r <- referentiel_sante(ref, banatic)
  expect_equal(r$famille_dgfip, c("regions", "gfp", "gfp", "communes"))
  expect_equal(r$nature, c(NA, "CA", "METRO", NA))
})

test_that("la rubrique : plafond, lancement et carte", {
  expect_equal(PLAFOND_SANTE, 1000)
  expect_equal(PLAFOND_SANTE_ANIMATION, 200)
  ids <- vapply(rubriques_publiees("exploration", mod_exploration_rubriques()), `[[`, "", "id")
  expect_true("comparer_sante" %in% ids)
  ref <- data.frame(
    siren = c("R1", "R2", "R3", "R4"), nom = c("Un", "Deux", "Trois", "Quatre"), strate = "Région",
    code_insee = c("11", "84", "93", "04"), siren_gfp = NA, siren_dep = NA, siren_reg = NA,
    famille_dgfip = "regions", population = c(5e6, 3e6, 2e6, 1e6), nom_normalise = c("un", "deux", "trois", "quatre"),
    stringsAsFactors = FALSE)
  shiny::testServer(mod_sante_comparee_server, args = list(reference = function() ref, charger = agregats_test), {
    session$setInputs(ech_strate = "regions")        # une seule strate à la fois
    expect_false(grepl("lecture agrégée", as.character(output$composition$html), fixed = TRUE))
    expect_match(as.character(output$composition$html), "disabled[^>]*>Outre-mer<")
    expect_match(as.character(output$resume$html), "Lancer le graphique", fixed = TRUE)
    session$setInputs(ech_lancer = 1)
    html <- as.character(output$contenu$html)
    expect_match(html, "kl-titre-annee\">2025<", fixed = TRUE)
    expect_match(html, "Sur 4 régions, 1 ne franchit aucun seuil", fixed = TRUE)
    expect_match(html, "dont 1 avec une épargne brute négative", fixed = TRUE)
    session$setInputs(kl_annee = "2020")
    expect_match(as.character(output$contenu$html), "kl-titre-annee\">2020<", fixed = TRUE)
  })
})

test_that("lecture agrégée : strates mêlées, seuils de chaque strate, formes et médianes", {
  ref <- data.frame(
    siren = c("C1", "C2", "C3", "G1", "D1", "D2", "R1", "R2"),
    nom = c("Alpha", "Beta", "Gamma", "CA Test", "Nord", "Somme", "Hauts", "Bretagne"),
    strate = c(rep("Commune", 3), "Intercommunalité", "Département", "Département", "Région", "Région"),
    code_insee = c("59001", "59002", "80001", NA, "59", "80", "32", "53"),
    siren_gfp = c("G1", "G1", NA, NA, NA, NA, NA, NA), siren_dep = c("D1", "D1", "D2", "D1", NA, NA, NA, NA),
    siren_reg = c("R1", "R1", "R1", "R1", "R1", "R1", NA, NA),
    famille_dgfip = c(rep("communes", 3), "gfp", "departements", "departements", "regions", "regions"),
    population = c(12000, 60000, 3000, 90000, 2.6e6, 5.7e5, 6e6, 3.4e6), nom_normalise = NA, stringsAsFactors = FALSE)
  e <- composer_echantillon_strates(ref, c("communes", "gfp", "departements", "regions"), mode = "region", valeur = "R1")
  expect_setequal(e$siren, c("C1", "C2", "C3", "G1", "D1", "D2", "R1"))
  e2 <- composer_echantillon_strates(ref, c("communes", "departements"), tranches = "communes:9", mode = "departement", valeur = "D1")
  expect_setequal(e2$siren, c("C2", "D1"))   # 50-100k ; le département lui-même
  expect_equal(names(territoires_strates(c("departements", "regions"))),
               c("france", "hexagone", "hexagone_corse", "outremer_seul", "region", "choix"))
  charger <- function(famille, exercice) data.frame(
    siren = c("C1", "C2", "C3", "G1", "D1", "D2", "R1"), rrf = 100, epargne_brute = c(12, 20, 8, 15, 12, 9, 20),
    encours_dette = c(100, 100, 50, 60, 108, 45, 100), stringsAsFactors = FALSE)
  r <- ratios_sante_strates(e, 2024, charger)
  expect_equal(r$seuil_alerte[r$famille == "departements"], c(10, 10))
  expect_equal(r$seuil_alerte[r$famille == "communes"], c(12, 12, 12))
  # D1 : 9 ans, au-delà de 8 (vigilance des départements) ; C1 : 8,3 ans, sous 9
  niv <- niveau_sante(r$taux_epargne, r$desendettement, r$seuil_vigilance, r$seuil_alerte)
  expect_equal(niv$dette[r$siren == "D1"], 1L)
  expect_equal(niv$dette[r$siren == "C1"], 0L)
  svg <- as.character(graphique_klopfer(r, 2024))
  expect_match(svg, "kl-seuil--jeu2", fixed = TRUE)
  expect_match(svg, "<rect x=", fixed = TRUE)          # carré d'une intercommunalité
  expect_match(svg, "kl-point-median", fixed = TRUE)   # trois communes : point médian
  expect_match(svg, "Médiane des communes", fixed = TRUE)
  expect_no_match(svg, "kl-zone--1\"")                 # fond selon l'épargne seule
  html <- as.character(kl_carte(r, list(familles = unique(r$famille), description = "Toutes les strates"), 2024, shiny::NS("x")))
  expect_match(html, "Seuils de dette des départements (8 et 10 ans)", fixed = TRUE)
  expect_match(html, "Sur 3 communes", fixed = TRUE)
  expect_match(html, "Sur 2 départements", fixed = TRUE)
  expect_match(html, "il ne compare pas leurs budgets", fixed = TRUE)
  ui <- as.character(sc_composition_ui(list(familles = c("communes", "gfp"), tranches = character(), natures = character(),
                                            mode = "france", valeur = NULL, ajouts = character(), retraits = character()),
                                       ref, shiny::NS("x")))
  # Bouton du mélange retiré de l'interface pour le moment (MELANGE_STRATES_SANTE)
  expect_equal(grepl("Toutes les strates (lecture agrégée)", ui, fixed = TRUE), MELANGE_STRATES_SANTE)
  expect_match(ui, "Population des communes", fixed = TRUE)
  expect_match(ui, "Population des intercommunalités", fixed = TRUE)
  expect_match(ui, "Même interco", fixed = TRUE)
})

test_that("lecture animée : exercices couverts, positions par exercice, collectivité absente", {
  charger <- function(famille, exercice) {
    a <- agregats_test(famille, exercice)
    if (exercice == 2019) a <- a[a$siren != "R2", ]            # R2 absente en 2019
    if (exercice == 2017) a <- a[0, ]                          # exercice non publié
    a$epargne_brute <- a$epargne_brute * (1 + (exercice - 2018) / 10)
    a
  }
  e <- echantillon_test()[1:4, ]
  e$famille_dgfip <- "regions"
  s <- ratios_sante_series(e, 2017:2020, charger, couverture = 0.7)
  expect_equal(names(s), c("2018", "2019", "2020"))
  svg <- as.character(graphique_klopfer(s[[1]], 2018, s))
  expect_match(svg, "kl-svg--anime", fixed = TRUE)
  expect_match(svg, 'data-annees="[2018,2019,2020]"', fixed = TRUE)
  expect_match(svg, "kl-annee-fond", fixed = TRUE)
  expect_equal(lengths(regmatches(svg, gregexpr("class=\"kl-anime cad-point kl-point", svg))), 4)
  # R2 : trois positions, la deuxième vide
  balise <- regmatches(svg, regexpr('<g class="kl-anime cad-point[^>]*data-code="R2"[^>]*>', svg))
  pos <- jsonlite::fromJSON(gsub("&quot;", '"', sub('^.*data-pos="([^"]*)".*$', "\\1", balise), fixed = TRUE), simplifyVector = FALSE)
  expect_length(pos, 3)
  expect_null(pos[[2]])
  expect_match(svg, "kl-mediane-v", fixed = TRUE)
  expect_match(svg, "Un 2020", fixed = TRUE)   # infobulle de chaque exercice
  # Carte : lecteur, bilan de chaque exercice, période des sources
  html <- as.character(kl_carte(s[[1]], list(familles = "regions", description = "Les régions", n = 4), 2018, shiny::NS("x"), s))
  expect_match(html, "kl-carte--anime", fixed = TRUE)
  expect_match(html, "kl-curseur", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("kl-bilan-annee", html))), 3)
  expect_match(html, "exercices de 2018 à 2020", fixed = TRUE)
})

test_that("vues : animation, retour à une année, trajectoires", {
  ref <- data.frame(
    siren = c("R1", "R2", "R3", "R4"), nom = c("Un", "Deux", "Trois", "Quatre"), strate = "Région",
    code_insee = c("11", "84", "93", "04"), siren_gfp = NA, siren_dep = NA, siren_reg = NA,
    famille_dgfip = "regions", population = c(5e6, 3e6, 2e6, 1e6), nom_normalise = c("un", "deux", "trois", "quatre"),
    stringsAsFactors = FALSE)
  shiny::testServer(mod_sante_comparee_server, args = list(reference = function() ref, charger = agregats_test), {
    session$setInputs(ech_strate = "regions")
    session$setInputs(ech_lancer = 1)
    expect_match(as.character(output$contenu$html), ">Trajectoires<", fixed = TRUE)
    session$setInputs(kl_vue = "animation")
    html <- as.character(output$contenu$html)
    expect_match(html, "kl-carte--anime", fixed = TRUE)
    expect_match(html, "kl-curseur", fixed = TRUE)
    session$setInputs(kl_vue = "annee:2016")
    html <- as.character(output$contenu$html)
    expect_match(html, "kl-titre-annee\">2016<", fixed = TRUE)
    expect_false(grepl("kl-carte--anime", html, fixed = TRUE))
    # Trajectoires : départ cinq ans avant l'exercice affiché, puis au choix
    session$setInputs(kl_vue = "trajectoire")
    html <- as.character(output$contenu$html)
    expect_match(html, "Épargne et dette, de 2012 à 2016", fixed = TRUE)
    expect_match(html, "kl-fleche", fixed = TRUE)
    expect_match(html, "Entre 2012 et 2016, sur 4 régions", fixed = TRUE)
    session$setInputs(kl_depart = "2014")
    expect_match(as.character(output$contenu$html), "de 2014 à 2016", fixed = TRUE)
  })
})

test_that("trajectoires : flèches selon le sens, médiane, infobulle des deux exercices, bilan", {
  charger <- function(famille, exercice) {
    a <- agregats_test(famille, exercice)
    if (exercice == 2024) a$epargne_brute <- c(200, 160, 30, -10)   # R2 s'améliore, R3 se dégrade
    if (exercice == 2019) a$epargne_brute <- c(200, 110, 60, -10)
    a
  }
  e <- echantillon_test()[1:4, ]
  e$famille_dgfip <- "regions"
  a <- ratios_sante_strates(e, 2019, charger); b <- ratios_sante_strates(e, 2024, charger)
  svg <- as.character(graphique_klopfer(b, 2024, depart = a, annee_depart = 2019))
  expect_match(svg, "kl-fleche--mieux", fixed = TRUE)
  expect_match(svg, "kl-fleche-mediane", fixed = TRUE)
  expect_match(svg, "marker-end=\"url(#kl-pointe-", fixed = TRUE)
  expect_match(svg, "Deux, de 2019 à 2024", fixed = TRUE)
  expect_match(svg, "16,0 % (11,0 % en 2019)", fixed = TRUE)
  expect_false(grepl("kl-mediane\"", svg, fixed = TRUE))   # pas de lignes de médianes
  p <- sc_phrase_trajectoire(a, b, "régions", 2019, 2024)
  expect_match(p, "sur 4 régions, 1 passe à un niveau plus sain, aucune à un niveau plus tendu et 3 restent au même niveau", fixed = TRUE)
  expect_match(p, "En médiane, le taux d'épargne brute passe de", fixed = TRUE)
  expect_match(sc_phrase_trajectoire(a, a, "départements", 2019, 2024), "aucun ne passe à un niveau plus sain, aucun à un niveau plus tendu et 4 restent", fixed = TRUE)
})

test_that("classification des trajectoires : groupes ordonnés, graine fixe, non classées", {
  mk <- function(an) data.frame(
    siren = paste0("S", 1:12), nom = paste("C", 1:12), population = 12:1, famille = "regions",
    statut = ifelse(1:12 == 12 & an == 2021, "sans_donnees", "normal"),
    taux_epargne = c(rep(20, 4), rep(10, 4), rep(3, 4)) + (an - 2020) * c(rep(0, 4), rep(-1, 4), rep(1, 4)),
    desendettement = c(rep(3, 4), rep(8, 4), rep(15, 4)), seuil_vigilance = 9, seuil_alerte = 12,
    rrf = 1, epargne_brute = 1, encours_dette = 1, stringsAsFactors = FALSE)
  s <- list("2020" = mk(2020), "2021" = mk(2021), "2022" = mk(2022))
  set.seed(1); avant <- stats::runif(1); set.seed(1)
  cl <- classer_trajectoires(s, 3)
  expect_equal(stats::runif(1), avant)                  # générateur de la session intact
  expect_equal(cl$groupes$groupe, c(1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3))
  expect_equal(cl$non_classees, 1)
  expect_equal(cl$centres[[2]]$taux, c(10, 9, 8))
  expect_identical(classer_trajectoires(s, 3), cl)
  expect_equal(classer_trajectoires(s, 6)$k, 3)              # trois trajectoires distinctes
  expect_null(classer_trajectoires(lapply(s, function(x) x[1:2, ]), 3))
  svg <- as.character(graphique_klopfer(s[["2022"]], 2022, depart = s[["2020"]], annee_depart = 2020, classes = cl))
  expect_match(svg, "kl-point--g3", fixed = TRUE)
  expect_match(svg, "kl-point--nc", fixed = TRUE)
  expect_match(svg, "kl-centre--g2", fixed = TRUE)
  expect_false(grepl("kl-fleche-mediane", svg, fixed = TRUE))
  html <- as.character(sc_groupes_ui(cl, s[["2022"]], 2020, 2022))
  expect_match(html, "Groupe 2, 4 collectivités.", fixed = TRUE)
  expect_match(html, "épargne brute de 10,0 % à 8,0 %", fixed = TRUE)
  expect_match(html, "1 collectivité sans comptes publiés à l'un des exercices de la période n'est pas classée", fixed = TRUE)
})

test_that("classification : bascule de couleur et nombre de groupes dans la rubrique", {
  ref <- data.frame(
    siren = c("R1", "R2", "R3", "R4"), nom = c("Un", "Deux", "Trois", "Quatre"), strate = "Région",
    code_insee = c("11", "84", "93", "04"), siren_gfp = NA, siren_dep = NA, siren_reg = NA,
    famille_dgfip = "regions", population = c(5e6, 3e6, 2e6, 1e6), nom_normalise = c("un", "deux", "trois", "quatre"),
    stringsAsFactors = FALSE)
  shiny::testServer(mod_sante_comparee_server, args = list(reference = function() ref, charger = agregats_test), {
    session$setInputs(ech_strate = "regions")
    session$setInputs(ech_lancer = 1)
    session$setInputs(kl_vue = "trajectoire")
    expect_match(as.character(output$contenu$html), "Groupes de trajectoires", fixed = TRUE)
    session$setInputs(kl_couleur = "groupes")
    html <- as.character(output$contenu$html)
    expect_match(html, "forment 3 groupes", fixed = TRUE)      # 4 collectivités : 3 groupes au plus
    expect_match(html, "kl-centre--g1", fixed = TRUE)
    session$setInputs(kl_groupes = "2")
    expect_match(as.character(output$contenu$html), "forment 2 groupes", fixed = TRUE)
  })
})

test_that("noms des collectivités : auto, tous, aucun", {
  r <- ratios_sante(echantillon_test(), "regions", 2024, agregats_test)
  compter <- function(svg) lengths(regmatches(svg, gregexpr("class=\"cad-etiquette\"", svg)))
  expect_equal(compter(as.character(graphique_klopfer(r, 2024))), sum(r$statut != "sans_donnees"))
  expect_equal(compter(as.character(graphique_klopfer(r, 2024, noms = "aucun"))), 0)
  # Au-delà du seuil, les noms ne s'affichent que sur demande
  grand <- do.call(rbind, lapply(1:8, function(i) transform(r, siren = paste0(siren, i), nom = paste(nom, i))))
  expect_equal(compter(as.character(graphique_klopfer(grand, 2024))), 0)
  expect_equal(compter(as.character(graphique_klopfer(grand, 2024, noms = "tous"))), sum(grand$statut != "sans_donnees"))
  html <- as.character(kl_carte(r, list(familles = "regions", description = "Les régions", n = 4), 2024, shiny::NS("x"), noms = "aucun"))
  expect_match(html, "aria-pressed=\"true\"[^>]*>Aucun<", perl = TRUE)
})
