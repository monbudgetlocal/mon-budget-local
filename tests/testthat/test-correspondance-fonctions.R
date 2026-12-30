test_that("le préfixe le plus long l'emporte, et un code non couvert est non réparti", {
  c <- correspondance_m57(c("212", "252", "822", "824", "68", "621", "73", "0202", "01", "X1", NA),
                          c("M14", "M14", "M14", "M14", "M52", "M52", "M52", "M52", "M14", "M14", "M14"))
  expect_equal(c$cible, c("2", "8", "8", "5", "5", "8", "7", "0", "01", FONCTION_NON_REPARTIE, "01"))
  expect_equal(c$fiabilite[1:4], c("exacte", "approximative", "approximative", "approximative"))
  expect_equal(c$fiabilite[10], "non répartie")
  expect_equal(correspondance_m57("1", "M71")$cible, "2")      # formation professionnelle
  expect_equal(correspondance_m57("6", "M71")$cible, "0")      # fonds européens
})

ligne_conv <- function(exercice, nomenclature, fonction, montant, compte = "2313") {
  data.frame(siren = "1", exercice = exercice, budget = "b", type_budget = "principal", libelle_budget = "B",
             nomenclature = nomenclature, compte = compte, operation = "reel", sens = "debit", montant = montant,
             source = "test", fonction = fonction, stringsAsFactors = FALSE)
}
balance_conv <- function(siren = "1") {
  rbind(
    ligne_conv(2022, "M14", "212", 100),    # écoles : exacte → 2
    ligne_conv(2022, "M14", "411", 40),     # sports : regroupement → 3
    ligne_conv(2022, "M14", "822", 30),     # voirie : approximative → 8
    ligne_conv(2022, "M14", "X9", 5),       # inconnu : non réparti
    ligne_conv(2023, "M57", "213", 120),
    ligne_conv(2023, "M57", "32", 50),
    ligne_conv(2024, "M57", "213", 130)
  )
}

test_that("la conversion reclasse en M57 sans changer le total de l'année", {
  b <- convertir_balance_m57(balance_conv())
  expect_true(all(b$nomenclature == "M57"))
  expect_equal(b$origine_fonction[1:4], c("212", "411", "822", "X9"))
  p <- equipement_par_fonction(b)
  p22 <- p[p$exercice == 2022, ]
  expect_equal(sum(p22$montant), 175)
  expect_equal(p22$montant[p22$fonction == "2"], 100)
  expect_equal(p22$montant[p22$fonction == "8"], 30)
  expect_equal(p22$libelle[p22$fonction == FONCTION_NON_REPARTIE], "Non réparti (conversion en M57)")
  expect_false(p22$ventilable[p22$fonction == FONCTION_NON_REPARTIE])
  bilan <- bilan_conversion(b)
  expect_equal(bilan$montant[bilan$fiabilite == "approximative"], 30)
  expect_equal(sum(bilan$part), 100, tolerance = 0.1)
})

test_that("en mode converti, l'historique remonte avant le changement de nomenclature", {
  strict <- historique_equipement_fonction("1", "communes", 50000, charger = balance_conv)
  expect_equal(strict$ruptures, 2022)
  conv <- historique_equipement_fonction("1", "communes", 50000, charger = balance_conv, convertir = TRUE)
  expect_equal(conv$ruptures, integer())
  expect_equal(conv$converties, 2022)
  expect_equal(conv$origines, "M14")
  expect_equal(sort(unique(conv$par_fonction$exercice)), 2022:2024)
  expect_match(texte_conversion(conv, 2022, "8"), "Converti depuis la M14 \\(estimation\\) : 100 % approximative")
  expect_equal(texte_conversion(conv, 2023, "2"), "")
})

test_that("la rubrique propose la conversion, l'affiche et ouvre la table de correspondance", {
  ind <- completer_ratios(data.frame(exercice = 2022:2024, rrf = 1000, drf = 900, epargne_brute = 100,
                                     capital_rembourse = 40, depenses_equipement = c(175, 170, 130),
                                     subventions_equipement = 0, source = "balance DGFiP"))
  col <- list(nom = "Testville", strate = "Commune", population = 50000)
  strict <- historique_equipement_fonction("1", "communes", 50000, charger = balance_conv)
  html <- as.character(inv_page(ind, NULL, strict, col))
  expect_match(html, "Convertir les fonctions en M57 (estimation)", fixed = TRUE)
  expect_match(html, "Voir la table de correspondance", fixed = TRUE)
  expect_match(html, "<dialog id=\"table_fonctions\"", fixed = TRUE)
  expect_match(html, "Voirie communale et routes", fixed = TRUE)          # contenu de la table
  conv <- historique_equipement_fonction("1", "communes", 50000, charger = balance_conv, convertir = TRUE)
  html <- as.character(inv_page(ind, NULL, conv, col, periode = c(2022, 2024)))
  expect_match(html, "gt-estimee", fixed = TRUE)
  expect_match(html, "Les années 2022 sont converties en M57 depuis la M14, par estimation", fixed = TRUE)
  expect_match(html, "class=\"mbl-case\" title=\"La case reclasse[^\"]*\" checked", perl = TRUE)   # option cochée
  # Répartition d'une année convertie : libellés M57
  html <- as.character(inv_page(ind, NULL, conv, col, periode = c(2022, 2022)))
  expect_match(html, "Transports", fixed = TRUE)
  expect_match(html, "Non réparti (conversion en M57)", fixed = TRUE)
})

test_that("l'explorateur propose la conversion pour une variable par fonction", {
  ind <- completer_ratios(data.frame(exercice = 2022:2024, rrf = 1000, depenses_equipement = c(175, 170, 130),
                                     source = "balance DGFiP"))
  col <- list(nom = "Testville", strate = "Commune", population = 50000)
  etat <- ETAT_EXPLORER_DEFAUT
  etat[[2]]$variable <- "fonction_2"
  strict <- historique_equipement_fonction("1", "communes", 50000, charger = balance_conv)
  html <- as.character(ex_page(ajouter_colonnes_fonctions(ind, strict), NULL, col, etat, fonctions = strict))
  expect_match(html, "Convertir en M57 (estimation)", fixed = TRUE)
  expect_match(html, "Voir la table de correspondance", fixed = TRUE)
  conv <- historique_equipement_fonction("1", "communes", 50000, charger = balance_conv, convertir = TRUE)
  html <- as.character(ex_page(ajouter_colonnes_fonctions(ind, conv), NULL, col, etat, fonctions = conv))
  expect_match(html, "Enseignement et formation 2022", fixed = TRUE)
  expect_match(html, "converties en M57 par Mon budget local", fixed = TRUE)
})
