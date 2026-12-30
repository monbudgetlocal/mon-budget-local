ligne_fonction <- function(exercice, nomenclature, fonction, compte, montant, sens = "debit") {
  data.frame(siren = "1", exercice = exercice, budget = "b", type_budget = "principal", libelle_budget = "B",
             nomenclature = nomenclature, compte = compte, operation = "reel", sens = sens, montant = montant,
             source = "test", fonction = fonction, stringsAsFactors = FALSE)
}
# M14 en 2022, M57 ensuite : 2022 n'est pas comparable fonction par fonction
balance_fonctions_test <- function(siren = "1") {
  rbind(
    ligne_fonction(2022, "M14", "212", "21312", 50),
    ligne_fonction(2023, "M57", "212", "21312", 100),
    ligne_fonction(2023, "M57", "511", "2313", 60),
    ligne_fonction(2023, "M57", "01", "2183", 5),
    ligne_fonction(2024, "M57", "212", "21312", 120),
    ligne_fonction(2024, "M57", "822", "2315", 40)
  )
}

test_that("l'historique par fonction garde la nomenclature la plus récente et signale la rupture", {
  h <- historique_equipement_fonction("1", "communes", 50000, charger = balance_fonctions_test)
  expect_equal(h$nomenclature, "M57")
  expect_equal(h$ruptures, 2022)
  expect_equal(sort(unique(h$par_fonction$exercice)), c(2023, 2024))
  expect_equal(sort(unique(h$toutes$exercice)), c(2022, 2023, 2024))
  petite <- historique_equipement_fonction("1", "communes", 2000, charger = function(s) stop("pas d'appel"))
  expect_match(petite$raison, "moins de 3 500 habitants")
  absente <- historique_equipement_fonction("1", "departements", NA, charger = function(s) data.frame())
  expect_match(absente$raison, "non publiée")
})

test_that("les fonctions deviennent des variables du catalogue, à zéro les années comparables sans dépense", {
  h <- historique_equipement_fonction("1", "communes", 50000, charger = balance_fonctions_test)
  v <- variables_fonctions(h)
  expect_equal(names(v), c("fonction_2", "fonction_5", "fonction_8"))
  expect_equal(v$fonction_2$libelle, "Enseignement et formation")
  expect_equal(v$fonction_2$famille, "Équipement par fonction")
  ind <- ajouter_colonnes_fonctions(data.frame(exercice = 2021:2024), h)
  expect_equal(ind$fonction_2, c(NA, NA, 100, 120))     # 2022 en M14 : écarté
  expect_equal(ind$fonction_8, c(NA, NA, 0, 40))
  d <- disponibilite_variables(ind, NULL, catalogue_collectivite(h))
  expect_true(d$disponible[d$id == "fonction_8"])
  expect_false(d$strate[d$id == "fonction_8"])
})

test_that("la rubrique Investissement affiche ses quatre tuiles et la rupture de nomenclature", {
  ind <- completer_ratios(data.frame(
    exercice = 2022:2024, rrf = c(1000, 1000, 1000), drf = c(900, 900, 900), epargne_brute = c(100, 100, 100),
    capital_rembourse = c(40, 40, 40), depenses_equipement = c(50, 165, 160), subventions_equipement = c(0, 0, 0),
    source = "balance DGFiP"))
  strates <- completer_ratios(data.frame(exercice = 2022:2024, libelle = "des communes de test",
                                         investissement = c(12, 14, 16), epargne_brute = 10, capital_rembourse = 4))
  h <- historique_equipement_fonction("1", "communes", 50000, charger = balance_fonctions_test)
  col <- list(nom = "Testville", strate = "Commune", population = 10)
  html <- as.character(inv_page(ind, strates, h, col))
  expect_match(html, "Dépenses d.{1,5}investissement")
  # Menu d'année propre à la tuile : toutes les années publiées, la fin de période par défaut
  expect_match(html, "class=\"mbl-annee-tuile-choix\"", fixed = TRUE)
  expect_match(html, "<option value=\"2024\" selected>2024</option>", fixed = TRUE)
  expect_match(html, "<option value=\"2022\">2022</option>", fixed = TRUE)
  expect_match(html, "utilisez le menu de la tuile", fixed = TRUE)
  expect_match(html, "Évolution des principales missions", fixed = TRUE)
  expect_match(html, "Financement de l.{1,5}investissement")
  expect_match(html, "Enseignement et formation", fixed = TRUE)
  expect_match(html, "Avant 2023, la collectivité suivait une autre nomenclature", fixed = TRUE)
  expect_match(html, "(M14 de 2022 à 2022, M57 de 2023 à 2024)", fixed = TRUE)
  expect_match(html, "Moyenne des communes de test", fixed = TRUE)
  expect_match(html, "data-vue=\"habitant\"", fixed = TRUE)                  # Total | Par habitant
  expect_match(html, "En 2024, elle a investi", fixed = TRUE)                 # phrase de lecture
  expect_match(html, "+ comparer à la moyenne", fixed = TRUE)
  expect_match(html, "sf-masque-strate", fixed = TRUE)
  expect_no_match(html, "sf-carte--large", fixed = TRUE)   # quatre tuiles, deux par ligne
  # Période réduite à 2022 : répartition en M14, pas d'évolution
  html <- as.character(inv_page(ind, strates, h, col, periode = c(2022, 2022)))
  expect_match(html, "<option value=\"2022\" selected>2022</option>", fixed = TRUE)
  expect_match(html, "nomenclature M14", fixed = TRUE)
  expect_match(html, "Moins de deux années comparables", fixed = TRUE)
  # Année choisie dans la tuile : la répartition change, pas la période de la page
  html <- as.character(inv_page(ind, strates, h, col, annee_repartition = 2022))
  expect_match(html, "<option value=\"2022\" selected>2022</option>", fixed = TRUE)
  expect_match(html, "Année 2022, nomenclature M14", fixed = TRUE)
  expect_match(html, "(M14 de 2022 à 2022, M57 de 2023 à 2024)", fixed = TRUE)   # évolution inchangée
  # Sans menu (identifiant absent) : l'année dans le titre, comme avant
  carte <- as.character(inv_carte_repartition(h, c(2022, 2024)))
  expect_match(carte, "investissement\u00a0? (2024)", fixed = TRUE)
  expect_match(carte, "changez la fin de la période en haut de page", fixed = TRUE)
})

test_that("l'explorateur propose les fonctions, ou les grise avec la raison", {
  ind <- completer_ratios(data.frame(exercice = 2023:2024, rrf = c(1000, 1000), depenses_equipement = c(160, 160),
                                     source = "balance DGFiP"))
  h <- historique_equipement_fonction("1", "communes", 50000, charger = balance_fonctions_test)
  col <- list(nom = "Testville", strate = "Commune", population = 50000)
  etat <- ETAT_EXPLORER_DEFAUT
  etat[[2]]$variable <- "fonction_2"
  html <- as.character(ex_page(ajouter_colonnes_fonctions(ind, h), NULL, col, etat, fonctions = h))
  expect_match(html, "optgroup label=\"Équipement par fonction\"", fixed = TRUE)
  expect_match(html, "Enseignement et formation 2024", fixed = TRUE)
  expect_match(html, "Dépenses par fonction : balances DGFiP par fonction, nomenclature M57 depuis 2023", fixed = TRUE)
  petite <- historique_equipement_fonction("1", "communes", 2000)
  html <- as.character(ex_page(ind, NULL, col, ETAT_EXPLORER_DEFAUT, fonctions = petite))
  expect_match(html, "Pas de présentation par fonction pour les communes de moins de 3 500 habitants", fixed = TRUE)
})
