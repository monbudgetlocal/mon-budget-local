# Rubrique Intercommunalité (R/intercommunalite.R, R/mod_intercommunalite.R)

# Données BANATIC fictives, compétences comprises : la métropole (FPU) exerce
# l'eau, la collecte des déchets et la voirie ; la CC (fiscalité
# additionnelle) le PLU ; le SIVU les écoles ; le SM de l'eau, auquel
# adhèrent les deux EPCI, l'eau
banatic_competences_test <- function() {
  groupements <- data.frame(
    siren = c("200000001", "200000002", "250000001", "250000002"),
    nom = c("Métropole test", "CC test", "SIVU des écoles", "SM de l'eau"),
    nature = c("METRO", "CC", "SIVU", "SMO"),
    financement = c("FPU", "FISCADD", "CBUDG", "CBUDG"),
    nb_membres = c(3L, 2L, 2L, 2L),
    a_la_carte = c(NA, NA, TRUE, FALSE),
    teom = c(TRUE, FALSE, FALSE, FALSE),
    reom = FALSE,
    stringsAsFactors = FALSE)
  adhesions <- data.frame(
    groupement = c("200000001", "200000001", "200000001", "200000002", "200000002",
                   "250000001", "250000001", "250000002", "250000002"),
    membre = c("210000001", "210000002", "210000003", "210000004", "210000005",
               "210000004", "210000005", "200000001", "200000002"),
    categorie = c(rep("commune", 7), "groupement", "groupement"),
    stringsAsFactors = FALSE)
  domaines <- data.frame(
    competence = c("Eau", "Assainissement", "Collecte des déchets", "Voirie", "PLU", "Écoles", "Lycées"),
    domaine = c("Eau et assainissement", "Eau et assainissement", "Déchets", "Voirie, stationnement, éclairage",
                "Urbanisme et aménagement", "Écoles et périscolaire", DOMAINE_HORS_BLOC),
    fonctions_m57 = "", stringsAsFactors = FALSE)
  competences <- data.frame(
    groupement = c("200000001", "200000001", "200000001", "200000002", "250000001", "250000002"),
    competence = c("Eau", "Collecte des déchets", "Voirie", "PLU", "Écoles", "Eau"),
    stringsAsFactors = FALSE)
  list(groupements = groupements, adhesions = adhesions, competences = competences, domaines = domaines,
       date_export = as.Date("2026-11-17"))
}

test_that("qui fait quoi : une commune, son EPCI, ses syndicats et ceux de l'EPCI", {
  q <- qui_fait_quoi("210000004", "Commune", banatic_competences_test())
  expect_equal(q$domaines$domaine, DOMAINES_BLOC)
  expect_equal(q$domaines$nb_competences[q$domaines$domaine == "Eau et assainissement"], 2L)
  a <- q$acteurs
  expect_equal(a$lien[a$domaine == "Urbanisme et aménagement"], "epci")
  expect_equal(a$nom[a$domaine == "Écoles et périscolaire"], "SIVU des écoles")
  expect_true(a$a_la_carte[a$domaine == "Écoles et périscolaire"])
  # Syndicat auquel la CC adhère : « via l'intercommunalité »
  expect_equal(a$lien[a$domaine == "Eau et assainissement"], "via_epci")
  # Les compétences hors bloc ne sont pas reprises
  expect_false(DOMAINE_HORS_BLOC %in% a$domaine)
})

test_that("qui fait quoi : un EPCI et les syndicats auxquels il adhère", {
  q <- qui_fait_quoi("200000001", "Intercommunalité", banatic_competences_test())
  a <- q$acteurs
  eau <- a[a$domaine == "Eau et assainissement", ]
  expect_equal(eau$lien, c("epci", "syndicat"))
  expect_equal(eau$nom, c("Métropole test", "SM de l'eau"))
  expect_setequal(unique(a$domaine), c("Eau et assainissement", "Déchets", "Voirie, stationnement, éclairage"))
})

test_that("gestionnaire de chaque compétence, avec ou sans certitude", {
  d <- banatic_competences_test()
  g <- gestion_competences("210000004", "Commune", d)
  expect_equal(nrow(g), 6L)   # compétences du bloc seulement
  gestion <- setNames(g$gestion, g$competence)
  expect_equal(gestion[["PLU"]], "epci")
  # Syndicat à la carte, syndicat auquel l'EPCI adhère : sans certitude
  expect_equal(gestion[["Écoles"]], "incertain")
  expect_equal(gestion[["Eau"]], "incertain")
  expect_equal(gestion[["Voirie"]], "commune")
  expect_match(g$detail[g$competence == "Eau"], "adhésion de l'intercommunalité", fixed = TRUE)
  # La métropole exerce l'eau, et le SM de l'eau aussi (adhésion) : mixte
  m <- gestion_competences("210000001", "Commune", d)
  expect_equal(m$gestion[m$competence == "Eau"], "mixte_incertain")
  # Vu de la métropole, son syndicat est certain
  e <- gestion_competences("200000001", "Intercommunalité", d)
  expect_equal(e$gestion[e$competence == "Eau"], "mixte")
  expect_equal(e$gestion[e$competence == "Écoles"], "commune")
})

test_that("domaines transférés et écarts entre communes comparées", {
  d <- banatic_competences_test()
  expect_equal(domaines_transferes("210000001", d),
               c("Eau et assainissement", "Déchets", "Voirie, stationnement, éclairage"))
  # L'eau, exercée par un syndicat auquel la CC adhère, ne compte pas
  expect_equal(domaines_transferes("210000004", d), c("Urbanisme et aménagement", "Écoles et périscolaire"))
  e <- ecarts_competences(c("210000001", "210000002", "210000004"), d)
  expect_true("Écoles et périscolaire" %in% e$domaine)
  expect_equal(e$avec[[match("Déchets", e$domaine)]], c("210000001", "210000002"))
  expect_equal(e$sans[[match("Déchets", e$domaine)]], "210000004")
  # Deux communes de la même métropole : aucun écart
  expect_equal(nrow(ecarts_competences(c("210000001", "210000002"), d)), 0L)
  expect_equal(nrow(ecarts_competences("210000001", d)), 0L)
})

# Balances agrégées fictives (montants_echantillon_bruts), en milliers
# d'euros : l'EPCI verse 100 d'AC, 10 de DSC, 20 de fonds de concours ;
# chaque commune reçoit 50 d'AC et 10 de fonds de concours, rembourse 4 de
# services
bruts_test <- function(siren, famille, exercice, section = "fonctionnement", budgets = "principal") {
  lignes <- function(s, comptes, debit, credit) {
    data.frame(siren = s, exercice = exercice, compte = comptes, nomen = "M57", debit = 1000 * debit,
               credit = 1000 * credit)
  }
  res <- lapply(siren, function(s) {
    if (s == "200000001") {
      if (section == "fonctionnement") lignes(s, c("6411", "739211", "739212", "6419", "657364"),
                                              c(200, 100, 10, 0, 30), c(0, 0, 0, 5, 0))
      else lignes(s, c("2313", "204141"), c(80, 20), c(0, 0))
    } else {
      if (section == "fonctionnement") lignes(s, c("6411", "73211", "62876"), c(100, 0, 4), c(0, 50, 0))
      else lignes(s, c("2313", "13151"), c(60, 0), c(0, 10))
    }
  })
  do.call(rbind, res)
}

test_that("flux avec l'intercommunalité, lus de chaque côté", {
  b <- rbind(bruts_test("210000001", "communes", 2025), bruts_test("210000001", "communes", 2025, "investissement"))
  f <- flux_interco(b, "commune")
  expect_equal(f$montant[f$poste == "ac"], 50e3)
  expect_equal(f$montant[f$poste == "fonds_concours"], 10e3)
  expect_equal(f$montant[f$poste == "services"], 4e3)
  expect_equal(solde_flux_commune(f), (50 + 10 - 4) * 1e3)
  e <- flux_interco(bruts_test("200000001", "gfp", 2025), "epci")
  expect_equal(e$montant[e$poste == "ac"], 100e3)
  expect_equal(e$montant[e$poste == "dsc"], 10e3)
})

test_that("part de l'EPCI dans les dépenses du bloc, sans double compte", {
  r <- integration_interco("200000001", c("210000001", "210000002"), 2025, charger = bruts_test)
  # EPCI : 200 − 5 de charges de personnel (l'AC et la DSC, en classe 7,
  # n'y sont pas ; la subvention au budget annexe est retirée) = 195 ;
  # communes : 2 × (100 + 4 de services − 4 remboursés à l'EPCI) = 200
  expect_equal(r$depenses$fonctionnement, c(195, 200) * 1e3)
  expect_equal(r$part[["fonctionnement"]], 100 * 195 / 395)
  # Équipement : EPCI 80 + 20 − 20 de fonds de concours = 80 ; communes 120
  expect_equal(r$depenses$equipement, c(80, 120) * 1e3)
  expect_equal(r$nb_communes_comptes, 2L)
  expect_equal(sum(r$flux_communes$montant[r$flux_communes$poste == "ac"]), 100e3)
  vide <- function(...) data.frame(siren = character(), compte = character(), debit = numeric(), credit = numeric())
  expect_null(integration_interco("200000001", "210000001", 2025, charger = vide))
})

test_that("tuiles de la rubrique et avertissement de Comparer", {
  d <- banatic_competences_test()
  col <- list(siren = "210000004", nom = "Commune test", strate = "Commune", population = 1000)
  html <- as.character(ic_carte_qui_fait_quoi(col, gestion_competences(col$siren, col$strate, d),
                                              list(nom = "CC test")))
  expect_match(html, "SIVU des écoles (syndicat à la carte)", fixed = TRUE)
  expect_match(html, "ic-carre--incertain", fixed = TRUE)
  expect_match(html, "Restée à la commune, ou non exercée", fixed = TRUE)
  expect_match(html, "La commune, ou personne", fixed = TRUE)
  r <- integration_interco("200000001", c("210000001", "210000002"), 2025, charger = bruts_test)
  col1 <- list(siren = "210000001", nom = "Commune une", strate = "Commune", population = 100)
  epci <- list(siren = "200000001", nom = "Métropole test", communes = c("210000001", "210000002"))
  html <- as.character(ic_carte_integration(col1, epci, r))
  expect_match(html, "Dépenses de fonctionnement", fixed = TRUE)
  expect_match(html, "Dépenses d'équipement", fixed = TRUE)
  expect_false(grepl("ic-ruban", html, fixed = TRUE))
  expect_match(as.character(ic_carte_integration(col1, NULL, NULL)), "aucune intercommunalité", fixed = TRUE)
  av <- as.character(ic_avertissement_comparaison(c("210000001", "210000004"), c("Une", "Quatre"), d))
  expect_match(av, "pas les mêmes compétences", fixed = TRUE)
  expect_null(ic_avertissement_comparaison(c("210000001", "210000002"), c("Une", "Deux"), d))
  expect_match(ic_montant(2.5e6), "M€$")
  expect_match(ic_montant(39000), "^39 k€$")
})

test_that("notes de contexte des autres rubriques", {
  d <- banatic_competences_test()
  ref <- data.frame(siren = c("210000001", "210000004", "200000001", "200000002"),
                    nom = c("Une", "Quatre", "Métropole test", "CC test"),
                    siren_gfp = c("200000001", "200000002", NA, NA),
                    famille_dgfip = c("communes", "communes", "gfp", "gfp"),
                    population = c(100, 50, 1000, 500), stringsAsFactors = FALSE)
  texte <- function(siren, rubrique, strate = "Commune") {
    ic_texte_contexte(list(siren = siren, nom = "x", strate = strate), rubrique, 2025, d, ref,
                      bruts_test, function(...) NULL)
  }
  expect_match(texte("210000001", "impots_locaux"), "CFE")
  expect_match(texte("210000001", "impots_locaux"), "ordures ménagères est votée par Métropole test", fixed = TRUE)
  expect_match(texte("210000004", "impots_locaux"), "fiscalité additionnelle", fixed = TRUE)
  expect_match(texte("210000001", "recettes_depenses"), "eau et assainissement · déchets", fixed = TRUE)
  expect_match(texte("210000001", "investissement"), "reçu 10 k€ de fonds de concours de Métropole test", fixed = TRUE)
  expect_match(texte("200000001", "investissement", "Intercommunalité"), "versé 20 k€ de fonds de concours à ses communes",
               fixed = TRUE)
  expect_null(texte("210000001", "dette"))
  expect_null(ic_note_contexte(list(siren = "1", nom = "x", strate = "Région"), "dette", 2025, donnees = d))
})
