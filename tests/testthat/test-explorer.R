historique_test <- function() {
  data.frame(
    exercice = 2022:2024, rrf = c(1000, 1100, 1200), drf = c(800, 900, 1000),
    depenses_equipement = c(100, 220, 150), subventions_equipement = c(10, 20, 30),
    dgf = c(0, 0, 0), interets = c(20, 22, 24), encours_dette = c(900, 1000, 1100),
    epargne_brute = c(200, 200, 200), taux_epargne = c(20, 18.2, 16.7), source = c("OFGL", "balance DGFiP", "balance DGFiP")
  )
}
strates_test <- function() {
  data.frame(exercice = 2022:2024, libelle = "des communes de test", rrf = c(90, 100, 110), drf = c(80, 85, 90),
             depenses_equipement = c(8, 9, 10), taux_epargne = c(12, 13, 14))
}

test_that("les présentations d'un montant se calculent pour la collectivité et la strate", {
  ind <- completer_ratios(historique_test()); st <- strates_test()
  m <- serie_variable("depenses_equipement", "montant", ind, st, population = 10)
  expect_equal(m$valeurs, c(100, 220, 150))
  expect_equal(m$strate, c(80, 90, 100))                  # 8 €/hab × 10 habitants
  expect_equal(m$unite, "€")
  h <- serie_variable("depenses_equipement", "habitant", ind, st, population = 10)
  expect_equal(h$valeurs, c(10, 22, 15)); expect_equal(h$strate, c(8, 9, 10)); expect_equal(h$unite, "€/hab")
  p <- serie_variable("depenses_equipement", "pct_rrf", ind, st, population = 10)
  expect_equal(p$valeurs, c(10, 20, 12.5)); expect_equal(p$strate, c(8 / 90, 9 / 100, 10 / 110) * 100)
  b <- serie_variable("depenses_equipement", "base100", ind, st, population = 10)
  expect_equal(b$valeurs, c(100, 220, 150)); expect_equal(b$unite, "indice")
  r <- serie_variable("taux_epargne", "pct_rrf", ind, st)        # ratio : présentation ignorée
  expect_equal(r$valeurs, c(20, 18.2, 16.7)); expect_equal(r$unite, "%")
  sans_pop <- serie_variable("depenses_equipement", "montant", ind, st, population = NA)
  expect_true(all(is.na(sans_pop$strate)))
})

test_that("les variables sans valeur sont grisées, ainsi que les moyennes de strate absentes", {
  ind <- completer_ratios(historique_test()); st <- strates_test()
  d <- disponibilite_variables(ind, st)
  expect_false(d$disponible[d$id == "dgf"])                    # toujours nulle
  expect_false(d$disponible[d$id == "personnel"])              # absente
  expect_true(d$disponible[d$id == "taux_apparent"])           # calculée
  expect_true(d$strate[d$id == "depenses_equipement"])
  expect_false(d$strate[d$id == "encours_dette"])
})

test_that("deux échelles partagent le zéro et le nombre de graduations", {
  g <- graduations_alignees(list(c(-20, 100), c(0, 9)))
  expect_equal(length(g[[1]]), length(g[[2]]))
  expect_equal(which(g[[1]] == 0), which(g[[2]] == 0))
  expect_true(max(g[[1]]) >= 100 && min(g[[1]]) <= -20 && max(g[[2]]) >= 9)
})

test_that("la page affiche deux variables, deux échelles et la strate cochée", {
  ind <- completer_ratios(historique_test()); st <- completer_ratios(strates_test())
  col <- list(nom = "Testville", strate = "Commune", population = 10)
  etat <- ETAT_EXPLORER_DEFAUT
  etat[[1]]$strate <- TRUE
  html <- as.character(ex_page(ind, st, col, etat))
  expect_match(html, "Explorer les comptes", fixed = TRUE)
  expect_match(html, "gt-explorer", fixed = TRUE)
  expect_match(html, "échelle de gauche porte dépenses d.{1,5}équipement, celle de droite taux d.{1,5}épargne brute")
  expect_match(html, "moyenne des communes de test (même population)", fixed = TRUE)
  expect_match(html, "Dotation globale de fonctionnement (non disponible)", fixed = TRUE)
  expect_match(html, "Réinitialiser", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<rect x=\"[0-9.]+\" y=\"[0-9.]+\" width=\"[0-9.]+\" height=\"[0-9.]+\" rx=\"2\"", html))), 6)
  etat[[2]]$variable <- ""
  html <- as.character(ex_page(ind, st, col, etat))
  expect_no_match(html, "échelle de gauche", fixed = TRUE)
})

test_that("les choix et la réinitialisation modifient l'état de chaque variable", {
  selection <- shiny::reactiveVal(list(siren = "1", nom = "Testville", strate = "Commune"))
  shiny::testServer(
    mod_explorer_server,
    args = list(collectivite_rv = selection,
                charger_historique = function(siren, famille) historique_test(),
                charger_strates = function(siren, famille, exercices) strates_test(),
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10),
                charger_agregats = function(siren, famille) data.frame(exercice = 2022:2024, ofgl_impots_locaux = c(3e6, 3.1e6, 3.2e6))),
    {
      session$setInputs(choix = list(k = 2, champ = "variable", valeur = "ofgl_impots_locaux"))
      expect_match(as.character(output$contenu$html), "Impôts locaux 2024 : 3,2\u00a0M€", fixed = TRUE)
      session$setInputs(choix = list(k = 2, champ = "variable", valeur = "rrf"))
      session$setInputs(choix = list(k = 2, champ = "presentation", valeur = "habitant"))
      session$setInputs(choix = list(k = 1, champ = "strate", valeur = TRUE))
      expect_equal(etat()[[2]]$variable, "rrf")
      expect_true(etat()[[1]]$strate)
      html <- as.character(output$contenu$html)
      expect_match(html, "Recettes de fonctionnement par habitant", fixed = TRUE)
      session$setInputs(reinitialiser = 2)
      expect_equal(etat()[[2]], ETAT_EXPLORER_DEFAUT[[2]])
      expect_true(etat()[[1]]$strate)                           # la variable 1 n'est pas touchée
      session$setInputs(choix = list(k = 1, champ = "variable", valeur = "inconnue"))
      expect_equal(etat()[[1]]$variable, "depenses_equipement")
    }
  )
})

test_that("tous les agrégats OFGL entrent au catalogue, grisés quand ils n'ont pas de valeur", {
  expect_equal(nrow(AGREGATS_OFGL), length(unique(AGREGATS_OFGL$agregat)))
  expect_true(all(AGREGATS_OFGL$famille %in% FAMILLES_VARIABLES))
  catalogue <- catalogue_collectivite()
  expect_true(all(AGREGATS_OFGL$id %in% names(catalogue)))       # 71 agrégats, aucun oublié
  expect_equal(catalogue$ofgl_dmto_avant$source, "OFGL")
  ind <- ajouter_agregats_ofgl(completer_ratios(historique_test()),
                               data.frame(exercice = 2023:2024, ofgl_impots_locaux = c(4e6, 4.2e6), ofgl_rsa = c(0, 0)))
  expect_equal(ind$ofgl_impots_locaux, c(NA, 4e6, 4.2e6))
  d <- disponibilite_variables(ind, NULL, catalogue)
  expect_true(d$disponible[d$id == "ofgl_impots_locaux"])
  expect_false(d$disponible[d$id == "ofgl_rsa"])                  # RSA : départements seulement
  expect_false(d$disponible[d$id == "ofgl_tsca"])                 # absent
  col <- list(nom = "Testville", strate = "Commune", population = 10)
  etat <- ETAT_EXPLORER_DEFAUT
  etat[[2]]$variable <- "ofgl_impots_locaux"
  html <- as.character(ex_page(ind, NULL, col, etat))
  expect_match(html, "optgroup label=\"Fiscalité et dotations\"", fixed = TRUE)
  expect_match(html, "Revenu de solidarité active (RSA) (non disponible)", fixed = TRUE)
  expect_match(html, "Impôts locaux : agrégats OFGL (bases consolidées", fixed = TRUE)
  expect_match(html, "Impôts locaux 2024 : 4,2\u00a0M€&#10;Testville · agrégats OFGL", fixed = TRUE)
})

test_that("les moyennes de strate couvrent tous les agrégats demandés", {
  reponse <- data.frame(agregat = c("Recettes de fonctionnement", "Impôts locaux", "Versement transport"),
                        montant = c(2000, 600, 50), ptot = 10, n = 4)
  m <- calculer_moyennes_strate(reponse, serveur = TRUE)
  expect_equal(m$par_habitant[["rrf"]], 200)
  expect_equal(m$par_habitant[["ofgl_impots_locaux"]], 60)
  expect_equal(m$par_habitant[["ofgl_versement_mobilite"]], 5)
  expect_true(is.na(m$par_habitant[["ofgl_tsca"]]))
  expect_match(requete_moyennes_strate("departements", strate_depuis_valeurs("departements", character()), 2024)$url,
               "TICPE", fixed = TRUE)
})

test_that("l'en-tête précise le nombre de collectivités de la strate, la dernière année", {
  st <- data.frame(exercice = 2023:2024, libelle = "des communes de test", nombre = c(40, 42))
  expect_equal(mention_strate(st), " · comparée aux 42 communes de test")
  expect_equal(mention_strate(st[1, ][, -3]), " · comparée aux communes de test")     # sans le nombre
  expect_equal(mention_strate(data.frame(exercice = 2024, libelle = "des départements", nombre = 101)),
               " · comparée aux 101 départements")
  # Tranche de population abrégée, effectif entre parenthèses
  strate <- function(libelle, nombre = 42) data.frame(exercice = 2025, libelle = libelle, nombre = nombre)
  expect_equal(mention_strate(strate("des communes de 100 000 habitants et plus")),
               " · comparée aux communes de même taille (> 100 000 hab., 42 communes)")
  expect_equal(mention_strate(strate("des communes de 3 500 à 5 000 habitants", 1093)),
               sprintf(" · comparée aux communes de même taille (3 500 à 5 000 hab., %s communes)", format_nombre(1093)))
  expect_equal(mention_strate(strate("des communes de moins de 100 habitants", NA)),
               " · comparée aux communes de même taille (< 100 hab.)")
  expect_equal(mention_strate(strate("des communautés de communes de 15 000 à 25 000 habitants", 300)),
               " · comparée aux communautés de communes de même taille (15 000 à 25 000 hab., 300 communautés de communes)")
  expect_equal(mention_strate(NULL), "")
})

test_that("les étiquettes de valeurs ne se chevauchent pas", {
  # Deux étiquettes la même année, presque au même endroit : écartées d'une ligne
  a <- data.frame(i = c(1, 1), x = c(50, 52), y = c(100, 98), texte = c("12,5", "7,3"), couleur = "#000")
  svg <- as.character(etiquettes_valeurs(a, n = 1, largeur_groupe = 80, haut_min = 11))
  y <- as.numeric(regmatches(svg, gregexpr("(?<=y=\")[0-9.]+", svg, perl = TRUE))[[1]])
  expect_gte(abs(diff(y)), 12)
  # Étiquettes plus larges que l'écart entre années : toutes gardées, police
  # réduite et quinconce (une sur deux remontée)
  a <- data.frame(i = 1:6, x = seq(10, 60, 10), y = 100, texte = "1 412,9", couleur = "#000")
  svg <- as.character(etiquettes_valeurs(a, n = 6, largeur_groupe = 30, haut_min = 11))
  expect_equal(lengths(regmatches(svg, gregexpr("<text", svg))), 6)
  expect_match(svg, "font-size:8px", fixed = TRUE)
  y <- as.numeric(regmatches(svg, gregexpr("(?<=y=\")[0-9.]+", svg, perl = TRUE))[[1]])
  expect_equal(length(unique(y)), 2)
  # Étiquette de barre sur un point de courbe : elle passe au-dessus du point
  a <- data.frame(i = 1, x = 50, y = 100, texte = "168,2", couleur = "#000")
  svg <- as.character(etiquettes_valeurs(a, n = 1, largeur_groupe = 80, haut_min = 11,
                                         obstacles = data.frame(i = 1, y = 95)))
  y <- as.numeric(regmatches(svg, gregexpr("(?<=y=\")[0-9.]+", svg, perl = TRUE))[[1]])
  expect_lte(y + 3, 95 - 6)
  # Jamais au-dessus du haut du dessin
  a <- data.frame(i = 1, x = 50, y = 5, texte = "1", couleur = "#000")
  svg <- as.character(etiquettes_valeurs(a, n = 1, largeur_groupe = 80, haut_min = 11))
  expect_match(svg, "y=\"11.0\"", fixed = TRUE)
})

test_that("la case Afficher les valeurs écrit les valeurs de la variable", {
  ind <- completer_ratios(historique_test())
  col <- list(nom = "Testville", strate = "Commune", population = 10)
  etat <- ETAT_EXPLORER_DEFAUT
  html <- as.character(ex_page(ind, NULL, col, etat))
  expect_match(html, "ex-bascule-valeurs", fixed = TRUE)
  expect_no_match(html, "gt-etiquette\"", fixed = TRUE)
  etat[[2]]$valeurs <- TRUE
  html <- as.character(ex_page(ind, NULL, col, etat))
  expect_match(html, ">16,7</text>", fixed = TRUE)        # taux d'épargne 2024, sans unité
})

test_that("le groupe de comparaison se dit « de même taille »", {
  expect_equal(groupe_meme_taille("des communes de 100 000 habitants et plus"), "des communes de même taille")
  expect_equal(groupe_meme_taille("des métropoles de 300 000 habitants et plus"), "des métropoles de même taille")
  expect_equal(groupe_meme_taille("des communes de moins de 100 habitants"), "des communes de même taille")
  expect_equal(groupe_meme_taille(c("x", "des communautés de communes de 15 000 à 25 000 habitants")),
               "des communautés de communes de même taille")
  expect_equal(groupe_meme_taille("des départements"), "des départements")
  expect_equal(groupe_meme_taille(NULL), "des collectivités de même taille")
  expect_equal(moyenne_groupe(data.frame(libelle = "des régions")), "Moyenne des régions")
  expect_equal(nom_groupe(data.frame(libelle = "des communes de 500 à 2 000 habitants")), "Communes de même taille")
})

test_that("une variable d'abord : la seconde s'ajoute sur demande, réglages dans « Affichage »", {
  ind <- completer_ratios(historique_test())
  col <- list(nom = "Testville", strate = "Commune", population = 10)
  html <- as.character(ex_page(ind, NULL, col, ETAT_EXPLORER_INITIAL))
  expect_match(html, "+ comparer à une 2e variable", fixed = TRUE)
  expect_no_match(html, "ex-bloc--2", fixed = TRUE)
  expect_no_match(html, "mbl-en-bref", fixed = TRUE)
  expect_match(html, ">Total</button>", fixed = TRUE)
  expect_match(html, ">Par habitant</button>", fixed = TRUE)
  expect_match(html, "<details class=\"ex-affichage\"", fixed = TRUE)
  expect_match(html, "En 2024, ses dépenses d.{1,5}équipement s.{1,5}élèvent à 0,0.M€, en hausse de 50,0.% par rapport à 2022")   # phrase de lecture
  expect_no_match(html, "échelle de gauche", fixed = TRUE)
  # Deux échelles : la note passe dans la définition du panneau « Comprendre »
  html <- as.character(ex_page(ind, NULL, col, ETAT_EXPLORER_DEFAUT, affichage_ouvert = c(TRUE, FALSE)))
  expect_match(html, "dirfi-section--definition[\\s\\S]*échelle de gauche", perl = TRUE)
  expect_match(html, "<details class=\"ex-affichage\" open", fixed = TRUE)
  expect_match(html, "× Retirer", fixed = TRUE)
  selection <- shiny::reactiveVal(list(siren = "1", nom = "Testville", strate = "Commune"))
  shiny::testServer(
    mod_explorer_server,
    args = list(collectivite_rv = selection,
                charger_historique = function(siren, famille) historique_test(),
                charger_strates = function(siren, famille, exercices) strates_test(),
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10),
                charger_agregats = function(siren, famille) NULL),
    {
      expect_equal(etat()[[2]]$variable, "")
      session$setInputs(ajouter = 1)
      expect_equal(etat()[[2]], ETAT_EXPLORER_DEFAUT[[2]])
    }
  )
})
