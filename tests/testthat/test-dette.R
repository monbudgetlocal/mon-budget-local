test_that("le taux apparent rapporte les intérêts à l'encours moyen", {
  expect_equal(taux_apparent(c(30, 33), c(1000, 1200), 2023:2024), c(3, 3))   # 30/1000 ; 33/1100
  expect_equal(taux_apparent(c(30, 33), c(1000, 1200), c(2020, 2024)), c(3, 2.75))   # année manquante
  expect_true(is.na(taux_apparent(5, 0, 2024)))
})

test_that("les graduations et l'unité s'adaptent aux montants", {
  expect_equal(axe_montant(150e6, "M€"), "150 M€")
  expect_equal(unite_adaptee(c(5e5, 8e5)), "k€")
  expect_equal(unite_adaptee(c(1.5e8, NA)), "M€")
  expect_equal(unite_adaptee(2e10), "Mds€")
  svg <- as.character(graphique_barres(2023:2024,
    list(list(nom = "E", valeurs = c(100e6, 150e6), couleur = "#000"),
         list(nom = "R", valeurs = c(120e6, 110e6), couleur = "#111")),
    points = list(nom = "N", valeurs = c(-20e6, 40e6), couleur = "#222")))
  expect_equal(lengths(regmatches(svg, gregexpr("<rect", svg))), 4)
  expect_equal(lengths(regmatches(svg, gregexpr("<path", svg))), 2)
})

test_that("la part des intérêts rapporte les intérêts aux dépenses de fonctionnement", {
  expect_equal(part_interets(c(20, 28), c(400, 560)), c(5, 5))
  expect_true(is.na(part_interets(5, 0)))
  expect_true(is.na(part_interets(5, NULL)))
})

test_that("la rubrique Dette affiche ses quatre tuiles avec la strate", {
  selection <- shiny::reactiveVal(list(siren = "1", nom = "Testville", strate = "Commune"))
  historique <- data.frame(
    exercice = 2023:2024, epargne_brute = c(100, 80), encours_dette = c(900, 1000),
    capacite_desendettement = c(9, 12.5), emprunts = c(150, 200), capital_rembourse = c(100, 100),
    taux_epargne = c(10, 6.5), taux_epargne_gestion = c(12, 10), epargne_gestion = c(120, 104),
    flux_net_dette = c(50, 100), interets = c(20, 28), drf = c(400, 560), rrf = c(500, 640),
    source = "balance DGFiP"
  )
  strates <- data.frame(exercice = 2023:2024, libelle = "des communes de test", nombre = 12,
                        encours_dette = c(950, 1000), capacite_desendettement = c(7, 8), interets = c(25, 26),
                        drf = c(500, 520), rrf = c(600, 630), capital_rembourse = c(30, 37))
  shiny::testServer(
    mod_dette_server,
    args = list(collectivite_rv = selection,
                charger_historique = function(siren, famille) historique,
                charger_strates = function(siren, famille, exercices) strates,
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10)),
    {
      session$flushReact()
      html <- as.character(output$contenu$html)
      for (t in c("Encours de la dette", "Capacité de désendettement", "Emprunts et remboursements", "Coût et poids de la dette")) {
        expect_match(html, t, fixed = TRUE)
      }
      expect_match(html, "100 €/hab", fixed = TRUE)          # 1 000 € / 10 habitants
      expect_match(html, "12,5 ans en 2024", fixed = TRUE)
      # Encours : interrupteur Total | Par habitant, plus de double échelle
      expect_match(html, "data-vue=\"habitant\"", fixed = TRUE)
      expect_match(html, "sf-vue-bloc--total", fixed = TRUE)
      expect_match(html, "Fin 2024, la dette s'élève à", fixed = TRUE)          # phrase de lecture
      # Coût et poids : part des intérêts et taux apparent masqués au départ
      expect_match(html, "sf-masque-part sf-masque-taux", fixed = TRUE)
      # Légende cliquable : une entrée par famille de séries, plus de cases à cocher
      expect_no_match(html, "sf-bascules", fixed = TRUE)
      for (f in c("part", "taux")) {
        expect_match(html, sprintf("sf-legende-item--bascule\" data-famille=\"%s\"", f), fixed = TRUE)
      }
      expect_match(html, "sf-masque-strate", fixed = TRUE)
      expect_match(html, "Part des intérêts 2024 : 5,0\u00a0%", fixed = TRUE)   # 28 / 560
      expect_match(html, "intérêts = 5,0\u00a0% des dépenses", fixed = TRUE)    # strate : 26 / 520
      expect_match(html, "apparent 2024 : 3,0\u00a0%", fixed = TRUE)   # 28 / 950 = 2,95
      expect_match(html, "gt-point--carre", fixed = TRUE)
      expect_match(html, "gt-serie--taux gt-serie--strate", fixed = TRUE)
      expect_equal(lengths(regmatches(html, gregexpr("gt-mixte", html))), 0)   # plus de double échelle
      expect_no_match(html, "sf-carte--large", fixed = TRUE)                   # tuiles rangées deux à deux
      expect_no_match(html, ">Coût de la dette<", fixed = TRUE)      # fusionnée avec le poids de la dette
      expect_no_match(html, ">Poids de la dette<", fixed = TRUE)
      expect_no_match(html, "Poids de la dette dans les dépenses", fixed = TRUE)   # réservé au mode pro
      expect_match(html, "l'alerte au-delà de 12 ans", fixed = TRUE)
      expect_match(html, "comparée aux 12 communes de test", fixed = TRUE)
      expect_match(html, "aria-label=\"Unité des montants\"", fixed = TRUE)    # sélecteur d'unités
      expect_match(html, "class=\"actif\" aria-pressed=\"true\"[^>]*>M€</button>", perl = TRUE)
      # Moyenne de strate masquée au départ, activable dans l'encours, la capacité, le coût et poids de la dette
      expect_equal(lengths(regmatches(html, gregexpr("+ comparer à la moyenne", html, fixed = TRUE))), 3)
      expect_equal(lengths(regmatches(html, gregexpr("sf-masque-strate", html))), 3)
      expect_match(html, "<g class=\"gt-serie--strate\">", fixed = TRUE)
      # Poids de l'annuité : (100 + 28) / 640 = 20 % en 2024 ; strate (37 + 26) / 630 = 10 %
      expect_match(html, "Poids de l&#39;annuité 2024 : 20,0\u00a0% des recettes", fixed = TRUE)
      expect_match(html, "annuité = 10,0\u00a0% des recettes", fixed = TRUE)
      expect_match(html, "data-famille=\"annuite\"", fixed = TRUE)
      # Tuile Coût et poids de la dette : capital et intérêts masquables, trois courbes
      for (f in c("capital", "interets", "part", "annuite", "taux")) {
        expect_match(html, sprintf("data-famille=\"%s\"", f), fixed = TRUE)
      }
    }
  )
})

test_that("la tuile épargne de gestion / brute (mode pro) signale un écart lourd", {
  ind <- data.frame(exercice = 2023:2024, taux_epargne = c(10, 6.5), taux_epargne_gestion = c(12, 10),
                    epargne_gestion = c(120, 104), epargne_brute = c(100, 80), interets = c(20, 28),
                    resultat_exceptionnel = 0, resultat_financier = -20, source = "balance DGFiP")
  html <- as.character(dt_carte_poids_dette(ind))
  expect_match(html, "Poids de la dette dans les dépenses", fixed = TRUE)
  expect_match(html, "3,5 points · pèse lourd", fixed = TRUE)       # 10 − 6,5 en 2024
  expect_match(html, "data-vue=\"montant\"", fixed = TRUE)
  expect_match(html, "(3,5 points de recettes) · pèse lourd", fixed = TRUE)
})

test_that("le graphique mixte aligne ses deux échelles et regroupe barres et courbes", {
  svg <- as.character(graphique_mixte(
    2023:2025,
    list(list(nom = "a", valeurs = c(1e9, 1.2e9, 1.4e9), couleur = "#000", detail = c("x", "y", "z")),
         list(nom = "b", valeurs = c(9e8, 1e9, 1.1e9), couleur = "#111", detail = c("x", "y", "z"))),
    list(list(nom = "t", valeurs = c(2.5, 2.8, 3.1), couleur = "#222", detail = c("1", "2", "3"))),
    unite = "M€", suffixe = " %"))
  expect_equal(lengths(regmatches(svg, gregexpr("<rect", svg))), 6)
  expect_match(svg, "<g class=\"gt-barres\">", fixed = TRUE)
  expect_match(svg, "<g class=\"gt-courbes\">", fixed = TRUE)
  expect_match(svg, ">1\u00a0500\u00a0M€<", fixed = TRUE)   # échelle de gauche
  expect_match(svg, ">4,5 %<", fixed = TRUE)                 # échelle de droite, même grille
  expect_match(svg, ">0 %<", fixed = TRUE)
})

test_that("les remboursements sont sous l'axe, à la même abscisse que les emprunts", {
  svg <- as.character(graphique_barres(2024, list(
    list(nom = "E", valeurs = 100e6, couleur = "#000", detail = "e"),
    list(nom = "R", valeurs = -80e6, couleur = "#111", detail = "r")), superposees = TRUE))
  x <- regmatches(svg, gregexpr("<rect x=\"[0-9.]+\"", svg))[[1]]
  expect_equal(length(unique(x)), 1)
  expect_match(svg, ">-100\u00a0M€<", fixed = TRUE)          # axe sous zéro
})

test_that("la zone entre deux courbes passe en couleur forte au-delà du seuil", {
  svg <- as.character(graphique_taux(
    2022:2024,
    list(list(nom = "g", valeurs = c(12, 12, 10), couleur = "#000"),
         list(nom = "b", valeurs = c(10, 10, 5), couleur = "#111")),
    ecart = list(series = c(1, 2), seuil = 3, couleur = "clair", couleur_forte = "fort", detail = c("a", "b", "c"))))
  expect_equal(lengths(regmatches(svg, gregexpr("<polygon", svg))), 2)
  expect_match(svg, "fill=\"clair\"", fixed = TRUE)    # 2022-2023 : écart 2
  expect_match(svg, "fill=\"fort\"", fixed = TRUE)     # 2023-2024 : écart moyen 3,5
})

test_that("un écart négatif est signalé comme un résultat exceptionnel ou financier positif", {
  ind <- data.frame(
    exercice = 2016:2017, epargne_brute = c(80, 110), interets = c(5, 4), taux_epargne = c(15.8, 17.6),
    taux_epargne_gestion = c(16.5, 14.3), epargne_gestion = c(84, 90),
    resultat_financier = c(-4, -3.6), resultat_exceptionnel = c(0.2, 1414804), source = "balance DGFiP"
  )
  html <- as.character(dt_carte_poids_dette(ind))
  expect_match(html, "résultat exceptionnel ou financier positif", fixed = TRUE)   # légende
  expect_match(html, "-3,3 points · recettes ponctuelles", fixed = TRUE)
  expect_match(html, "résultat exceptionnel +1,4", fixed = TRUE)                  # bulle 2017
  expect_match(html, "rgba(90, 110, 58, 0.3)", fixed = TRUE)                      # zone verte
})

test_that("quand les courbes se croisent, la zone est coupée au croisement", {
  svg <- as.character(graphique_taux(
    2016:2017,
    list(list(nom = "g", valeurs = c(16.5, 14.3), couleur = "#000"),
         list(nom = "b", valeurs = c(15.8, 17.6), couleur = "#111")),
    ecart = list(series = c(1, 2), seuil = 3, couleur = "clair", couleur_forte = "fort",
                 couleur_negative = "vert", detail = c("a", "b"))))
  expect_equal(lengths(regmatches(svg, gregexpr("<polygon", svg))), 2)
  expect_match(svg, "fill=\"clair\"", fixed = TRUE)   # 2016 : écart +0,7
  expect_match(svg, "fill=\"vert\"", fixed = TRUE)    # 2017 : écart -3,3
})

test_that("le calendrier électoral dépend de la strate", {
  expect_equal(names(annees_electorales("Commune")), c("2008", "2014", "2020", "2026"))
  expect_equal(names(annees_electorales("Département")), c("2008", "2011", "2015", "2021", "2028"))
  expect_equal(names(annees_electorales("Région")), c("2010", "2015", "2021", "2028"))
  expect_equal(annees_electorales("Autre"), character())
  svg <- as.character(graphique_taux(2012:2016, list(list(nom = "a", valeurs = 1:5, couleur = "#000")),
                                     reperes = annees_electorales("Commune")))
  expect_equal(lengths(regmatches(svg, gregexpr("gt-repere\"", svg))), 1)   # 2014 seulement
  expect_match(svg, ">Municipales<", fixed = TRUE)
})

test_that("la période restreint les graphiques et les années électorales s'affichent à la demande", {
  selection <- shiny::reactiveVal(list(siren = "1", nom = "Testville", strate = "Commune"))
  historique <- data.frame(
    exercice = 2012:2016, epargne_brute = 100, encours_dette = c(900, 950, 1000, 980, 960),
    capacite_desendettement = 9.5, emprunts = 100, capital_rembourse = 90, flux_net_dette = 10,
    interets = c(30, 31, 32, 30, 29), taux_epargne = 12, taux_epargne_gestion = 14, epargne_gestion = 115,
    resultat_financier = -30, resultat_exceptionnel = 0, source = "balance DGFiP"
  )
  shiny::testServer(
    mod_dette_server,
    args = list(collectivite_rv = selection,
                charger_historique = function(siren, famille) historique,
                charger_strates = function(siren, famille, exercices) NULL,
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10)),
    {
      session$flushReact()
      html <- as.character(output$contenu$html)
      expect_match(html, "<option value=\"2012\" selected>2012</option>", fixed = TRUE)   # période en pastille
      expect_no_match(html, "dt-elections", fixed = TRUE)

      session$setInputs(debut = 2014)
      html <- as.character(output$contenu$html)
      expect_match(html, "<option value=\"2014\" selected>2014</option>", fixed = TRUE)
      expect_no_match(html, "Dette fin 2013", fixed = TRUE)    # plus de point pour 2013
      session$setInputs(fin = 2013)                    # fin avant début : remise dans l'ordre
      expect_equal(socle$periode(), c(2013L, 2014L))

      session$setInputs(elections = TRUE)
      html <- as.character(output$contenu$html)
      expect_match(html, "sf-grille dt-elections", fixed = TRUE)
      expect_match(html, ">Municipales<", fixed = TRUE)
    }
  )
})

test_that("la tuile Coût et poids de la dette empile capital et intérêts", {
  ind <- data.frame(exercice = 2023:2024, capital_rembourse = c(90e3, 100e3), interets = c(20e3, 28e3),
                    drf = c(400e3, 560e3), rrf = c(500e3, 640e3), taux_apparent = c(2.5, 3),
                    source = "balance DGFiP")
  html <- as.character(dt_carte_cout_poids(ind, NULL, list(population = 10), unite = "k€"))
  expect_match(html, "Coût et poids de la dette", fixed = TRUE)
  expect_match(html, "Annuité 128\u00a0k€ (capital + intérêts)", fixed = TRUE)   # 100 + 28
  expect_match(html, "Poids de l&#39;annuité 2024 : 20,0\u00a0%", fixed = TRUE)  # 128 / 640
  expect_match(html, "Part des intérêts 2024 : 5,0\u00a0%", fixed = TRUE)        # 28 / 560
  expect_match(html, "Taux d&#39;intérêt apparent 2024 : 3,0\u00a0%", fixed = TRUE)
  expect_match(html, "2\u00a0800\u00a0€/hab", fixed = TRUE)                      # 28 000 € / 10 hab
  # Intérêts posés sur le capital, prêts à redescendre quand le capital est masqué
  y <- as.numeric(regmatches(html, gregexpr("(?<=<rect x=\"[0-9.]{1,6}\" y=\")[0-9.]+", html, perl = TRUE))[[1]])
  expect_lt(y[4], y[2])
  expect_equal(lengths(regmatches(html, gregexpr("--descente:", html, fixed = TRUE))), 2)
  expect_match(html, "<g class=\"gt-serie--capital\">", fixed = TRUE)
  expect_no_match(html, "+ comparer à la moyenne", fixed = TRUE)                   # pas de strate
})
