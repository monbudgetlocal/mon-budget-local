test_that("le graphique trace une courbe par série, avec un point par exercice", {
  svg <- as.character(graphique_taux(
    2021:2025,
    list(list(nom = "A", valeurs = c(12, 14, NA, 9, 7), couleur = "#000"),
         list(nom = "B", valeurs = c(15, 16, 18, 12, 10), couleur = "#111")),
    zones = list(list(de = -100, a = 10, couleur = "red", libelle = "alerte"))
  ))
  expect_equal(lengths(regmatches(svg, gregexpr("<polyline", svg))), 2)
  expect_equal(lengths(regmatches(svg, gregexpr("<circle", svg))), 4 + 5)   # NA sauté
  expect_match(svg, "data-info=\"alerte\"", fixed = TRUE)
  expect_match(svg, ">2025<", fixed = TRUE)
  expect_match(svg, ">20 %<", fixed = TRUE)
})

test_that("la rubrique affiche les deux taux sur tout l'historique", {
  selection <- shiny::reactiveVal(NULL)
  historique <- data.frame(
    exercice = 2022:2024, rrf = c(1000, 1100, 1200), drf = c(850, 980, 1110), epargne_brute = c(150, 120, 90),
    taux_epargne = c(15, 10.9, 7.5), epargne_gestion = c(180, 150, 120),
    taux_epargne_gestion = c(18, 13.6, 10), capital_rembourse = c(50, 60, 120),
    depenses_equipement = c(150, 200, 250), subventions_equipement = c(50, 0, 50),
    personnel = c(400, 450, 500), interets = c(20, 22, 24), encours_dette = c(500, 600, 700),
    capacite_desendettement = c(3.3, 5, 7.8), emprunts = c(0, 50, 100),
    recettes_investissement = c(30, 30, 30), fctva = c(10, 10, 10), dotations_investissement = c(10, 10, 10),
    source = c("OFGL", "balance DGFiP", "balance DGFiP")
  )
  strates <- data.frame(exercice = 2022:2024, libelle = "des communes de test", rrf = c(100, 100, 100),
                        drf = c(85, 86, 87), epargne_brute = c(15, 14, 13), capital_rembourse = c(7, 7, 7),
                        investissement = c(20, 20, 20), personnel = c(40, 41, 42), interets = 2,
                        capacite_desendettement = c(6, 6, 6), ofgl_fonds_roulement = c(10, 10, 10))
  shiny::testServer(
    mod_sante_financiere_server,
    args = list(collectivite_rv = selection,
                charger_historique = function(siren, famille) historique,
                charger_strates = function(siren, famille, exercices) strates,
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10)),
    {
      expect_match(as.character(output$contenu$html), "Choisissez une collectivité")
      selection(list(siren = "1", nom = "Testville", strate = "Commune"))
      session$flushReact()
      html <- as.character(output$contenu$html)
      expect_match(html, "Épargne brute</h3>", fixed = TRUE)
      expect_false(grepl("pargne de gestion", html))
      expect_match(html, "7,5 % en 2024", fixed = TRUE)
      expect_false(grepl("10,0 % en 2024", html, fixed = TRUE))
      expect_match(html, "OFGL pour 2022)", fixed = TRUE)
      expect_match(html, "épargne brute 2023 : 10,9", fixed = TRUE)
      # Épargne nette : (90 − 120) / 1 200 = −2,5 % en 2024 ; strate (13 − 7) / 100 = 6 %
      expect_match(html, "Taux d&#39;épargne nette", fixed = TRUE)
      expect_match(html, "-2,5\u00a0% en 2024", fixed = TRUE)
      expect_match(html, "Moyenne des communes de test 2024 : 6,0\u00a0%", fixed = TRUE)
      # R7 : (1 110 + 120) / 1 200 = 102,5 %
      expect_match(html, "102,5\u00a0% en 2024", fixed = TRUE)
      # Autofinancement : −30 / 300 = −10 % ; strate 6 / 20 = 30 %
      expect_match(html, "Financement de l.{1,5}investissement")
      # Sur 100 € investis en 2024 : épargne nette −30 → l'emprunt (100) en couvre d'abord le remboursement
      expect_match(html, "Sur 100 € investis en 2024, 0 € proviennent de l'épargne, 7 € des subventions et dotations, 3 € des cessions et autres recettes, 23 € de l'emprunt et 67 € des réserves", fixed = TRUE)
      expect_match(html, "une partie de l'emprunt a financé ce remboursement", fixed = TRUE)
      expect_match(html, "Années électorales", fixed = TRUE)
      # Épargne nette, R7 et financement : moyenne de strate activable
      # Capacité, épargne nette, R7, rigidité, évolution
      expect_equal(lengths(regmatches(html, gregexpr("+ comparer à la moyenne", html, fixed = TRUE))), 5)
      expect_match(html, "Capacité de désendettement", fixed = TRUE)
      expect_match(html, "7,8 ans en 2024", fixed = TRUE)
      expect_match(html, "Rigidité des dépenses 2024 : 47,2\u00a0%", fixed = TRUE)     # (500 + 24) / 1 110
      expect_match(html, "Dépenses de fonctionnement 2024 : +13,3\u00a0% sur un an", fixed = TRUE)   # 1 110 / 980
      expect_match(html, "les dépenses augmentent plus vite que les recettes", fixed = TRUE)          # +13,3 contre +9,1
      expect_no_match(html, "fonds de roulement fin", ignore.case = TRUE)   # tuile réservée au mode pro
      # En bref, quatre tuiles essentielles, puis « Pour aller plus loin »
      expect_no_match(html, "sf-cascade", fixed = TRUE)
      expect_match(html, "sf-voyant--", fixed = TRUE)
      expect_equal(lengths(regmatches(html, gregexpr("class=\"sf-voyant ", html))), 3)
      # Un feu tricolore par voyant, une seule lampe allumée (au plus)
      expect_equal(lengths(regmatches(html, gregexpr("class=\"sf-feu\"", html))), 3)
      expect_lte(lengths(regmatches(html, gregexpr("sf-feu-allume", html))), 3)
      expect_match(html, "aria-label=\"Feu (vert|orange|rouge|éteint)")
      positions <- sapply(c("mbl-en-bref", "Épargne brute</h3>", "Capacité de désendettement",
                            "Financement de l", "Pour aller plus loin", "Taux d&#39;épargne nette"),
                          function(m) regexpr(m, html, fixed = TRUE))
      expect_true(all(positions > 0))
      expect_false(is.unsorted(positions))
      expect_no_match(html, "class=\"sf-chapitre\"", fixed = TRUE)
      # Tuiles en demi-largeur, rangées deux à deux
      expect_no_match(html, "sf-carte--large", fixed = TRUE)
      expect_match(html, "sf-legende-item sf-legende--strate", fixed = TRUE)
      session$setInputs(debut = 2023)
      html <- as.character(output$contenu$html)
      expect_match(html, "<option value=\"2023\" selected>2023</option>", fixed = TRUE)
      expect_no_match(html, "OFGL pour 2022", fixed = TRUE)
    }
  )
})

test_that("la tuile fonds de roulement, réservée au mode pro, reste fonctionnelle", {
  ind <- data.frame(exercice = 2022:2024, drf = c(850, 980, 1110), ofgl_fonds_roulement = c(100, 150, 222))
  st <- data.frame(exercice = 2022:2024, drf = c(85, 86, 87), ofgl_fonds_roulement = c(10, 10, 10))
  html <- as.character(sf_carte_fonds_roulement(ind, st, "Testville"))
  expect_match(html, "73 jours de dépenses de fonctionnement", fixed = TRUE)   # 365 × 222 / 1 110
  expect_match(html, "Moyenne des collectivités de même taille fin 2024 : 42 jours", fixed = TRUE)  # 365 × 10 / 87
})

test_that("une tuile en pleine largeur porte un dessin allongé et un dessin habituel", {
  dessiner <- function(largeur, hauteur) shiny::tags$svg(viewBox = sprintf("0 0 %d %d", largeur, hauteur))
  expect_match(as.character(graphique_deux_formats(dessiner)), "0 0 760 270", fixed = TRUE)
  html <- as.character(graphique_deux_formats(dessiner, large = TRUE))
  expect_match(html, "class=\"gf-large\">\\s*<svg viewBox=\"0 0 1100 320\"")
  expect_match(html, "class=\"gf-etroit\">\\s*<svg viewBox=\"0 0 760 270\"")
})

test_that("sur 100 € investis, les parts font 100 et la mise en réserve est signalée", {
  f <- financement_sur_100(data.frame(investissement = 200, epargne_brute = 150, capital_rembourse = 50,
                                      fctva = 20, dotations_investissement = 30, recettes_investissement = 60,
                                      emprunts = 80))
  # épargne 100, subventions 50, autres 10, emprunt 80 : 240 > 200 → 40 mis en réserve
  expect_equal(sum(f$part), 100, tolerance = 0.2)
  expect_equal(f$montant[f$id == "reserves"], 0)
  expect_equal(attr(f, "mis_en_reserve"), 40)
  expect_false(attr(f, "epargne_negative"))
})

test_that("les phrases suivent la charte rédactionnelle", {
  esp <- function(x) gsub("\u00a0", " ", x)   # espaces insécables de format_pct()
  expect_equal(esp(format_annees(c(1.8, 2, 12))), c("1,8 an", "2,0 ans", "12,0 ans"))
  expect_equal(strate_pluriel("Intercommunalité"), "intercommunalités")
  expect_equal(esp(sf_phrase_ciseaux(2025, -35.7, -7.8)),
               paste("En 2025, ses dépenses de fonctionnement ont reculé de 35,7 % et ses recettes de 7,8 %.",
                     "Les dépenses baissant davantage que les recettes, l'épargne brute progresse."))
  expect_equal(esp(sf_phrase_ciseaux(2025, 2.8, -0.01)),
               paste("En 2025, ses dépenses de fonctionnement ont progressé de 2,8 % et ses recettes sont restées stables.",
                     "Cet écart défavorable réduit l'épargne brute."))
  expect_match(esp(sf_phrase_ciseaux(2025, 3, 1)), "et ses recettes de 1,0 %. Les dépenses progressant plus vite", fixed = TRUE)
  expect_equal(esp(sf_phrase_evolution(c(10, 12.31), 2017:2018, "Elle")), " Elle a progressé de 23,1 % depuis 2017.")
  ind <- data.frame(exercice = 2018:2025, rigidite = c(16.4, rep(NA, 6), 16.7))
  expect_equal(esp(sf_analyse_ratio(ind, "rigidite", "les intérêts représentent", "des dépenses")),
               "En 2025, les intérêts représentent 16,7 % des dépenses, contre 16,4 % en 2018.")
})
