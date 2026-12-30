# Balance normalisée minimale (budget principal, opérations réelles)
reel <- function(compte, sens, montant, exercice = 2024L, operation = "reel") {
  data.frame(siren = "1", exercice = exercice, budget = "b", type_budget = "principal",
             libelle_budget = "B", nomenclature = "M57", compte = compte,
             operation = operation, sens = sens, montant = montant, source = "test",
             stringsAsFactors = FALSE)
}

balance_ve <- function(exercice = 2024L, recettes = 1000) {
  rbind(
    reel("73111", "credit", recettes * 0.6, exercice),  # impôts locaux
    reel("7398", "debit", 10, exercice),                # reversement (739)
    reel("7588", "credit", 10, exercice),               # compense, RRF inchangées
    reel("7411", "credit", recettes * 0.4, exercice),   # DGF
    reel("6411", "debit", 500, exercice),
    reel("6419", "credit", 20, exercice),               # atténuation de charges
    reel("6068", "debit", 300, exercice),
    reel("2313", "debit", 150, exercice),
    reel("2041512", "debit", 50, exercice),
    reel("1641", "debit", 40, exercice),
    reel("1641", "credit", 1200, exercice, "sortie")
  )
}

test_that("les indicateurs de la vue d'ensemble suivent les définitions OFGL", {
  i <- indicateurs_vue_ensemble(balance_ve())
  expect_equal(i$rrf, 1000)
  expect_equal(i$drf, 780)                 # 500 + 300 − 20
  expect_equal(i$epargne_brute, 220)
  expect_equal(i$taux_epargne, 22)
  expect_equal(i$personnel, 480)
  expect_equal(i$dgf, 400)
  expect_equal(i$impots_taxes, 590)
  expect_equal(i$investissement, 200)
  expect_equal(i$capacite_desendettement, round(1200 / 220, 2))
})

test_that("les dix ratios réglementaires se calculent par habitant ou en part", {
  i <- indicateurs_vue_ensemble(balance_ve())
  r <- ratios_reglementaires(i, population = 10)
  expect_equal(r$code, paste0("R", 1:10))
  expect_equal(r$valeur[r$code == "R1"], 78)
  expect_equal(r$valeur[r$code == "R5"], 40)
  expect_equal(r$valeur[r$code == "R7"], 100 * (780 + 40) / 1000)
  expect_equal(r$valeur[r$code == "R10"], 22)
  expect_true(all(is.na(ratios_reglementaires(i, NA)$valeur[1:5])))
})

test_that("les seuils d'alerte dépendent de l'indicateur et de la strate", {
  expect_equal(niveau_alerte(16, "taux_epargne"), "bon")
  expect_equal(niveau_alerte(12, "taux_epargne"), "vigilance")
  expect_equal(niveau_alerte(8, "taux_epargne"), "alerte")
  expect_equal(niveau_alerte(9.5, "desendettement", "Département"), "vigilance")
  expect_equal(niveau_alerte(9.5, "desendettement", "Commune"), "vigilance")
  expect_equal(niveau_alerte(8.5, "desendettement", "Commune"), "bon")
  expect_equal(niveau_alerte(13, "desendettement", "Région"), "alerte")
  expect_true(is.na(niveau_alerte(NA, "desendettement")))
})

test_that("les montants s'écrivent à la française", {
  expect_equal(format_meuros(1432771010.28), "1 432,8 M€")
  expect_equal(format_euros(1629.6), "1 630 €")
  expect_equal(format_pct(11.14), "11,1 %")
  expect_equal(format_nombre(NA), "–")
  expect_equal(format_montant(1432771010.28), "1\u00a0432,8\u00a0M€")
  expect_equal(format_montant(1432771010.28, "k€"), "1\u00a0432\u00a0771\u00a0k€")
  expect_equal(format_montant(1432771010.28, "Mds€"), "1,43\u00a0Mds€")
})

test_that("la vue d'ensemble navigue d'année en année et renvoie vers les rubriques", {
  # Balance 2023-2025 ; 2022 seulement dans l'OFGL (sans impôts locaux)
  charger <- function(siren, famille) {
    historique_vue_ensemble(
      siren, famille, charger_population = function(siren, famille) NULL,
      charger_balances = function(siren, famille, exercices) {
        do.call(rbind, lapply(2023:2025, function(an) balance_ve(an, 1000 + an - 2023)))
      },
      charger_ofgl = function(siren, famille, exercices) {
        x <- indicateurs_vue_ensemble(balance_ve(2022L))
        x$source <- "OFGL"
        x
      })
  }
  selection <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_vue_ensemble_server,
    args = list(collectivite_rv = selection, charger_historique = charger,
                charger_balance_fonction = function(siren, an) stop("hors ligne"),
                charger_strate = function(siren, famille, an) {
                  if (an == 2025) return(NULL)   # strate pas encore publiée
                  list(libelle = "des communes de test", nombre = 12,
                       indicateurs = indicateurs_strate(list(par_habitant = c(
                         rrf = 120, drf = 100, epargne_brute = 20, personnel = 50, dgf = 30, impots_taxes = 70,
                         depenses_equipement = 25, subventions_equipement = 5,
                         encours_dette = 90, capital_rembourse = 8))))
                },
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10)),
    {
      expect_match(as.character(output$contenu$html), "Choisissez une collectivité")

      selection(list(siren = "1", nom = "Testville", strate = "Commune"))
      session$flushReact()
      expect_equal(annee(), 2025L)           # dernière année disponible par défaut
      html <- as.character(output$contenu$html)
      expect_match(html, "Testville")
      expect_match(html, "Exercice 2025")
      expect_match(html, "Non disponible")   # pas de balance par fonction

      expect_no_match(html, "ratios réglementaires", fixed = TRUE)   # retirés de la vue d'ensemble
      expect_match(html, "Comprendre cette tuile")      # panneaux « Comprendre »

      session$setInputs(nav = -1)
      expect_equal(annee(), 2024L)
      html <- as.character(output$contenu$html)
      expect_match(html, "comparée aux 12 communes de test", fixed = TRUE)
      expect_match(html, "Moyenne des communes de test : 120 €/hab", fixed = TRUE)
      expect_no_match(html, "ve-notion", fixed = TRUE)                       # plus de surtitre technique
      expect_match(html, "<b>Recettes de fonctionnement</b>", fixed = TRUE)  # la notion ouvre la définition
      expect_no_match(html, "mbl-en-bref", fixed = TRUE)
      expect_no_match(html, "de personnel", fixed = TRUE)
      expect_match(html, "Combien perçoit-elle pour fonctionner\u00a0?</h3>", fixed = TRUE)   # question en titre
      session$setInputs(nav = -1)
      session$setInputs(nav = -1)            # 2022 : agrégats OFGL
      expect_equal(annee(), 2022L)
      html <- as.character(output$contenu$html)
      expect_match(html, "Source : Observatoire des finances et de la gestion publique locales", fixed = TRUE)   # chiffres et strate OFGL
      expect_match(html, "Chiffres 2022 : agrégats OFGL", fixed = TRUE)
      expect_match(html, "Que rapportent les impôts et taxes\u00a0?</h3>", fixed = TRUE)
      session$setInputs(nav = -1)            # 2021 : rien, on reste en 2022
      expect_equal(annee(), 2022L)

      session$setInputs(choix = 2025)        # menu déroulant
      expect_equal(annee(), 2025L)
      session$setInputs(choix = 2019)        # hors des exercices chargés : ignoré
      expect_equal(annee(), 2025L)

      expect_match(as.character(output$contenu$html), "\u00a0M€")   # M€ par défaut
      session$setInputs(unite = "k€")
      expect_match(as.character(output$contenu$html), "\u00a0k€")
      session$setInputs(unite = "€/an")                              # inconnue : ignorée
      expect_equal(unite(), "k€")

      expect_no_match(as.character(output$contenu$html), "Voir les évolutions du budget dans le temps")

      session$setInputs(aller = "dette")
      expect_equal(session$returned$aller_a()$rubrique, "dette")
    }
  )
})

test_that("les indicateurs de strate se déduisent des moyennes par habitant", {
  i <- indicateurs_strate(list(par_habitant = c(
    rrf = 200, drf = 150, epargne_brute = 50, personnel = 75, dgf = 20, impots_taxes = 90,
    depenses_equipement = 30, subventions_equipement = 10, encours_dette = 300,
    capital_rembourse = 20)))
  expect_equal(i$taux_epargne, 25)
  expect_equal(i$capacite_desendettement, 6)
  expect_equal(i$investissement, 40)
  r <- ratios_reglementaires(as.data.frame(i), 1)
  expect_equal(r$valeur[r$code %in% c("R1", "R6", "R7")], c(150, 50, 85))
})

test_that("l'historique prend la balance d'abord, l'OFGL pour les autres années", {
  demandees <- NULL
  h <- historique_vue_ensemble(
    "1", "departements", charger_population = function(siren, famille) NULL,
    charger_balances = function(siren, famille, exercices) {
      do.call(rbind, lapply(2019:2020, balance_ve))
    },
    charger_ofgl = function(siren, famille, exercices) {
      demandees <<- exercices
      x <- indicateurs_vue_ensemble(balance_ve(2018L))
      x$source <- "OFGL"
      x
    })
  expect_equal(h$exercice, 2018:2020)
  expect_equal(h$source, c("OFGL", "balance DGFiP", "balance DGFiP"))
  expect_false(any(c(2019, 2020) %in% demandees))
  expect_true(2012 %in% demandees)
})

test_that("la source affichée dépend de ce que montre l'exercice", {
  expect_equal(ve_sources("balance DGFiP", TRUE, FALSE, 2015)$titre, "Source : balance DGFiP")
  expect_equal(ve_sources("OFGL", FALSE, TRUE, 2015)$titre, "Source : OFGL")
  expect_equal(ve_sources("balance DGFiP", TRUE, TRUE, 2024)$titre, "Sources : balance DGFiP et OFGL")
  expect_equal(ve_sources("OFGL", TRUE, FALSE, 2015)$titre, "Sources : balance DGFiP et OFGL")
  expect_match(ve_sources("OFGL", FALSE, FALSE, 2013)$detail, "chiffres 2013 : agrégats OFGL")
})

test_that("la pastille de strate dit l'écart sans jugement", {
  txt <- function(...) as.character(ve_pastille_strate(...))
  expect_match(txt(80, 100, "Moyenne : 100"), "20 % de moins que la moyenne des collectivités de même taille")
  expect_match(txt(130, 100, "m"), "30 % de plus que la moyenne des collectivités de même taille")
  expect_match(txt(101, 100, "m"), "Proche de la moyenne des collectivités de même taille")
  expect_match(txt(9.2, 12.4, "m", "points"), "3,2 pts sous la moyenne des collectivités de même taille")
  expect_match(txt(7.5, 5, "m", "ans"), "2,5 ans de plus que la moyenne des collectivités de même taille")
  expect_match(txt(80, 100, "Moyenne de la strate : 100 €/hab"),
               'title="Moyenne de la strate : 100 €/hab"', fixed = TRUE)
  expect_null(ve_pastille_strate(80, NA, "m"))
  expect_null(ve_pastille_strate(80, NULL, "m"))
})

test_that("l'accord suit la valeur arrondie", {
  expect_match(as.character(ve_pastille_strate(6.03, 8, "m", "ans")), "2,0 ans de moins")
})
