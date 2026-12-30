# Rubrique « Comparer » (R/comparaison.R, R/mod_comparer.R)

montants_test <- function(sirens, noms, pop, facteur) {
  data.frame(siren = sirens, nom = noms, population = pop,
             rrf = 1000 * pop * facteur, drf = 900 * pop * facteur, epargne_brute = c(100, 150, 200, 50, -10) * pop,
             personnel = 500 * pop * facteur, impots_taxes = 600 * pop * facteur,
             depenses_equipement = 200 * pop, subventions_equipement = 20 * pop,
             encours_dette = 1000 * pop, stringsAsFactors = FALSE)
}

test_that("indicateurs comparés : montants par habitant et ratios", {
  m <- montants_test(as.character(1:5), LETTERS[1:5], c(10, 20, 40, 80, 160), c(1, 1.1, 1.2, 1.3, 1.4))
  ind <- indicateurs_comparaison(m)
  expect_equal(ind$drf_hab[1], 900)
  expect_equal(ind$investissement_hab[2], 220)
  expect_equal(ind$taux_epargne[1], 10)
  expect_equal(ind$capacite[1], 10)
  expect_true(is.na(ind$capacite[5]))        # épargne brute négative
  # Montant absent (non publié par l'OFGL) = 0
  m$subventions_equipement[3] <- NA
  expect_equal(indicateurs_comparaison(m)$investissement_hab[3], 200)
})

test_that("position dans le groupe : quartiles et centile", {
  p <- position_dans_groupe(c(1:9, NA), 7.5)
  expect_equal(p$n, 9)
  expect_equal(p$mediane, 5)
  expect_equal(p$centile, 100 * 7 / 9)
  expect_equal(position_dans_groupe(1:4, 2)$centile, 100 * 1.5 / 4)   # ex aequo pour moitié
  expect_equal(position_dans_groupe(numeric(), 2)$n, 0)
})

test_that("montants OFGL passés au format large, budgets principaux sommés", {
  lignes <- data.frame(siren = c("1", "1", "2", "2"), nom = c("A", "A", "B", "B"),
                       agregat = c("Epargne brute", "Encours de dette", "Epargne brute", "Epargne brute"),
                       montant = c("10", "50", "3", "4"), ptot = "100", stringsAsFactors = FALSE)
  m <- montants_par_collectivite(lignes)
  expect_equal(m$epargne_brute, c(10, 7))
  expect_equal(m$encours_dette, c(50, NA))
  expect_equal(m$population, c(100, 100))
  expect_equal(nrow(montants_par_collectivite(lignes[0, ])), 0)
})

test_that("groupes proposés et filtres OFGL", {
  expect_named(groupes_comparaison("communes"), c("strate", "departement", "interco"))
  expect_named(groupes_comparaison("regions"), c("strate", "statut"))
  # Départements : strates de population OFGL
  dep <- data.frame(exercice = 2025, nom = "Gironde", dep_tranche_population = "4", reg_code = "75",
                    reg_name = "Nouvelle-Aquitaine", outre_mer = "Non")
  expect_named(groupes_disponibles("departements", dep), c("strate", "taille", "region"))
  g <- definir_groupe("taille", "departements", dep)
  expect_equal(g$filtre, "dep_tranche_population='4'")
  expect_equal(g$libelle, "des départements de 1 000 000 habitants et plus")
  expect_null(definir_groupe("taille", "regions", data.frame(exercice = 2025, outre_mer = "Non")))
  profil <- data.frame(exercice = 2025, nom = "Marseille", tranche_population = "10", dep_code = "13",
                       dep_name = "Bouches-du-Rhône", epci_code = "200054807",
                       epci_name = "Métropole d'Aix-Marseille-Provence", outre_mer = "Non", touristique = "Oui")
  g <- definir_groupe("strate", "communes", profil)
  expect_equal(g$filtre, "tranche_population='10'")
  expect_equal(g$libelle, "des communes de 100 000 habitants et plus")
  g <- definir_groupe("interco", "communes", profil)
  expect_equal(g$filtre, "epci_code='200054807'")
  expect_match(g$libelle, "même intercommunalité (Métropole d'Aix-Marseille-Provence)", fixed = TRUE)
  g <- definir_groupe("choix", "communes", profil, c("1", "2"))
  expect_equal(g$filtre, "siren in ('1','2')")
  expect_null(g$cle)                                   # liste choisie : pas de cache
  expect_null(definir_groupe("interco", "communes", transform(profil, epci_code = "")))
  # Précautions : intégration intercommunale, Paris-Lyon-Marseille, tourisme, tailles mêlées
  p <- precautions_comparaison("communes", "211300553", profil, "interco",
                               data.frame(siren = c("211300553", "x"), population = c(870000, 130)))
  expect_length(p, 5)                                  # dont « ne compte que 2 collectivités »
  expect_match(p[2], "Paris, Lyon et Marseille", fixed = TRUE)
  expect_match(p[4], "de 130 à 870\u00a0000 habitants", fixed = TRUE)
  expect_length(precautions_comparaison("communes", "x", transform(profil, touristique = "Non"), "strate",
                                        data.frame(siren = as.character(1:8), population = 10)), 1)
})

test_that("voisins de taille la plus proche", {
  ind <- data.frame(siren = as.character(1:5), population = c(100, 900, 1100, 5000, NA))
  expect_equal(voisins_population(ind, "2", 900, 2), c("3", "4"))   # écart relatif (log)
})

test_that("module Comparer : réglettes, face-à-face, choix libre", {
  ref <- data.frame(siren = as.character(1:5), nom = c("Alpha", "Bêta", "Gamma", "Delta", "Epsilon"),
                    strate = "Commune", famille_dgfip = "communes", population = c(10, 20, 40, 80, 160),
                    complement = NA_character_, stringsAsFactors = FALSE)
  ref$nom_normalise <- normaliser_texte(ref$nom)
  selection <- shiny::reactiveVal(list(siren = "3", nom = "Gamma", strate = "Commune"))
  profil <- data.frame(exercice = 2024:2025, nom = "Gamma", tranche_population = "10", dep_code = "13",
                       dep_name = "Bouches-du-Rhône", epci_code = "200054807", epci_name = "Métropole test",
                       outre_mer = "Non", touristique = "Non")
  montants <- montants_test(as.character(1:5), ref$nom, ref$population, c(1, 1.1, 1.2, 1.3, 1.4))
  groupes_demandes <- list()
  shiny::testServer(
    mod_comparer_server,
    args = list(collectivite_rv = selection,
                charger_profil = function(siren, famille) profil,
                charger_groupe = function(famille, groupe, exercice) {
                  groupes_demandes[[length(groupes_demandes) + 1]] <<- groupe
                  if (is.null(groupe$cle)) montants[montants$siren %in% c("3", "1"), ] else montants
                },
                charger_series = function(sirens, famille) {
                  s <- rbind(transform(montants, exercice = 2024L), transform(montants, exercice = 2025L))
                  indicateurs_comparaison(s[s$siren %in% sirens, ])
                },
                reference = function() ref),
    {
      session$flushReact()
      html <- as.character(output$contenu$html)
      for (t in c("Où se situe-t-elle ?", "Face à face", "À garder en tête", "Même taille", "Même intercommunalité",
                  "Mon choix", "cmp-regle-bande", "cmp-regle-mediane")) {
        expect_match(html, t, fixed = TRUE)
      }
      expect_match(html, "comparée aux communes de 100 000 habitants et plus", fixed = TRUE)
      # Gamma : 1 080 €/hab de dépenses, au-dessus de Alpha et Bêta, sous Delta et Epsilon
      expect_match(html, "Gamma est au milieu du groupe (médiane de 1\u00a0080 €)", fixed = TRUE)
      # Taux d'épargne : Gamma (200 / 1 200 = 16,7 %) au-dessus des quatre autres
      # (phrase complète au survol, phrase courte sous la réglette)
      expect_match(html, "Gamma épargne une plus grande part de ses recettes que l.{1,5}ensemble des autres communes")
      expect_match(html, "Au-dessus de toutes les autres communes de même taille", fixed = TRUE)
      expect_no_match(html, "cmp-regle-question", fixed = TRUE)
      expect_no_match(html, "mbl-en-bref", fixed = TRUE)      # En bref réservé à Santé financière
      # Capacité : seuils ANAFI en fond (épargne 200 €/hab, dette 1 000 € : 5 ans, zone bonne)
      expect_match(html, "linear-gradient", fixed = TRUE)
      # Face-à-face : Gamma et ses trois voisins de taille
      expect_match(html, "cmp-face-moi", fixed = TRUE)
      expect_no_match(html, "ve-courbe", fixed = TRUE)            # plus de mini-courbes
      expect_equal(length(gregexpr("class=\"cmp-face-courbe\"", html)[[1]]), 7)
      for (n in c("Bêta", "Delta", "Alpha")) expect_match(html, n, fixed = TRUE)
      expect_no_match(html, ">Epsilon<", fixed = TRUE)    # le plus éloigné en taille

      # Mon choix : invitation, puis ajout d'une collectivité
      session$setInputs(groupe = "choix")
      html <- as.character(output$contenu$html)
      expect_match(html, "Ajoutez jusqu'à 4 collectivités", fixed = TRUE)
      session$setInputs(recherche = "alp")
      session$elapse(300)
      expect_match(as.character(output$suggestions$html), "Alpha", fixed = TRUE)
      session$setInputs(ajouter = "1")
      html <- as.character(output$contenu$html)
      expect_match(html, "cmp-puce", fixed = TRUE)
      expect_match(html, "Gamma arrive", fixed = TRUE)
      expect_match(utils::tail(groupes_demandes, 1)[[1]]$filtre, "siren in ('3','1')", fixed = TRUE)
      session$setInputs(retirer = "1")
      expect_match(as.character(output$contenu$html), "Ajoutez jusqu'à 4 collectivités", fixed = TRUE)

      # Exercice précédent
      session$setInputs(groupe = "strate", nav = -1)
      expect_match(as.character(output$contenu$html), "en 2024", fixed = TRUE)
    }
  )
})

test_that("intercommunalités : type et taille, croisés ou non, département et région", {
  expect_named(groupes_comparaison("gfp"), c("strate", "nature", "taille", "departement", "region"))
  profil <- data.frame(exercice = 2025, nom = "AMP", nat_juridique = "M", gfp_tranche_population = "5",
                       dep_code = "13", dep_name = "Bouches-du-Rhône", reg_code = "93",
                       reg_name = "Provence-Alpes-Côte d'Azur", outre_mer = "Non")
  g <- definir_groupe("strate", "gfp", profil)
  expect_equal(g$filtre, c("nat_juridique='M'", "gfp_tranche_population='5'"))
  expect_equal(g$libelle, "des métropoles de 300 000 habitants et plus")
  g <- definir_groupe("nature", "gfp", profil)
  expect_equal(g$filtre, "nat_juridique='M'")
  expect_equal(g$libelle, "des métropoles")
  g <- definir_groupe("taille", "gfp", profil)
  expect_equal(g$filtre, "gfp_tranche_population='5'")
  expect_match(g$libelle, "intercommunalités de 300 000 habitants et plus (tous types)", fixed = TRUE)
  expect_match(definir_groupe("departement", "gfp", profil)$libelle, "présentes dans le même département", fixed = TRUE)
  expect_match(definir_groupe("region", "gfp", profil)$libelle, "intercommunalités de la même région", fixed = TRUE)
  # Métropole de Lyon : seule de son type, ni « même type » ni croisement
  lyon <- transform(profil, nat_juridique = "MET69")
  expect_named(groupes_disponibles("gfp", lyon), c("taille", "departement", "region"))
  expect_match(paste(precautions_comparaison("gfp", "x", lyon, "taille", data.frame(siren = "x", population = 1)),
                     collapse = " "), "compétences d'un département", fixed = TRUE)
  # Petit groupe signalé
  expect_match(paste(precautions_comparaison("gfp", "x", profil, "strate",
                                             data.frame(siren = c("x", "y"), population = c(1, 2))), collapse = " "),
               "ne compte que 2 collectivités", fixed = TRUE)
})

test_that("département principal d'une intercommunalité à cheval sur plusieurs", {
  ref <- data.frame(siren = c("e1", "d13", "d83", "r93", "e2", "paris"),
                    nom = c("AMP", "Bouches-du-Rhône", "Var", "PACA", "MGP", "Paris"),
                    strate = c("Intercommunalité", "Département", "Département", "Région", "Intercommunalité", "Commune"),
                    code_insee = c(NA, "13", "83", "93", NA, "75056"),
                    siren_dep = c("d13", NA, NA, NA, "paris", NA), siren_reg = c("r93", NA, NA, NA, NA, NA),
                    stringsAsFactors = FALSE)
  p <- data.frame(exercice = 2025, dep_code = "83,13,84", dep_name = "Bouches-du-Rhône,Var,Vaucluse",
                  reg_code = "93", reg_name = "PACA")
  q <- completer_territoire(p, "e1", ref)
  expect_equal(q$dep_code, "13")
  expect_equal(q$dep_name, "Bouches-du-Rhône")
  expect_equal(q$reg_code, "93")
  # Rattachement à la commune de Paris : département 75 ; sans nom connu, le code
  q <- completer_territoire(transform(p, dep_code = "91,75"), "e2", ref)
  expect_equal(q$dep_code, "75")
  expect_equal(q$dep_name, "75")
})

test_that("régions : hexagone (dont la Corse) ou outre-mer", {
  expect_named(groupes_comparaison("regions"), c("strate", "statut"))
  bretagne <- data.frame(exercice = 2025, nom = "Bretagne", outre_mer = "Non", reg_is_ctu = "Non")
  g <- definir_groupe("statut", "regions", bretagne)
  expect_equal(g$filtre, "outre_mer='Non'")
  expect_equal(g$libelle, "des régions de l'hexagone (dont la Corse)")
  expect_equal(groupes_disponibles("regions", bretagne)$statut, "Régions de l'hexagone")
  corse <- transform(bretagne, reg_is_ctu = "Oui")
  expect_equal(definir_groupe("statut", "regions", corse)$cle, "statut_hexagone")   # Corse dans l'hexagone
  reunion <- transform(bretagne, outre_mer = "Oui")
  g <- definir_groupe("statut", "regions", reunion)
  expect_equal(g$filtre, "outre_mer='Oui'")
  expect_equal(g$libelle, "des régions d'outre-mer")
  expect_equal(groupes_disponibles("regions", reunion)$statut, "Régions d'outre-mer")
  expect_null(definir_groupe("statut", "departements", bretagne))
  p <- precautions_comparaison("regions", "200076958", corse, "statut", data.frame(siren = "200076958", population = 1))
  expect_match(paste(p, collapse = " "), "La Corse est une collectivité unique", fixed = TRUE)
  p <- precautions_comparaison("regions", "x", reunion, "statut",
                               data.frame(siren = c("x", "200052678", "200055507"), population = 1))
  expect_match(paste(p, collapse = " "), "La Guyane et la Martinique sont des collectivités uniques", fixed = TRUE)
  # Collectivités uniques : cherchées avec les régions de l'OFGL
  expect_equal(famille_comparaison(data.frame(strate = "Région", famille_dgfip = "departements")), "regions")
  expect_equal(famille_comparaison(data.frame(strate = "Commune", famille_dgfip = "communes")), "communes")
})

test_that("module Comparer : repli sur les départements (Mayotte)", {
  ref <- data.frame(siren = "976", nom = "Mayotte", strate = "Région", famille_dgfip = "departements",
                    population = 300000, complement = "collectivité unique", stringsAsFactors = FALSE)
  ref$nom_normalise <- normaliser_texte(ref$nom)
  familles <- character()
  shiny::testServer(
    mod_comparer_server,
    args = list(collectivite_rv = shiny::reactiveVal(list(siren = "976", nom = "Mayotte", strate = "Région")),
                charger_profil = function(siren, famille) {
                  familles <<- c(familles, famille)
                  if (famille == "regions") data.frame() else
                    data.frame(exercice = 2025, nom = "Mayotte", dep_tranche_population = "1", reg_code = "06",
                               reg_name = "Mayotte", outre_mer = "Oui")
                },
                charger_groupe = function(famille, groupe, exercice) NULL,
                charger_series = function(sirens, famille) data.frame(),
                reference = function() ref),
    {
      session$flushReact()
      expect_equal(familles, c("regions", "departements"))
      expect_equal(collectivite_ofgl()$famille, "departements")
      expect_match(as.character(output$contenu$html), "Tous les départements", fixed = TRUE)
    }
  )
})
