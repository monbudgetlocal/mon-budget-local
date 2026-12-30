# Balance normalisée minimale (budget principal), avec ou sans fonction
ligne_b <- function(compte, sens, montant, operation = "reel", fonction = NULL) {
  x <- data.frame(siren = "1", exercice = 2024L, budget = "b", type_budget = "principal",
                  libelle_budget = "B", nomenclature = "M57", compte = compte,
                  operation = operation, sens = sens, montant = montant, source = "test",
                  stringsAsFactors = FALSE)
  if (!is.null(fonction)) x$fonction <- fonction
  x
}

balance_budget <- function(avec_fonction = FALSE) {
  f <- function(code) if (avec_fonction) code
  rbind(
    ligne_b("73111", "credit", 600, fonction = f("01")),
    ligne_b("7398", "debit", 10, fonction = f("01")),      # reversement : en moins
    ligne_b("7411", "credit", 400, fonction = f("01")),
    ligne_b("775", "credit", 50, fonction = f("01")),      # cession : investissement
    ligne_b("64111", "debit", 500, fonction = f("212")),
    ligne_b("6419", "credit", 20, fonction = f("212")),    # atténuation : en moins
    ligne_b("6068", "debit", 300, fonction = f("020")),
    ligne_b("6811", "debit", 999, operation = "ordre", fonction = f("01")),
    ligne_b("2313", "debit", 150, fonction = f("212")),
    ligne_b("238", "credit", 5, fonction = f("212")),      # avance remboursée
    ligne_b("2041512", "debit", 40, fonction = f("511")),
    ligne_b("1641", "debit", 90, fonction = f(NA_character_)),
    ligne_b("1641", "credit", 120, fonction = f(NA_character_)),
    ligne_b("16449", "credit", 999, fonction = f(NA_character_)),  # gestion active de dette :
    ligne_b("16449", "debit", 999, fonction = f(NA_character_)),   # tirage et remboursement
    ligne_b("1068", "credit", 777, fonction = f(NA_character_)),   # affectation du résultat
    ligne_b("10222", "credit", 30, fonction = f(NA_character_)),
    ligne_b("1323", "credit", 25, fonction = f("212"))
  )
}

PROFIL_TEST <- list(type = "Communes", variantes = character(), base = "communes")
arbre_test <- function(axe = "nature") arbre_ofgl(balance_budget(axe == "fonction"), PROFIL_TEST, axe)

test_that("les totaux suivent les définitions OFGL", {
  a <- arbre_test()
  expect_equal(total_budget(a, "fonctionnement", "recettes"), 990)   # 600 − 10 + 400
  expect_equal(total_budget(a, "fonctionnement", "depenses"), 780)   # 500 − 20 + 300
  expect_equal(total_budget(a, "investissement", "depenses"), 275)   # 150 − 5 + 40 + 90
  expect_equal(total_budget(a, "investissement", "recettes"), 225)   # 120 + 30 + 25 + 50
  expect_equal(total_budget(a), 990 + 780 + 275 + 225)
})

test_that("par nature : agrégats OFGL de niveau 1, puis sous-agrégats", {
  a <- arbre_test()
  postes <- enfants_budget(a, "fonctionnement", "depenses")
  expect_equal(postes$id, c("personnel", "achats"))
  expect_equal(postes$montant, c(480, 300))
  expect_equal(postes$a_enfants, c(FALSE, FALSE))
  expect_match(postes$officiel[1], "Agrégat OFGL « Frais de personnel » (formule 2024, M57) : DN621", fixed = TRUE)
  r <- enfants_budget(a, "fonctionnement", "recettes")
  expect_equal(r$id, c("impots", "concours"))
  expect_equal(r$montant, c(590, 400))
  expect_true(all(r$a_enfants))
  # Montant négatif (reversement) : hors mondrian, mais dans le détail complet
  expect_equal(enfants_budget(a, "fonctionnement", "recettes", "impots")$id, "impots_locaux")
  tous <- enfants_budget(a, "fonctionnement", "recettes", "impots", positifs = FALSE)
  expect_equal(tous$montant, c(600, -10))
  expect_equal(enfants_budget(a, "investissement", "recettes")$id, c("emprunts", "autres", "fctva", "dotations"))
  expect_equal(enfants_budget(a, "investissement", "recettes", "autres")$libelle, "Ventes de biens (cessions)")
  expect_equal(nrow(enfants_budget(a, "fonctionnement", "depenses", "personnel")), 0)
})

test_that("par fonction : dépenses par politique, ressources générales à part", {
  a <- arbre_test("fonction")
  expect_equal(total_budget(a, "fonctionnement", "depenses"), 780)
  expect_equal(total_budget(a, "investissement", "recettes"), 225)
  f <- enfants_budget(a, "fonctionnement", "depenses")
  expect_equal(f$libelle, c("Enseignement et formation", "Services généraux"))
  sf <- enfants_budget(a, "fonctionnement", "depenses", "2")
  expect_equal(sf$libelle, "Écoles maternelles et élémentaires")
  expect_equal(sf$officiel, "M57 · sous-fonction 21 « Enseignement du premier degré »")
  expect_equal(enfants_budget(a, "fonctionnement", "depenses", c("2", "21"))$libelle, "Frais de personnel")
  # Le remboursement de la dette est à part, quelle que soit la fonction
  i <- enfants_budget(a, "investissement", "depenses")
  expect_equal(i$id, c("2", "dette", "5"))
  expect_false(i$a_enfants[i$id == "dette"])
  # Recettes : impôts, dotations, FCTVA et emprunts en ressources générales
  r <- enfants_budget(a, "investissement", "recettes")
  expect_equal(r$id, c(ID_RESSOURCES_GENERALES, "01", "2"))
  expect_equal(r$montant, c(150, 50, 25))
  expect_equal(enfants_budget(a, "investissement", "recettes", ID_RESSOURCES_GENERALES)$id, c("emprunts", "fctva"))
  expect_equal(enfants_budget(a, "fonctionnement", "recettes")$id, ID_RESSOURCES_GENERALES)
  expect_equal(i$officiel[i$id == "2"], "M57 · fonction 2")
})

test_that("sous-agrégats : montrés s'ils couvrent la moitié du parent, reste par différence", {
  b <- rbind(
    ligne_b("6511", "debit", 100),     # RSA (département)
    ligne_b("6574", "debit", 30),      # subventions aux associations
    ligne_b("657", "debit", 20)        # autres contributions
  )
  b$nomenclature <- "M52"
  b$compte[1] <- "6515"
  dep <- list(type = "Départements", variantes = character(), base = "departements")
  a <- arbre_ofgl(b, dep)
  e <- enfants_budget(a, "fonctionnement", "depenses", "intervention")
  expect_equal(sum(e$montant), total_budget(a, "fonctionnement", "depenses"))
  expect_true("intervention_reste" %in% e$id)
  expect_match(e$officiel[e$id == "intervention_reste"], "Calculé par différence", fixed = TRUE)
  # Sous-agrégats trop partiels (moins de la moitié) : pas de détail
  b$montant <- c(10, 5, 200)
  a <- arbre_ofgl(b, dep)
  expect_false(enfants_budget(a, "fonctionnement", "depenses")$a_enfants)
})

test_that("le mondrian couvre le rectangle avec des aires proportionnelles", {
  v <- c(753, 274, 207, 34, 5)
  m <- mondrian(v, 0, 0, 2.4, 1)
  expect_equal(m$l * m$h, 2.4 * v / sum(v), tolerance = 1e-9)
  expect_true(all(m$x >= -1e-9 & m$x + m$l <= 2.4 + 1e-9))
  expect_true(all(m$y >= -1e-9 & m$y + m$h <= 1 + 1e-9))
  expect_equal(nrow(mondrian(numeric())), 0)
  expect_equal(unlist(mondrian(5, 0, 0, 2, 1)[1, ]), c(x = 0, y = 0, l = 2, h = 1))
  b <- bandes(c(3, 1))
  expect_equal(b$l, c(0.75, 0.25))
  expect_equal(b$x, c(0, 0.75))
})

test_that("les cibles de clic se lisent et s'écrivent à l'identique", {
  expect_equal(cible_budget(), "||")
  expect_equal(cible_budget("fonctionnement", "depenses", c("personnel", "641")),
               "fonctionnement|depenses|personnel/641")
  e <- lire_cible_budget("fonctionnement|depenses|personnel/641")
  expect_equal(e, list(section = "fonctionnement", sens = "depenses", chemin = c("personnel", "641")))
  expect_equal(lire_cible_budget("||"), list(section = NULL, sens = NULL, chemin = character()))
  expect_null(lire_cible_budget("autre||"))
  expect_null(lire_cible_budget("|depenses|personnel"))   # chemin sans section
})

test_that("la scène suit l'état de navigation", {
  a <- arbre_test()
  s0 <- scene_budget(a, ETAT_BUDGET_INITIAL)
  expect_equal(vapply(s0$elements, `[[`, "", "titre"), c("Fonctionnement", "Investissement"))
  # Aires proportionnelles : largeur du fonctionnement = sa part du budget total
  expect_equal(s0$elements[[1]]$l, 100 * (990 + 780) / (990 + 780 + 275 + 225))
  expect_equal(vapply(s0$elements[[1]]$enfants, `[[`, "", "libelle"), c("Recettes", "Dépenses"))
  expect_equal(s0$elements[[1]]$enfants[[1]]$cible, "fonctionnement|recettes|")

  s1 <- scene_budget(a, list(section = "fonctionnement", sens = NULL, chemin = character()))
  expect_equal(vapply(s1$elements, `[[`, "", "titre"),
               c("Recettes de fonctionnement", "Dépenses de fonctionnement"))

  s2 <- scene_budget(a, list(section = NULL, sens = "depenses", chemin = character()))
  expect_equal(vapply(s2$elements, `[[`, "", "titre"),
               c("Dépenses de fonctionnement", "Dépenses d'investissement"))

  s3 <- scene_budget(a, list(section = "fonctionnement", sens = "recettes", chemin = character()))
  expect_equal(s3$elements[[1]]$cible, "fonctionnement|recettes|impots")
  # Agrégat sans sous-agrégat : pas de zoom
  s4 <- scene_budget(a, list(section = "fonctionnement", sens = "depenses", chemin = character()))
  expect_null(s4$elements[[1]]$cible)
  feuille <- scene_budget(a, list(section = "fonctionnement", sens = "recettes", chemin = "impots"))
  expect_null(feuille$elements[[1]]$cible)
})

test_that("les montants s'affichent dans l'unité choisie, ou pour 1 000 €", {
  expect_equal(formater_valeur(1432771010, 1432771010, "M€"), "1 432,8 M€")
  expect_equal(formater_valeur(250, 1000, "pour1000"), "250 € sur 1 000 €")
  expect_equal(formater_valeur(1234.4, 1, "€"), "1 234 €")
})

test_that("la rubrique navigue par clic, interrupteurs et historique", {
  selection <- shiny::reactiveVal(list(siren = "1", nom = "Testville", strate = "Commune"))
  shiny::testServer(
    mod_recettes_depenses_server,
    args = list(collectivite_rv = selection,
                charger_balances = function(siren, famille, exercices) balance_budget(),
                charger_balance_fonction = function(siren, an) balance_budget(TRUE),
                charger_publies = function(siren, profil) {
                  data.frame(exercice = 2024L, agregat = "Frais de personnel", montant = 480)
                },
                reference = function() data.frame(siren = "1", famille_dgfip = "communes", population = 10,
                                                  siren_gfp = NA_character_, siren_ept = NA_character_)),
    {
      session$flushReact()
      expect_equal(etat(), ETAT_BUDGET_CITOYEN)   # fonctionnement d'abord
      expect_equal(axe(), "fonction")   # classement par défaut
      html <- as.character(output$contenu$html)
      expect_match(html, "rd-segments--section", fixed = TRUE)
      expect_match(html, "Le fonctionnement regroupe", fixed = TRUE)
      expect_no_match(html, "mbl-en-bref", fixed = TRUE)
      session$setInputs(axe = "nature")
      html <- as.character(output$contenu$html)
      expect_match(html, "Fonctionnement")
      expect_match(html, "OFGL recalculés compte par compte (formules OFGL 2024, M57)", fixed = TRUE)
      expect_match(html, "identiques au centime aux montants publiés par l", fixed = TRUE)

      session$setInputs(aller = "fonctionnement||")
      expect_equal(etat()$section, "fonctionnement")
      session$setInputs(sens = "depenses")
      expect_equal(etat()[c("section", "sens")], list(section = "fonctionnement", sens = "depenses"))
      session$setInputs(sens = "recettes")
      session$setInputs(aller = "fonctionnement|recettes|impots")
      expect_equal(etat()$chemin, "impots")
      # Montant négatif signalé sous le mondrian
      expect_match(as.character(output$contenu$html), "Montants négatifs, absents du graphique", fixed = TRUE)
      # Mode citoyen : trois niveaux au plus
      session$setInputs(aller = "fonctionnement|recettes|impots/autres_impots/tva")
      expect_equal(etat()$chemin, "impots")

      session$setInputs(histo = -1)
      expect_equal(etat()$chemin, character())
      session$setInputs(histo = 1)
      expect_equal(etat()$chemin, "impots")

      session$setInputs(section = "ensemble")
      expect_null(etat()$section)
      expect_equal(etat()$sens, "recettes")

      session$setInputs(axe = "fonction")
      expect_equal(axe(), "fonction")
      expect_match(as.character(output$contenu$html), "Par politique")

      session$setInputs(affichage = "tableau")
      html <- as.character(output$contenu$html)
      expect_match(html, "<table", fixed = TRUE)
      expect_match(html, "rd-ligne--active", fixed = TRUE)   # lignes cliquables
      session$setInputs(affichage = "autre")                 # inconnu : ignoré
      expect_equal(affichage(), "tableau")

      session$setInputs(renvoi = "dette")
      expect_equal(session$returned$aller_a()$rubrique, "dette")
      session$setInputs(renvoi = "inconnue")                 # ignorée
      expect_equal(session$returned$aller_a()$rubrique, "dette")

      # Plus de liens « évolutions » ni « Approfondir » dans la rubrique
      expect_no_match(as.character(output$contenu$html), "Approfondir", fixed = TRUE)
      expect_no_match(as.character(output$contenu$html), "Voir les évolutions", fixed = TRUE)

      session$setInputs(unite = "pour1000")
      expect_match(as.character(output$contenu$html), "sur 1 000 €")
    }
  )
})

test_that("les agrégats de niveau 1 et les fonctions ont un pictogramme", {
  for (section in names(NOMENCLATURE_CITOYENNE)) for (sens in names(NOMENCLATURE_CITOYENNE[[section]])) {
    for (n in NOMENCLATURE_CITOYENNE[[section]][[sens]]) {
      expect_false(is.null(n$icone))
      expect_silent(mbl_icon(n$icone))
    }
  }
  for (ic in ICONES_FONCTIONS) expect_silent(mbl_icon(ic))
  expect_equal(icone_poste("fonctionnement", "depenses", "personnel"), "users")
  expect_equal(icone_poste("investissement", "depenses", "2"), "book")
  expect_null(icone_poste("fonctionnement", "depenses", "641"))

  a <- arbre_test()
  s <- scene_budget(a, list(section = "fonctionnement", sens = "depenses", chemin = character()))
  expect_equal(s$elements[[1]]$icone, "users")
  s <- scene_budget(a, list(section = "fonctionnement", sens = "recettes", chemin = "impots"))
  expect_null(s$elements[[1]]$icone)   # sous le niveau 1 : pas de picto
  s <- scene_budget(a, ETAT_BUDGET_INITIAL)
  expect_equal(s$elements[[1]]$enfants[[1]]$icone, "arrow-in")
})

test_that("la profondeur limite le zoom", {
  a <- arbre_test()
  etat <- list(section = "fonctionnement", sens = "recettes", chemin = character())
  expect_equal(scene_budget(a, etat, profondeur = PROFONDEUR_CITOYEN)$elements[[1]]$cible,
               "fonctionnement|recettes|impots")
  expect_null(scene_budget(a, etat, profondeur = 1)$elements[[1]]$cible)
  # Profondeur 1 : les agrégats ne zooment pas, le cadre « Dépenses » oui
  s <- scene_budget(a, list(section = "fonctionnement", sens = NULL, chemin = character()), profondeur = 1)
  expect_equal(s$elements[[2]]$cible, "fonctionnement|depenses|")
  expect_null(s$elements[[2]]$enfants[[1]]$cible)
})

test_that("le tableau reprend les éléments de la scène, cadres en lignes de groupe", {
  a <- arbre_test()
  base <- function(sens) total_budget(a, NULL, sens)
  s <- scene_budget(a, ETAT_BUDGET_INITIAL)
  html <- as.character(rd_tableau(s$elements, shiny::NS("x"), "M€", base))
  expect_equal(lengths(regmatches(html, gregexpr("rd-ligne-groupe", html))), 2)   # 2 sections
  expect_equal(lengths(regmatches(html, gregexpr("<tr", html))), 1 + 2 + 4)        # en-tête, groupes, postes
  expect_match(html, "fonctionnement|recettes|", fixed = TRUE)
})

test_that("les postes d'impôts et de dette renvoient vers leur rubrique", {
  expect_equal(rubrique_liee("fonctionnement", "recettes", "impots")$rubrique, "impots_locaux")
  expect_equal(rubrique_liee("investissement", "depenses", "dette")$rubrique, "dette")
  expect_equal(rubrique_liee("investissement", "recettes", "emprunts")$rubrique, "dette")
  expect_equal(rubrique_liee("fonctionnement", "depenses", "interets")$rubrique, "dette")
  expect_null(rubrique_liee("fonctionnement", "depenses", "personnel"))
  expect_null(rubrique_liee("fonctionnement", "recettes", "7"))   # axe fonction : pas de renvoi

  a <- arbre_test()
  s <- scene_budget(a, list(section = "fonctionnement", sens = "recettes", chemin = character()))
  liens <- lapply(s$elements, function(e) e$lien$rubrique)
  expect_equal(liens[[which(vapply(s$elements, `[[`, "", "libelle") == "Impôts et taxes")]], "impots_locaux")
  # Dans le détail, seul le sous-agrégat qui relève de la rubrique garde le renvoi
  s <- scene_budget(a, list(section = "fonctionnement", sens = "recettes", chemin = "impots"))
  expect_equal(s$elements[[1]]$lien$rubrique, "impots_locaux")
  expect_null(rubrique_liee("fonctionnement", "recettes", "impots", "autres_impots"))
  expect_null(rubrique_liee("fonctionnement", "recettes", "impots", "tva"))
  html <- as.character(rd_tableau(s$elements, shiny::NS("x"), "M€", function(sens) 990))
  expect_match(html, "rd-renvoi", fixed = TRUE)
  expect_match(html, "Impôts locaux →", fixed = TRUE)
})

test_that("chaque tuile garde une taille minimale lisible", {
  a <- aires_lisibles(c(900, 90, 9, 1), 0.015)
  expect_equal(sum(a), 1)
  expect_equal(a[3:4], c(0.015, 0.015))
  expect_equal(a[1] / a[2], 10)              # proportions conservées entre les grands
  expect_equal(aires_lisibles(c(5, 5), 0.015), c(5, 5))   # rien à relever
  expect_equal(aires_lisibles(7, 0.5), 7)
  # Dans la scène : la plus petite tuile occupe au moins le plancher du conteneur
  arbre <- data.frame(section = "fonctionnement", sens = "depenses",
                      n1 = c("a", "b", "c"), l1 = c("A", "B", "C"), n2 = "x", l2 = "X", n3 = "y", l3 = "Y",
                      montant = c(1e6, 5e4, 10))
  s <- scene_budget(arbre, list(section = "fonctionnement", sens = "depenses", chemin = character()))
  aires <- vapply(s$elements, function(e) e$l * e$h / 1e4, 0)
  expect_gte(min(aires), PLANCHER_TUILE - 1e-9)
  expect_equal(s$elements[[3]]$montant, 10)   # le montant affiché reste le vrai
})

test_that("sur écran étroit, les grands cadres de la scène s'empilent", {
  a <- arbre_test()
  s <- scene_budget(a, ETAT_BUDGET_INITIAL, aspect = 0.6, vertical = TRUE)
  x <- vapply(s$elements, `[[`, 0, "x")
  l <- vapply(s$elements, `[[`, 0, "l")
  h <- vapply(s$elements, `[[`, 0, "h")
  expect_equal(x, rep(0, length(x)))
  expect_equal(l, rep(100, length(l)))
  expect_equal(sum(h), 100)
  s2 <- scene_budget(a, list(section = NULL, sens = "depenses", chemin = character()),
                     aspect = 0.6, vertical = TRUE)
  expect_equal(vapply(s2$elements, `[[`, 0, "l"), rep(100, length(s2$elements)))
})

test_that("provenance : contrôle avec les montants publiés par l'OFGL", {
  ok <- data.frame(agregat = "A", recalcule = 1, publie = 1, ecart = 0)
  expect_match(rd_verification(ok), "identiques au centime")
  expect_match(rd_verification(transform(ok, ecart = 12)), "écart maximal de 12.€")
  expect_match(rd_verification(transform(ok, publie = NA)), "non encore publiés")
  expect_equal(rd_verification(NULL), "")
})

test_that("les tuiles cliquables laissent deviner le niveau suivant", {
  a <- arbre_test()
  # Vue d'ensemble : recettes et dépenses montrent leurs agrégats en filigrane
  s <- scene_budget(a, ETAT_BUDGET_INITIAL)
  ap <- s$elements[[1]]$enfants[[1]]$apercu
  expect_equal(nrow(ap), 2)                                  # impôts et taxes, concours
  expect_equal(sum(ap$l * ap$h) / 1e4, 1, tolerance = 1e-9)  # couvre toute la tuile
  # Tuile détaillable : aperçu ; tuile sans détail : aucun
  s <- scene_budget(a, list(section = "investissement", sens = "recettes", chemin = character()))
  ids <- vapply(s$elements, `[[`, "", "libelle")
  expect_null(s$elements[[which(ids == "Emprunts nouveaux")]]$apercu)
  # Au plus APERCU_MAX blocs
  arbre <- data.frame(section = "fonctionnement", sens = "depenses", n1 = "a", l1 = "A",
                      n2 = letters[1:12], l2 = LETTERS[1:12], n3 = NA, l3 = NA, montant = 12:1)
  expect_equal(nrow(apercu_noeud(arbre, "fonctionnement", "depenses", "a", 1.5)), APERCU_MAX)
  expect_null(apercu_noeud(arbre, "fonctionnement", "depenses", c("a", "b"), 1.5))
  html <- as.character(rd_apercu(apercu_noeud(arbre, "fonctionnement", "depenses", "a", 1.5)))
  expect_match(html, "rd-apercu", fixed = TRUE)
})

test_that("l'aperçu nomme les blocs assez grands, regroupe le reste en « Autres »", {
  arbre <- data.frame(section = "fonctionnement", sens = "depenses", n1 = "a", l1 = "A",
                      n2 = letters[1:12], l2 = LETTERS[1:12], n3 = NA, l3 = NA, montant = c(1000, 11:1))
  ap <- apercu_noeud(arbre, "fonctionnement", "depenses", "a", 1.5, c(0.5, 0.5))
  expect_equal(ap$libelle[1], "A")
  expect_true(is.na(ap$libelle[APERCU_MAX]) || ap$libelle[APERCU_MAX] == "Autres")
  expect_true(any(is.na(ap$libelle)))   # petits blocs : sans libellé
  html <- as.character(rd_apercu(ap))
  expect_match(html, "rd-apercu-libelle", fixed = TRUE)
})

test_that("les petits postes sont regroupés en « Autres »", {
  e <- data.frame(id = c("a", "b", "c", "d"), libelle = c("A", "B", "C", "D"), montant = c(90, 8, 1, 1),
                  officiel = NA_character_, a_enfants = TRUE)
  r <- regrouper_petits(e)
  expect_equal(nrow(r), 3)
  expect_equal(r$libelle[3], "Autres (2 postes)")
  expect_equal(r$montant[3], 2)
  expect_match(r$officiel[3], "Regroupe : C, D")
  expect_false(r$a_enfants[3])
  # Un seul petit poste : rien à regrouper
  expect_equal(nrow(regrouper_petits(e[1:3, ])), 3)
})

test_that("l'arbre mixte garde les recettes par nature et les dépenses par fonction", {
  nature <- data.frame(section = "fonctionnement", sens = c("recettes", "depenses"), n1 = c("impots", "personnel"),
                       montant = c(10, 8))
  attr(nature, "totaux") <- "t"
  fonction <- data.frame(section = "fonctionnement", sens = c("recettes", "depenses"), n1 = c("generales", "2"),
                         montant = c(10, 8), o1 = "x")
  m <- arbre_mixte(nature, fonction)
  expect_equal(m$n1, c("impots", "2"))
  expect_equal(attr(m, "totaux"), "t")
})
