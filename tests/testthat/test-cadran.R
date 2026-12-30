# Cadran de l'analyse dynamique des recettes et des dépenses (mode pro) : R/cadran.R, R/graphique_cadran.R

ligne_balance <- function(exercice, compte, sens, montant, nomenclature = "M57", operation = "reel",
                          type_budget = "principal") {
  data.frame(siren = "1", exercice = exercice, budget = "b", type_budget = type_budget, libelle_budget = "",
             nomenclature = nomenclature, compte = compte, operation = operation, sens = sens,
             montant = montant, source = "test", stringsAsFactors = FALSE)
}

test_that("les hypothèses Klopfer sont emboîtées", {
  expect_equal(comptes_klopfer("H0", "recettes"), "775")
  expect_length(comptes_klopfer("H0", "depenses"), 0)
  expect_true(all(comptes_klopfer("H1", "recettes") %in% comptes_klopfer("H2", "recettes")))
  expect_true(all(comptes_klopfer("H2", "depenses") %in% comptes_klopfer("H3", "depenses")))
  expect_true(all(c("673", "6583", "65888") %in% comptes_klopfer("H3", "depenses")))
})

test_that("chaque compte reçoit le chapitre de ses opérations réelles (plan M57)", {
  expect_equal(chapitre_compte(c("60611", "64111", "6419"), "depenses"), c("011", "012", "013"))
  expect_equal(chapitre_compte(c("73111", "7391", "74111"), "recettes")[1:2], c("731", "014"))
  # Compte agrégé (sans chapitre propre) : celui de ses subdivisions
  expect_equal(chapitre_compte("6574", "depenses"), "65")
  # Subdivision locale absente du plan : celui de son parent
  expect_equal(chapitre_compte("6061199", "depenses"), "011")
})

test_that("les montants sont nets par compte, en M57 seulement, hors comptes retirés", {
  b <- rbind(
    ligne_balance(2022, "6411", "debit", 100, nomenclature = "M14"),
    ligne_balance(2023, "6411", "debit", 120),
    ligne_balance(2023, "6411", "credit", 20),
    ligne_balance(2023, "6419", "credit", 5),
    ligne_balance(2023, "673", "debit", 7),
    ligne_balance(2023, "6411", "debit", 999, operation = "ordre"),
    ligne_balance(2023, "6411", "debit", 999, type_budget = "annexe")
  )
  m <- montants_cadran(b, "depenses", "H1")
  expect_equal(exercices_m57(b), 2023)
  expect_setequal(m$compte, c("6411", "6419"))
  expect_equal(m$montant[m$compte == "6411"], 100)
  expect_equal(m$montant[m$compte == "6419"], -5)
  expect_equal(m$chapitre[m$compte == "6419"], "013")
  # H0 : la charge exceptionnelle 673 reste
  expect_true("673" %in% montants_cadran(b, "depenses", "H0")$compte)
})

montants_test <- function() {
  data.frame(
    compte = rep(c("6411", "60611", "6156", "6228", "6419", "6061"), each = 4),
    chapitre = rep(c("012", "011", "011", "011", "013", "011"), each = 4),
    exercice = rep(2020:2023, 6),
    montant = c(500, 520, 540, 560,      # personnel
                200, 210, 230, 260,      # eau
                100, 90, 80, 70,         # entretien
                3, 3, 4, 6,              # petit poste
                -10, -12, -11, -15,      # atténuation
                0, 0, 5, 8),             # né en cours de période
    stringsAsFactors = FALSE
  )
}

test_that("parts de départ, taux et contributions s'additionnent exactement", {
  d <- donnees_cadran(montants_test(), 2020, 2023, "chapitre", seuil = 0)
  expect_equal(sum(d$contribution), attr(d, "taux_total"))
  expect_equal(sum(d$part0), 1)
  t0 <- 500 + 200 + 100 + 3 - 10
  expect_equal(attr(d, "total0"), t0)
  p012 <- d[d$code == "012", ]
  expect_equal(p012$part0, 500 / t0)
  expect_equal(p012$taux, 560 / 500 - 1)
  expect_equal(p012$tcam, (560 / 500)^(1 / 3) - 1)
  expect_equal(p012$contribution, p012$part0 * p012$taux)
  # Atténuation : part négative, point à part (jamais dans « Autres »)
  expect_true(d$part0[d$code == "013"] < 0)
})

test_that("petits postes et postes nés sur la période rejoignent « Autres »", {
  d <- donnees_cadran(montants_test(), 2020, 2023, "compte", seuil = 0.01)
  autres <- d[d$autres, ]
  expect_equal(nrow(autres), 1)
  expect_setequal(strsplit(autres$detail, ", ")[[1]], c("6228", "6061"))
  expect_equal(sum(d$contribution), attr(d, "taux_total"))
  expect_false(any(d$code == "6419" & d$autres))
})

test_that("la descente filtre les comptes, le dénominateur reste le total", {
  m <- montants_test()
  tout <- donnees_cadran(m, 2020, 2023, "chapitre", seuil = 0)
  d <- donnees_cadran(m, 2020, 2023, "2", filtre = list(list(maille = "chapitre", code = "011")), seuil = 0)
  expect_setequal(d$code, c("60", "61", "62"))
  expect_equal(attr(d, "total0"), attr(tout, "total0"))
  expect_equal(sum(d$contribution), tout$contribution[tout$code == "011"])
  expect_equal(maille_suivante("chapitre"), "2")
  expect_null(maille_suivante("compte"))
})

test_that("le lissage moyenne les deux premières et les deux dernières années", {
  d <- donnees_cadran(montants_test(), 2020, 2023, "chapitre", seuil = 0, lisser = TRUE)
  expect_true(attr(d, "lissage"))
  expect_equal(d$v0[d$code == "012"], 510)
  expect_equal(d$v1[d$code == "012"], 550)
  expect_equal(attr(d, "duree"), 2)
  # Période trop courte : pas de lissage
  expect_false(attr(donnees_cadran(montants_test(), 2020, 2022, lisser = TRUE), "lissage"))
})

test_that("le graphique dessine une bulle par poste, épingle les valeurs hors bornes", {
  d <- donnees_cadran(montants_test(), 2020, 2023, "compte", seuil = 0.01)
  svg <- as.character(graphique_cadran(d, "depenses", "taux", function(code) "void(0)"))
  expect_equal(lengths(regmatches(svg, gregexpr('class="cad-point ', svg))), nrow(d))
  expect_match(svg, "cad-iso", fixed = TRUE)
  expect_match(svg, "Poids lourds en dérive", fixed = TRUE)
  # « Autres » (né sur la période, +∞) n'est pas cliquable
  expect_no_match(svg, 'data-code="Autres" role="button"', fixed = TRUE)
  # Annuel moyen : pas de courbes d'iso-contribution
  expect_no_match(as.character(graphique_cadran(d, "depenses", "tcam")), "cad-iso", fixed = TRUE)
  d$taux[1] <- 5
  expect_match(as.character(graphique_cadran(d, "depenses", "taux")), "cad-point--hors", fixed = TRUE)
})

test_that("la carte porte ses propres sélecteurs, définition, Dirfi, fil et source", {
  p <- list(debut = 2020, fin = 2023, hypothese = "H1", taux = "taux", lisser = FALSE, seuil = 0.01, maille = "2",
            filtre = list(list(maille = "chapitre", code = "011", libelle = "Charges à caractère général")))
  d <- donnees_cadran(montants_test(), 2020, 2023, "2", p$filtre)
  html <- as.character(cad_carte(d, "depenses", p, shiny::NS("x"), 2020:2023))
  expect_match(html, "class=\"dirfi\"", fixed = TRUE)
  expect_match(html, "Toutes les DRF", fixed = TRUE)
  expect_match(html, "011 Charges à caractère général", fixed = TRUE)
  expect_match(html, "Retraitements Klopfer H1", fixed = TRUE)
  expect_match(html, "Source : balances comptables DGFiP", fixed = TRUE)
  # Sélecteurs propres au cadran (identifiants suffixés par le sens)
  for (champ in c("debut_depenses", "fin_depenses", "hypothese_depenses", "taux_depenses",
                  "seuil_depenses", "lisser_depenses", "maille_depenses")) {
    expect_match(html, paste0("x-", champ), fixed = TRUE)
  }
  expect_no_match(html, "x-taux_recettes", fixed = TRUE)
})

test_that("les étiquettes ne se chevauchent pas et évitent les bulles", {
  # Bulles serrées : les étiquettes doivent se répartir
  pts <- data.frame(cx = c(200, 215, 230, 400), cy = c(200, 205, 198, 300), r = c(20, 8, 8, 10),
                    texte = c("011 Charges à caractère…", "012", "65", "66"), court = c("011", "012", "65", "66"),
                    stringsAsFactors = FALSE)
  e <- placer_etiquettes(pts, c(60, 900, 26, 420))
  chevauche <- function(a, b) e$x[a] < e$x[b] + e$w[b] && e$x[a] + e$w[a] > e$x[b] &&
    e$y[a] < e$y[b] + e$h[b] && e$y[a] + e$h[a] > e$y[b]
  for (a in 1:3) for (b in (a + 1):4) expect_false(chevauche(a, b))
  # Aucune étiquette ne recouvre une autre bulle
  for (k in 1:4) for (j in setdiff(1:4, k)) {
    px <- min(max(pts$cx[j], e$x[k]), e$x[k] + e$w[k]); py <- min(max(pts$cy[j], e$y[k]), e$y[k] + e$h[k])
    expect_gte((px - pts$cx[j])^2 + (py - pts$cy[j])^2, pts$r[j]^2)
  }
  expect_true(any(e$rappel) || all(nchar(e$texte) > 0))
})

test_that("bulles : données d'infobulle, étiquettes au choix, légende", {
  d <- donnees_cadran(montants_test(), 2020, 2023, "chapitre", seuil = 0)
  svg <- as.character(graphique_cadran(d, "depenses", "taux", etiquettes = "libelle"))
  expect_match(svg, "data-lignes=", fixed = TRUE)
  expect_match(svg, "Part de départ", fixed = TRUE)
  expect_match(svg, "012 Charges de personnel", fixed = TRUE)
  expect_no_match(svg, "<title>", fixed = TRUE)
  expect_equal(texte_etiquette("011", "Charges à caractère général", FALSE, "libelle", n = 10), "011 Charges à…")
  leg <- as.character(legende_cadran("recettes", "RRF", "tcam"))
  expect_match(leg, "Évolution plus rapide que les RRF", fixed = TRUE)
  expect_no_match(leg, "Même contribution", fixed = TRUE)
})

test_that("les données d'infobulle restent un JSON valide dans l'attribut", {
  d <- donnees_cadran(montants_test(), 2020, 2023, "chapitre", seuil = 0)
  svg <- as.character(graphique_cadran(d, "depenses", "taux"))
  attr1 <- regmatches(svg, regexpr('data-lignes="[^"]*"', svg))
  json <- gsub("&quot;", "\"", sub('^data-lignes="(.*)"$', "\\1", attr1))
  expect_length(jsonlite::fromJSON(json), 12)
})

test_that("la descente saute les mailles qui ne détaillent rien", {
  m <- montants_test()
  # 012 ne contient que 6411 : 2, 3 et 4 chiffres donnent un seul poste → compte
  expect_equal(maille_utile(m, list(list(maille = "chapitre", code = "012")), "2"), "compte")
  # 011 se détaille dès 2 chiffres (60, 61, 62)
  expect_equal(maille_utile(m, list(list(maille = "chapitre", code = "011")), "2"), "2")
})
