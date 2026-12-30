# Rubrique Impôts locaux : données (agrégats OFGL, REI) et tuiles

rei_test <- function() {
  ligne <- function(exercice, dispositif, destinataire, base, produit, taux_vote) {
    data.frame(exer = as.character(exercice), dispositif_fiscal = dispositif, destinataire = destinataire,
               base = as.character(base), produit = as.character(produit), taux_vote = as.character(taux_vote),
               tranche = "8", stringsAsFactors = FALSE)
  }
  rei_depuis_lignes(rbind(
    ligne(2019, "TFPB", "Commune", 1000, 200, 20),
    ligne(2020, "TFPB", "Commune", 1010, 202, 20),
    ligne(2020, "TFPB", "Département", 1000, 150, ""),
    ligne(2021, "TFPB", "Commune", 1020, 357, 35),
    ligne(2021, "TFPB", "Commune (coco)", "", 40, ""),
    ligne(2022, "TFPB", "Commune", 1050, 420, 40),
    ligne(2022, "TFPNB", "Commune", 10, 3, 30)
  ))
}

test_that("les agrégats fiscaux séparent les impôts levés et la fiscalité reversée", {
  lignes <- data.frame(
    exer = c("2024-01-01", "2024-01-01", "2024-01-01", "2024-01-01", "2025-01-01", "2025-01-01", "2025-01-01"),
    agregat = c("Impôts locaux", "Fiscalité reversée", "Autres impôts et taxes", "Recettes de fonctionnement",
                "Impôts locaux", "Autres impôts et taxes", "Recettes de fonctionnement"),
    montant = c("960", "194", "70", "1500", "1000", "80", "1600"),
    ptot = c("880000", "880000", "880000", "880000", "883000", "883000", "883000"),
    stringsAsFactors = FALSE)
  f <- fiscalite_depuis_lignes(lignes)
  expect_equal(f$exercice, 2024:2025)
  expect_equal(f$impots_directs, c(766, 1000))
  expect_equal(f$fiscalite_reversee, c(194, 0))      # agrégat absent : zéro
  expect_equal(f$population, c(880000, 883000))
  expect_null(fiscalite_depuis_lignes(lignes[0, ]))
})

test_that("le filtre REI dépend du type de collectivité", {
  expect_match(filtre_rei(list(famille = "communes", code_insee = "13055")), "insee_n='13055'", fixed = TRUE)
  expect_match(filtre_rei(list(famille = "gfp", siren = "200054807")), "epci_code='200054807'", fixed = TRUE)
  expect_match(filtre_rei(list(famille = "departements", code_insee = "13")), "dep_code='13'", fixed = TRUE)
  expect_null(filtre_rei(list(famille = "regions", siren = "1")))
})

test_that("la variation du produit se partage entre effet des bases et effet du taux", {
  r <- rei_test()
  expect_equal(impot_principal(r, "communes")$dispositif, "TFPB")
  expect_null(impot_principal(r, "regions"))
  d <- decomposer_produit(r, "TFPB", "Commune")
  expect_equal(d$exercice, 2020:2022)
  # 2020 : taux inchangé, tout vient des bases
  expect_equal(d$effet_taux[1], 0)
  expect_equal(d$effet_base[1], 2)
  # 2021 : la référence 2020 additionne commune et département (35 % = 20 + 15) :
  # le transfert n'est pas une hausse de taux
  expect_true(d$transfert[2])
  expect_equal(d$taux_precedent[2], 35)
  expect_equal(d$variation[2], 357 - 352)
  expect_equal(d$effet_taux[2], 0)
  # 2022 : hausse de taux de 35 à 40 % sur une base de 1 050
  expect_equal(d$effet_taux[3], 1050 * 5 / 100)
  expect_equal(d$effet_base[3] + d$effet_taux[3], d$variation[3])
  expect_equal(d$revalorisation, c(1.2, 0.2, 3.4))
})

blocs_test <- function() {
  data.frame(exercice = rep(2020:2022, each = 5), nomenclature = "M57",
             compte = rep(c("73111", "73211", "7351", "73123", "7392221"), 3),
             origine = rep(c("IL", "FR", "AU", "AU", "IL"), 3),
             montant = c(400, 100, 0.001, 50, -2, 430, 100, 30, 52, -2, 450, 110, 35, 60, -3) * 1000,
             bloc = rep(c("leves", "reversee", "nationaux", "indirectes", "reversee"), 3),
             stringsAsFactors = FALSE)
}

test_that("les comptes d'impôts et taxes se classent en quatre blocs", {
  b <- bloc_fiscalite(c("73111", "73211", "73221", "732221", "7351", "73171", "731421", "73121", "73133", "7324", "73225"),
                      "M57", c("IL", "FR", "IL", "IL", "AU", "AU", "AU", "AU", "AU", "IL", "AU"))
  expect_equal(b$bloc, c("leves", "reversee", "reversee", "reversee", "nationaux", "nationaux", "nationaux",
                         "indirectes", "indirectes", "nationaux", "reversee"))
  expect_true(is.na(b$motif[8]))                        # droits de mutation : bloc par défaut, sans règle
  # Même numéro, sens différent selon la nomenclature : 7351 = électricité en M14, TVA en M57
  expect_equal(bloc_fiscalite("7351", "M14", "AU")$bloc, "indirectes")
  expect_equal(bloc_fiscalite("7351", "M57A", "AU")$bloc, "nationaux")
  # M52 : 7312 = fiscalité reversée, sauf les frais de gestion de la taxe foncière
  expect_equal(bloc_fiscalite(c("73121", "73125", "7321"), "M52", c("IL", "IL", "AU"))$bloc,
               c("reversee", "nationaux", "indirectes"))
  # Grand Paris
  expect_equal(bloc_fiscalite("65561", "M57", "IL")$bloc, "reversee")
  # Prélèvements de l'État sur les impôts directs : péréquation, pas impôt levé
  expect_equal(bloc_fiscalite(c("739115", "739116", "7391118"), "M57", "IL")$bloc, c("reversee", "reversee", "leves"))
  expect_equal(bloc_fiscalite(c("739115", "73916"), "M14", "IL")$bloc, c("reversee", "reversee"))
  expect_equal(bloc_fiscalite("73916", "M52", "IL")$bloc, "reversee")
  # Amendes : part nationale ; impôts directs des collectivités d'outre-mer : levés
  expect_equal(bloc_fiscalite(c("7345", "73471", "73474", "7342"), "M57", "AU")$bloc,
               c("nationaux", "leves", "indirectes", "indirectes"))
})

test_that("les totaux par bloc reprennent les lignes, exercice par exercice", {
  t <- totaux_blocs(blocs_test())
  expect_equal(t$exercice, 2020:2022)
  expect_equal(t$reversee, c(98, 98, 107) * 1000)
  expect_equal(t$total, rowSums(t[BLOCS_FISCALITE$id]))
  expect_null(totaux_blocs(NULL))
  expect_match(principaux_comptes_bloc(blocs_test(), 2022, "reversee")[1], "^Attribution de compensation : ")
})

test_that("les barres empilées partent de zéro, au-dessus pour les positifs, en dessous pour les négatifs", {
  svg <- as.character(graphique_barres(2024, list(list(nom = "a", valeurs = 100, couleur = "#111"),
                                                  list(nom = "b", valeurs = 50, couleur = "#222"),
                                                  list(nom = "c", valeurs = -40, couleur = "#333")),
                                       empilees = TRUE))
  y <- as.numeric(regmatches(svg, gregexpr('(?<=<rect x="[0-9.]{1,8}" y=")[0-9.]+', svg, perl = TRUE))[[1]])
  h <- as.numeric(regmatches(svg, gregexpr('(?<=height=")[0-9.]+', svg, perl = TRUE))[[1]])
  expect_length(y, 3)
  expect_equal(y[1], y[2] + h[2], tolerance = 0.11)   # b posée sur a
  expect_equal(y[3], y[1] + h[1], tolerance = 0.11)   # c sous zéro, sous a
})

test_that("les libellés officiels viennent des plans de comptes, au plus près de l'exercice", {
  expect_equal(libelle_compte_73("73171", "M57", 2025), "Taxe sur les conventions d'assurance")
  expect_equal(libelle_compte_73("7351", "M14", 2020), "Taxe sur la consommation finale d'électricité")
  expect_match(libelle_compte_73("739331", "M57", 2025), "Île-de-France|Ile-de-France")   # « Communes » précisé
  expect_match(libelle_compte_73("7311999", "M57", 2025), "^Contributions directes \\(7311999\\)$")
})

test_that("en mode pro, la face « évolutions » de la tuile 2 porte la nomenclature", {
  fiscalite <- data.frame(exercice = 2020:2022, population = c(1000, 1000, 1010),
                          impots_locaux = c(500, 560, 600) * 1000, fiscalite_reversee = c(100, 100, 110) * 1000,
                          autres_impots = c(50, 50, 60) * 1000, rrf = c(1500, 1600, 1700) * 1000)
  fiscalite$impots_directs <- fiscalite$impots_locaux - fiscalite$fiscalite_reversee
  col <- list(siren = "1", nom = "Testville", strate = "Commune", famille = "communes", population = 1010)
  profil <- list(type = "Communes", variantes = character(), base = "communes")
  fiscal <- list(fiscalite = fiscalite, rei = rei_test(), blocs = blocs_test(), profil = profil)
  html <- as.character(il_page(2020:2022, NULL, fiscal, col, c(2020, 2022), mode = "pro"))
  expect_match(html, ">Fiscalité<", fixed = TRUE)
  # Plus de tuile séparée : les évolutions sont la seconde face de la tuile 2
  expect_true(regexpr("il-carte-palmares", html) < regexpr("il-carte-categories", html))
  expect_no_match(html, "il-carte-composition", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("D&#39;où viennent ses impôts ?|D'où viennent ses impôts ?", html))), 1)
  expect_true(regexpr("data-face=\"evolution\"", html) < regexpr("il-bouton-nomenclature\" aria-haspopup", html))
  # Quatre blocs, bouton et fenêtre « Nomenclature »
  for (b in c("Impôts levés sur le territoire", "Fiscalité reversée et péréquation", "Part d.{1,5}impôts nationaux",
              "Taxes locales indirectes")) expect_match(html, b)
  expect_match(html, "il-bouton-nomenclature", fixed = TRUE)
  expect_match(html, "Nomenclature des impôts et taxes", fixed = TRUE)
  expect_match(html, "Nomenclature M57 — exercice 2022", fixed = TRUE)
  expect_match(html, "Fraction compensatoire de la TFPB", fixed = TRUE)
  expect_match(html, "hors périmètre OFGL", fixed = TRUE)
  # Fenêtre : arborescence OFGL croisée avec les blocs
  expect_match(html, "Tranche OFGL", fixed = TRUE)
  expect_match(html, "il-croise-section\">Impôts locaux<", fixed = TRUE)
  expect_match(html, "il-croise-section\">Autres impôts et taxes<", fixed = TRUE)
  expect_match(html, "Parts d.{1,5}impôts nationaux")
  expect_match(html, "il-pilule", fixed = TRUE)
  expect_match(html, "Attribution de compensation : 0,1.M€")     # info-bulle : principaux comptes
  expect_match(html, "Total des impôts et taxes 2022 : ")         # losange du total net
  expect_match(html, "sf-legende-trait--losange", fixed = TRUE)
})

test_that("chaque impôt a un type de contribuable", {
  expect_equal(contribuable_impot(c("tfpb", "cfe", "th", "sejour", "ac", "tva", "autre:X", "autre:Y"),
                                  c("leves", "leves", "leves", "indirectes", "reversee", "nationaux", "reversee", "indirectes")),
               c("mixte", "entreprises", "menages", "visiteurs", "collectivites", "mixte", "collectivites", "autres"))
  expect_true(all(CONTRIBUABLE_IMPOT %in% TYPES_CONTRIBUABLES$id))
  expect_true(all(IMPOTS_PALMARES$icone %in% c("maison", "champ", "canape", "usine", "pylone", "carburant", "feu", "echange",
                                               "poubelle", "balai", "valise", "eclair", "voiture", "parking", "panneau",
                                               "vague", "de", "stele", "landmark", "percent", "shield", "hand-heart",
                                               "balance", "arrow-out", "briefcase", "store", "key", "tag", "tools", "bus",
                                               "building")))
})

test_that("chaque compte se rattache à un impôt d'après son libellé officiel", {
  i <- impot_du_libelle(c(
    "Taxe d'enlèvement des ordures ménagères et assimilées", "Fraction compensatoire de la CVAE",
    "Fraction TICPE - Réforme de l'apprentissage", "Attribution de compensation CVAE - Département - Région",
    "Attribution de compensation", "Fonds de péréquation des ressources intercommunales et communales",
    "Prélèvements au titre du fonds national de péréquation des DMTO perçus par les départements",
    "Taxes additionnelles aux droits de mutation ou à la taxe de publicité foncière",
    "Reversements sur droits d'enregistrement", "Reversements, restitutions et prélèvements divers",
    "Reversement du prélèvement sur les jeux et les paris hippiques", "Un compte inconnu"))
  expect_equal(i$id, c("teom", "tva", "ticpe", "ac_cvae", "ac", "fpic", "perequation_dmto", "dmto", "dmto",
                       "reversements_divers", "reversements", "autre:Un compte inconnu"))
  expect_equal(i$icone[12], "coins")
  expect_s3_class(icone_impot("poubelle"), "html")
  expect_s3_class(icone_impot("percent"), "html")   # pictogramme partagé (mbl_icon)
})

test_that("le compte « Impôts directs locaux » se ventile selon le REI, sans changer le total", {
  rei <- data.frame(exercice = 2022, dispositif = c("TFPB", "TFPB", "TFPNB", "TFPB"),
                    destinataire = c("Commune", "Commune (coco)", "Commune", "Département"),
                    produit = c(380, 20, 5, 150) * 1000)
  # Part départementale (avant 2021) écartée ; le reste de la balance devient la taxe d'habitation
  p <- palmares_impots(blocs_test(), 2022, rei, "communes")
  expect_equal(sum(p$montant), sum(blocs_test()$montant[blocs_test()$exercice == 2022]))
  expect_equal(p$montant[p$id == "tfpb"], 400000)
  expect_equal(p$montant[p$id == "tfpnb"], 5000)
  expect_equal(p$montant[p$id == "th"], 45000)
  expect_equal(p$id[1], "tfpb")                     # trié par montant décroissant
  expect_equal(utils::tail(p$montant, 1), -3000)    # le prélèvement FPIC ferme la marche
  expect_match(p$note[p$id == "th"], "rôles supplémentaires")
  # REI supérieur à la balance : produits ramenés au montant du compte
  v <- ventiler_impots_directs(100, data.frame(dispositif = c("TFPB", "CFE"), produit = c(90, 30)))
  expect_equal(sum(v$montant), 100)
  expect_equal(v$montant[v$id == "cfe"], 25)
  # Sans REI : une seule ligne
  expect_equal(palmares_impots(blocs_test(), 2022)$id[1], "directs_locaux")
})

test_that("la rubrique affiche quatre tuiles (six en mode pro), et un message pour les régions", {
  fiscalite <- data.frame(exercice = 2020:2022, population = c(1000, 1000, 1010),
                          impots_locaux = c(500, 560, 600) * 1000, fiscalite_reversee = c(100, 100, 110) * 1000,
                          autres_impots = c(50, 50, 60) * 1000, rrf = c(1500, 1600, 1700) * 1000)
  fiscalite$impots_directs <- fiscalite$impots_locaux - fiscalite$fiscalite_reversee
  col <- list(siren = "1", nom = "Testville", strate = "Commune", famille = "communes", population = 1010)
  strates <- data.frame(exercice = 2020:2022, libelle = "des communes de test",
                        ofgl_impots_locaux = c(0.5, 0.52, 0.55), ofgl_fiscalite_reversee = c(0.1, 0.1, 0.1))
  profil <- list(type = "Communes", variantes = character(), base = "communes")
  fiscal <- list(fiscalite = fiscalite, rei = rei_test(), moyennes = data.frame(exercice = rep(2019:2022, 3), impot = rep(c("tfpb", "tfpb", "tfpnb"), each = 4),
                                        groupe = rep(c("8", "", ""), each = 4), taux = c(18, 18, 30, 31, 17, 17, 28, 29, 20, 20, 21, 22)),
                 groupe = 8,
                 blocs = blocs_test(), profil = profil)
  html <- as.character(il_page(2020:2022, strates, fiscal, col, c(2020, 2022)))
  expect_no_match(html, "Nomenclature des impôts et taxes", fixed = TRUE)    # fenêtre réservée au mode pro
  # Tuile 1 : palmarès d'une année, sélecteur d'année propre, tri, défilement, total
  expect_match(html, "Quels impôts lui rapportent le plus\u00a0?", fixed = TRUE)
  expect_match(html, "il-palmares-annee-bloc\" data-annee=\"2022\">", fixed = TRUE)
  expect_match(html, "data-annee=\"2020\" hidden", fixed = TRUE)
  expect_match(html, "<option value=\"2022\" selected>2022</option>", fixed = TRUE)
  expect_match(html, "Par catégorie", fixed = TRUE)
  expect_match(html, "il-palmares-suite", fixed = TRUE)
  expect_match(html, "--k:#b5542d", fixed = TRUE)               # jauge à la couleur de la catégorie
  expect_match(html, "Droits de mutation (frais de notaire)", fixed = TRUE)
  expect_match(html, "Balance DGFiP (M57), compte 73123", fixed = TRUE)
  expect_match(html, "Total des impôts et taxes 2022</span>", fixed = TRUE)
  expect_match(html, "il-palmares-total\" data-annee=\"2021\" hidden", fixed = TRUE)
  # Mode citoyen : quatre tuiles, sans En bref
  expect_no_match(html, "mbl-en-bref", fixed = TRUE)
  expect_no_match(html, "Comment se répartissent ses impôts\u00a0?", fixed = TRUE)
  expect_no_match(html, "Combien par habitant\u00a0?", fixed = TRUE)
  expect_true(regexpr("il-carte-palmares", html) < regexpr("il-carte-contribuables", html))
  # Mode pro : anneau des quatre catégories, détail de chacune rendu d'avance
  pro <- as.character(il_page(2020:2022, strates, fiscal, col, c(2020, 2022), mode = "pro"))
  expect_no_match(pro, "mbl-en-bref", fixed = TRUE)
  expect_match(pro, "Comment se répartissent ses impôts\u00a0?", fixed = TRUE)
  expect_true(regexpr("il-carte-palmares", pro) < regexpr("il-carte-categories", pro))
  expect_true(regexpr("il-carte-categories", pro) < regexpr("il-carte-contribuables", pro))
  expect_match(pro, "il-cat-detail\" data-bloc=\"indirectes\"", fixed = TRUE)
  expect_match(pro, "Toutes les catégories", fixed = TRUE)
  expect_match(pro, "de la catégorie", fixed = TRUE)
  expect_match(pro, "&quot;leves&quot;:", fixed = TRUE)
  expect_match(pro, "Impôts et taxes par origine", fixed = TRUE)
  expect_match(pro, "Combien par habitant\u00a0?", fixed = TRUE)
  expect_match(pro, "485.€/hab en 2022")
  expect_match(pro, "1.010 habitants")
  # Faces « année » et « évolutions » (tuile Qui paie, en mode citoyen)
  expect_match(html, "data-face=\"annee\"", fixed = TRUE)
  expect_match(html, "data-face=\"evolution\" hidden", fixed = TRUE)
  expect_match(html, "Voir les évolutions", fixed = TRUE)
  expect_match(html, "Voir une année", fixed = TRUE)
  expect_no_match(html, "il-bouton-nomenclature\" aria-haspopup", fixed = TRUE)
  # Tuile 3 : contribuables, filtres de catégories, données transmises au navigateur
  expect_match(html, "Qui paie ses impôts\u00a0?", fixed = TRUE)
  expect_match(html, "il-contrib-filtres", fixed = TRUE)
  expect_match(html, "data-bloc=\"nationaux\"", fixed = TRUE)
  expect_match(html, "aria-label=\"Part d&#39;impôts nationaux\"|aria-label=\"Part d'impôts nationaux\"")
  expect_match(html, "</span>\\s*Nationaux\\s*</button>")   # libellé court du sélecteur
  # … et sa face « évolutions » (barres dessinées dans le navigateur), même bascule que la tuile 2
  contrib <- regmatches(html, regexpr("il-carte-contribuables.*", html))
  expect_match(contrib, "data-face=\"evolution\" hidden", fixed = TRUE)
  expect_match(contrib, "il-contrib-barres", fixed = TRUE)
  expect_match(contrib, "il-contrib-legende-barres", fixed = TRUE)
  expect_equal(lengths(regmatches(contrib, gregexpr("class=\"il-contrib-filtres\"", contrib))), 2)  # sélecteur sur les deux faces
  expect_match(contrib, "Voir les évolutions", fixed = TRUE)
  expect_match(html, "data-donnees=", fixed = TRUE)
  expect_match(html, "&quot;t&quot;:&quot;mixte&quot;", fixed = TRUE)
  expect_match(html, "par la base ou par le taux\u00a0?", fixed = TRUE)
  expect_match(html, "Quels taux vote-t-elle\u00a0?", fixed = TRUE)
  # Tuile « la base ou le taux ? » en dernier : bilan de la période, détail replié
  expect_true(regexpr("Quels taux vote-t-elle\u00a0?", html, fixed = TRUE) < regexpr("par la base ou par le taux\u00a0?", html, fixed = TRUE))
  expect_match(html, "il-bilan-barre", fixed = TRUE)
  expect_match(html, "Voir année par année", fixed = TRUE)
  expect_match(html, "De 20[0-9]{2} à 2022, le produit de la")
  expect_match(html, "transféré à la commune .suppression de la taxe d.{1,5}habitation.{1,3} sans hausse")
  expect_match(html, "Avec la part départementale", fixed = TRUE)
  expect_match(html, "Moyenne des communes de 20 000 à 50 000 habitants 2022 : 31,0", fixed = TRUE)
  expect_match(html, "Moyenne des communes (France) 2022 : 29,0", fixed = TRUE)
  expect_match(html, "Moyenne des communes (France) 2022 : 22,0", fixed = TRUE)   # foncier non bâti, sans strate
  # Tuile 5 : un panneau par impôt à taux voté, choisi dans un sélecteur
  expect_match(html, "<option value=\"tfpb\">Taxe foncière (bâti)</option>", fixed = TRUE)
  expect_match(html, "<option value=\"tfpnb\">Taxe foncière (non bâti)</option>", fixed = TRUE)
  expect_match(html, "il-taux-panneau\" data-impot=\"tfpnb\" hidden", fixed = TRUE)
  expect_match(html, "Taux voté 2022 : 30,0", fixed = TRUE)
  # Taxe d'habitation des résidences secondaires : pouvoir de taux, sans série (aucun complément)
  expect_match(html, "Taux votés sans série disponible ici, taxe d.{1,5}habitation \\(résidences secondaires\\)")
  expect_match(html, "fichier de recensement des éléments d.{1,5}imposition")
  # Région : pas de taux votés
  region <- modifyList(col, list(famille = "regions", strate = "Région"))
  html <- as.character(il_page(2020:2022, NULL, list(fiscalite = fiscalite, rei = NULL, blocs = blocs_test()), region,
                               c(2020, 2022)))
  expect_match(html, "Les régions ne votent plus de taux", fixed = TRUE)
  expect_match(html, "Les régions ne votent plus de taux", fixed = TRUE)
})

test_that("l'inventaire des pouvoirs de taux distingue les impôts avec et sans série", {
  rei <- rei_test()
  compl <- data.frame(exercice = c(2024L, 2025L, 2024L, 2025L), impot = c("th", "th", "teom", "teom"),
                      taux = c(20, 21, 10, 10))
  p <- impots_pouvoir_taux("communes", c("tfpb", "teom", "sejour", "gemapi", "dmto"), rei, compl)
  expect_equal(p$id, c("tfpb", "tfpnb", "th", "teom", "sejour"))
  expect_equal(p$donnees, c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(p$precision[p$id == "sejour"], "tarifs par nuitée, dans un barème national")
  # Impôts encadrés, perçus dans la période : retenus
  p <- impots_pouvoir_taux("communes", c("tfpb", "funeraires", "electricite", "remontees"), rei, compl)
  expect_true(all(c("funeraires", "electricite", "remontees") %in% p$id))
  expect_equal(impots_pouvoir_taux("regions", c("ticpe", "octroi_mer"))$id, c("cartes_grises", "ticpe", "octroi_mer"))
  # TEOM non perçue (votée par l'intercommunalité) : pas de pouvoir de taux
  expect_false("teom" %in% impots_pouvoir_taux("communes", "tfpb", rei, compl)$id)
  # Départements : droits de mutation, sans série ; régions : cartes grises
  expect_equal(impots_pouvoir_taux("departements")$id, "dmto")
  expect_equal(impots_pouvoir_taux("regions")$id, "cartes_grises")
  # Tuile : panneaux TH (2024-2025) et TEOM, note GEMAPI
  col <- list(siren = "1", nom = "Testville", famille = "communes")
  html <- as.character(il_carte_taux(rei, NULL, col, c(2019, 2025), complements = compl,
                                     ids_percus = c("tfpb", "teom", "gemapi")))
  expect_match(html, "data-impot=\"th\" hidden", fixed = TRUE)
  expect_match(html, "2024 et 2025 seulement", fixed = TRUE)
  expect_match(html, "4 impôts", fixed = TRUE)
  expect_match(html, "GEMAPI n.{1,5}a pas de taux")
  # Liens entre les taux rappelés ; impôts sans série listés dans la tuile
  expect_match(html, "Aucun taux n'est libre", fixed = TRUE)
  # Moyennes dans le menu « + Comparer »
  # Période sans données pour la TH : signalée hors période
  html <- as.character(il_carte_taux(rei, NULL, col, c(2019, 2022), complements = compl, ids_percus = "tfpb"))
  expect_match(html, "hors de la période choisie", fixed = TRUE)
})

test_that("la tuile des taux liste les impôts sans série et propose les moyennes dans « + Comparer »", {
  rei <- rei_test()
  col <- list(siren = "1", nom = "Testville", famille = "communes")
  moy <- data.frame(exercice = 2019:2025, impot = "tfpb", groupe = "", taux = 20)
  html <- as.character(il_carte_taux(rei, moy, col, c(2019, 2025), ids_percus = c("tfpb", "sejour")))
  expect_match(html, "Elle fixe aussi le taux ou le tarif de [0-9]+ autres? impôts?")
  expect_match(html, "Taxe de séjour", fixed = TRUE)
  expect_match(html, "sf-masque-nationale", fixed = TRUE)
  expect_match(html, "data-masque=\"nationale\"", fixed = TRUE)
  expect_match(html, "gt-serie--nationale", fixed = TRUE)
})

test_that("la taxe d'habitation du classement précise résidences secondaires depuis 2021", {
  expect_equal(libelle_taxe_habitation(2023), "Taxe d'habitation sur les résidences secondaires")
  expect_equal(libelle_taxe_habitation(2021), "Taxe d'habitation sur les résidences secondaires")
  expect_match(libelle_taxe_habitation(2020), "résidences principales et secondaires", fixed = TRUE)
})

test_that("la tuile « la base ou le taux ? » propose chaque impôt et toutes leurs combinaisons", {
  rei <- rbind(rei_test(), data.frame(exercice = 2021L, dispositif = "TFPNB", destinataire = "Commune", base = 10,
                                      produit = 2.8, taux_vote = 28, tranche = 8, taux_net = 28))
  col <- list(siren = "1", nom = "Testville", famille = "communes")
  html <- as.character(il_carte_base_taux(rei, col, c(2019, 2022)))
  expect_match(html, "il-bt-panneau\" data-cle=\"tfpb\\+tfpnb\">")
  expect_match(html, "data-cle=\"tfpb\" hidden", fixed = TRUE)
  expect_match(html, "data-cle=\"tfpnb\" hidden", fixed = TRUE)
  expect_match(html, "value=\"tfpnb\"", fixed = TRUE)
  expect_match(html, "le produit des 2 impôts retenus", fixed = TRUE)
  # Un seul impôt : nommé, sans cases
  html <- as.character(il_carte_base_taux(rei_test(), col, c(2019, 2022)))
  expect_match(html, "Impôt retenu, taxe foncière sur les propriétés bâties", fixed = TRUE)
  expect_no_match(html, "il-bt-impot\"", fixed = TRUE)
})
