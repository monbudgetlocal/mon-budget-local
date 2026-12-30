# Agrégats OFGL recalculés depuis la balance DGFiP : contrôle au centime
# contre les montants publiés par l'OFGL, sur les cas à variante de formule
# (Ville de Paris, EPT, Métropole de Lyon, Corse) et un département.
# Panel complet (une commune par strate, une intercommunalité par type, trois
# départements, trois régions, collectivités à statut particulier) vérifié
# hors tests sur 2012-2025 : environ 7 600 montants, aucun écart.

test_that("les agrégats de l'arbre reproduisent l'OFGL au centime (cas particuliers)", {
  testthat::skip_if_offline("data.ofgl.fr")
  cas <- list(
    list(siren = "217500016", famille = "communes", profil = profil_ofgl("217500016", "communes")),
    list(siren = "200057867", famille = "gfp",
         profil = list(type = "Groupements à fiscalité propre", variantes = "ept", base = "gfp")),
    list(siren = "200046977", famille = "gfp", profil = profil_ofgl("200046977", "gfp")),
    list(siren = "200076958", famille = "departements", profil = profil_ofgl("200076958", "departements")),
    list(siren = "225900018", famille = "departements",
         profil = list(type = "Départements", variantes = character(), base = "departements"))
  )
  cache <- tempfile()
  for (x in cas) {
    a <- arbre_ofgl(balance_dgfip(x$siren, x$famille, 2024, cache), x$profil)
    ctrl <- controle_ofgl(attr(a, "totaux"), agregats_publies_ofgl(x$siren, x$profil, cache), 2024)
    ctrl <- ctrl[!is.na(ctrl$publie), ]
    expect_gt(nrow(ctrl), 15)
    expect_equal(max(abs(ctrl$ecart)), 0, info = x$siren)
  }
})
