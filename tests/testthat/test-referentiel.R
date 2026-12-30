# Extrait au format des listes OFGL (carto_liste_*), avec les cas
# particuliers : collectivité unique, Paris, Métropole de Lyon, Alsace,
# EPT, commune isolée, commune de la Métropole du Grand Paris.
listes_ofgl_test <- function() {
  regions <- data.frame(
    siren_reg = c("237500079", "200076958", "200053767", "200052264", "234400034"),
    insee_reg = c("11", "94", "84", "44", "52"),
    nom_reg = c("Île-de-France", "Corse", "Auvergne-Rhône-Alpes", "Grand Est", "Pays de la Loire")
  )
  departements <- data.frame(
    siren_dep = c("217500016", "200076958", "200046977", "226900017", "200094332", "229300082", "228500016"),
    insee_dep = c("75", "20", "691", "69", "67A", "93", "85"),
    nom_dep = c("Paris", "Corse", "Métropole de Lyon", "Rhône", "Alsace", "Seine-Saint-Denis", "Vendée"),
    siren_reg = c("237500079", "200076958", "200053767", "200053767", "200052264", "237500079", "234400034")
  )
  gfps <- data.frame(
    categ_gfp = c("GFP", "GFP", "EPT", "EPT", "CI"),
    siren_gfp = c("200054781", "200046977", "200057875", "217500016", "218501138"),
    nom_gfp = c("Métropole du Grand Paris", "Métropole de Lyon", "Est Ensemble", "Paris", "L'Île-d'Yeu"),
    siren_dep = c("217500016", "200046977", "229300082", "217500016", "228500016"),
    siren_reg = c("237500079", "200053767", "237500079", "237500079", "234400034")
  )
  communes <- data.frame(
    siren_com = c("217500016", "217500016", "219300480", "219300480", "216901231", "218501138", "212000046"),
    insee_com = c("75056", "75056", "93048", "93048", "69123", "85113", "2A004"),
    nom_com = c("Paris", "Paris", "Montreuil", "Montreuil", "Lyon", "L'Île-d'Yeu", "Ajaccio"),
    categ_gfp = c("GFP", "EPT", "EPT", "GFP", "GFP", "CI", "GFP"),
    siren_gfp = c("200054781", "217500016", "200057875", "200054781", "200046977", "218501138", "242010056"),
    siren_dep = c("217500016", "217500016", "229300082", "229300082", "200046977", "228500016", "200076958"),
    siren_reg = c("237500079", "237500079", "237500079", "237500079", "200053767", "234400034", "200076958")
  )
  list(regions = regions, departements = departements, gfps = gfps, communes = communes)
}

construire_test <- function(populations = data.frame(siren = character(), ptot = character())) {
  l <- listes_ofgl_test()
  construire_referentiel_collectivites(l$regions, l$departements, l$gfps, l$communes, populations)
}

test_that("chaque collectivité figure une seule fois", {
  ref <- construire_test()
  expect_false(anyDuplicated(ref$siren) > 0)
})

test_that("une collectivité unique est gardée côté Région", {
  ref <- construire_test()
  corse <- ref[ref$siren == "200076958", ]
  expect_equal(corse$strate, "Région")
  expect_equal(corse$complement, "collectivité unique")
  expect_true(is.na(ref$complement[ref$siren == "237500079"]))
})

test_that("Paris est gardée côté Commune uniquement", {
  ref <- construire_test()
  expect_equal(ref$strate[ref$siren == "217500016"], "Commune")
})

test_that("la Métropole de Lyon est une intercommunalité à statut particulier", {
  ref <- construire_test()
  lyon <- ref[ref$siren == "200046977", ]
  expect_equal(lyon$strate, "Intercommunalité")
  expect_equal(lyon$complement, "statut particulier")
  expect_true("226900017" %in% ref$siren)  # le Rhône reste un département
})

test_that("l'Alsace porte le nom de la Collectivité européenne d'Alsace", {
  ref <- construire_test()
  alsace <- ref[ref$siren == "200094332", ]
  expect_equal(alsace$strate, "Département")
  expect_equal(alsace$nom, "Collectivité européenne d'Alsace")
})

test_that("les EPT ont leur numéro, les communes isolées ne sont pas des intercommunalités", {
  ref <- construire_test()
  expect_equal(ref$complement[ref$siren == "200057875"], "T8")
  expect_equal(ref$strate[ref$siren == "218501138"], "Commune")
  expect_true(is.na(ref$siren_gfp[ref$siren == "218501138"]))
})

test_that("un EPT sans numéro connu arrête la construction", {
  l <- listes_ofgl_test()
  l$gfps$siren_gfp[3] <- "200099999"
  expect_error(
    construire_referentiel_collectivites(l$regions, l$departements, l$gfps, l$communes,
                                         data.frame(siren = character(), ptot = character())),
    "EPT sans numéro"
  )
})

test_that("une commune du Grand Paris est rattachée à la Métropole et à son EPT", {
  ref <- construire_test()
  montreuil <- ref[ref$siren == "219300480", ]
  expect_equal(nrow(montreuil), 1)
  expect_equal(montreuil$siren_gfp, "200054781")
  expect_equal(montreuil$siren_ept, "200057875")
  expect_equal(montreuil$complement, "93")
})

test_that("le département affiché d'une commune vient du code INSEE", {
  ref <- construire_test()
  expect_equal(ref$complement[ref$siren == "212000046"], "2A")
  expect_equal(code_departement_insee(c("97411", "2B033", "01001")), c("974", "2B", "01"))
})

test_that("la population est rattachée par SIREN et sert au classement", {
  ref <- construire_test(data.frame(siren = c("216901231", "219300480"), ptot = c("519127", "111000")))
  expect_equal(ref$population[ref$siren == "216901231"], 519127)
  communes <- ref[ref$strate == "Commune", ]
  expect_equal(communes$siren[1:2], c("216901231", "219300480"))
})

test_that("chaque collectivité indique sa famille de balances DGFiP", {
  ref <- construire_test()
  famille <- function(siren) ref$famille_dgfip[ref$siren == siren]
  expect_equal(famille("200076958"), "departements")  # Corse : collectivité unique
  expect_equal(famille("237500079"), "regions")
  expect_equal(famille("200094332"), "departements")  # Alsace
  expect_equal(famille("200046977"), "gfp")           # Métropole de Lyon
  expect_equal(famille("200057875"), "gfp")           # EPT
  expect_equal(famille("217500016"), "communes")      # Paris
})

test_that("départements et intercommunalités reçoivent leurs numéros de département", {
  ref <- data.frame(
    siren = c("c1", "c2", "c3", "d59", "e1", "e2", "ept"),
    strate = c("Commune", "Commune", "Commune", "Département", "Intercommunalité", "Intercommunalité", "Intercommunalité"),
    complement = c("59", "59", "62", NA, NA, "statut particulier", "T5"),
    siren_gfp = c("e1", "e1", "e2", NA, NA, NA, NA),
    siren_ept = c(NA, NA, "ept", NA, NA, NA, NA),
    siren_dep = c("d59", "d59", "d62", NA, NA, NA, NA), stringsAsFactors = FALSE)
  r <- completer_numeros_departement(ref)
  expect_equal(r$complement[r$siren == "d59"], "59")
  expect_equal(r$complement[r$siren == "e1"], "59")
  expect_equal(r$complement[r$siren == "e2"], "62 · statut particulier")
  expect_equal(r$complement[r$siren == "ept"], "62 · T5")
  expect_equal(r$complement[r$strate == "Commune"], c("59", "59", "62"))
  ref$siren_gfp[3] <- "e1"
  expect_equal(completer_numeros_departement(ref)$complement[2 + 3], "59, 62")
})

test_that("nom suivi de son complément entre parenthèses", {
  expect_equal(nom_avec_complement(c("Annecy", "Lyon", "Nord"), c("74", NA, "")), c("Annecy (74)", "Lyon", "Nord"))
  expect_equal(nom_avec_complement("Vézelay", NULL), "Vézelay")
})
