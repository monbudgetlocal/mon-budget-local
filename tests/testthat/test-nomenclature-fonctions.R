test_that("les sous-fonctions M57 portent les libellés officiels du tome II", {
  officiel <- function(code) libelle_sous_fonction(code, "M57", "officiel")
  expect_equal(officiel("52"), "Politique de la ville")
  expect_equal(officiel("55"), "Habitat (logement)")
  expect_equal(officiel("73"), "Actions en matière de gestion des eaux")
  expect_equal(officiel("74"), "Politique de l'air")
  expect_equal(officiel("87"), "Circulations douces")
  expect_equal(officiel("43"), "APA")
  expect_equal(libelle_sous_fonction("44", "M57"), "RSA et insertion")
  expect_equal(libelle_sous_fonction("01", "M57"), "Non réparti par domaine (impôts, dotations, dette)")
})

test_that("les codes ont le sens de leur nomenclature", {
  expect_equal(libelle_sous_fonction("64", "M14"), "Crèches et garderies")
  expect_equal(libelle_sous_fonction("64", "M57"), "Attractivité et rayonnement")
  expect_equal(libelle_sous_fonction("56", "M52"), "RSA et insertion")
  expect_equal(libelle_sous_fonction("22", "M71"), "Lycées")
  expect_equal(libelle_sous_fonction("21", "M57 abrégée"), "Écoles maternelles et élémentaires")
})

test_that("un code inconnu reste lisible", {
  expect_equal(libelle_sous_fonction("28", "M14", "officiel"), "Sous-fonction 28")
  expect_equal(libelle_sous_fonction("28", "M14"), "Enseignement et formation : autres actions")
})

test_that("toutes les nomenclatures ont des codes uniques à deux chiffres", {
  for (t in SOUS_FONCTIONS) {
    expect_false(anyDuplicated(t$code) > 0)
    expect_true(all(grepl("^[0-9]{2}$", t$code)))
    expect_true(all(nzchar(t$citoyen)))
  }
})

test_that("les chapitres fonctionnels des régions sont ramenés à la fonction", {
  codes <- c("90222", "93222", "9044", "9343", "900201", "921", "923", "940", "941")
  expect_equal(decoder_chapitres_fonctionnels(codes),
               c("222", "222", "44", "43", "0201", "01", "01", "01", "01"))
  # Codage direct (communes, départements) : inchangé
  directs <- c("01", "020", "4212", "93", "9")
  expect_equal(decoder_chapitres_fonctionnels(directs), directs)
  b <- data.frame(siren = c("1", "1", "2", "2"), exercice = 2025, type_budget = "principal",
                  fonction = c("90222", "940", "212", "01"))
  expect_equal(decoder_balance_fonction(b)$fonction, c("222", "01", "212", "01"))
})
