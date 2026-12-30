# Moteur des agrégats OFGL (R/agregats_ofgl_moteur.R)

ligne_m <- function(compte, sens, montant, operation = "reel") {
  data.frame(siren = "1", exercice = 2024L, budget = "b", type_budget = "principal",
             libelle_budget = "B", nomenclature = "M57", compte = compte,
             operation = operation, sens = sens, montant = montant, source = "test",
             stringsAsFactors = FALSE)
}
COMMUNE <- list(type = "Communes", variantes = character(), base = "communes")

test_that("les formules suivent le type, l'exercice, la nomenclature et la variante", {
  expect_equal(formule_ofgl("Frais de personnel", COMMUNE, 2024, "M57"), "DN621 + DN631 + DN633 + DN64")
  # Exercice postérieur aux formules publiées : dernier millésime
  expect_equal(formule_ofgl("Frais de personnel", COMMUNE, 2099, "M57"),
               formule_ofgl("Frais de personnel", COMMUNE, max(formules_ofgl()$formules$annee), "M57"))
  expect_true(is.na(formule_ofgl("Frais de personnel", COMMUNE, 2011, "M57")))
  # Nomenclature abrégée sans formule propre : formule développée
  expect_false(is.na(formule_ofgl("Frais de personnel", COMMUNE, 2024, "M57A")))
  # Variantes : Ville de Paris, EPT, Métropole de Lyon, CTU
  paris <- profil_ofgl("217500016", "communes")
  expect_equal(paris$variantes, c("paris", "mgp"))
  ept <- list(type = "Groupements à fiscalité propre", variantes = "ept", base = "gfp")
  gfp <- list(type = "Groupements à fiscalité propre", variantes = character(), base = "gfp")
  expect_match(formule_ofgl("Impôts locaux", ept, 2024, "M57"), "CN74752")
  expect_no_match(formule_ofgl("Impôts locaux", gfp, 2024, "M57"), "CN74752")
  lyon <- profil_ofgl("200046977", "gfp")
  expect_equal(formule_ofgl("Allocations RSA", lyon, 2024, "M57"), "DN6515 + DN6517")
  expect_true(is.na(formule_ofgl("Allocations RSA", gfp, 2024, "M57")))
  corse <- profil_ofgl("200076958", "departements")
  expect_equal(corse$type, "Régions")
  expect_equal(corse$base, "regions")
})

test_that("les renvois entre agrégats sont développés en termes élémentaires", {
  t <- termes_ofgl("Dépenses d'investissement", COMMUNE, 2024, "M57")
  expect_true(all(t$code %in% c("D", "C", "MIND")))
  expect_true(all(c("20", "16", "16449") %in% t$prefixe))
  expect_equal(sum(t$code == "MIND"), 2)   # minimum(D16449 ; C16449), minimum(D166 ; C166)
  expect_null(termes_ofgl("Agrégat inconnu", COMMUNE, 2024, "M57"))
})

test_that("la ventilation est additive et reproduit les définitions", {
  b <- rbind(
    ligne_m("64111", "debit", 500), ligne_m("6419", "credit", 20),
    ligne_m("1641", "debit", 90), ligne_m("16449", "debit", 300), ligne_m("16449", "credit", 999),
    ligne_m("2313", "debit", 150), ligne_m("6811", "debit", 999, operation = "ordre")
  )
  v <- ventiler_ofgl(b, c("Frais de personnel", "Remboursements d'emprunts hors GAD", "Dépenses de fonctionnement"), COMMUNE)
  tot <- totaux_ofgl(v)
  expect_equal(tot[["Frais de personnel"]], 480)
  expect_equal(tot[["Dépenses de fonctionnement"]], 480)          # dotations d'ordre exclues
  expect_equal(tot[["Remboursements d'emprunts hors GAD"]], 90)   # 90 + 300 − min(300 ; 999)
  expect_setequal(v$compte[v$agregat == "Frais de personnel"], c("6419", "64111"))
  expect_equal(attr(v, "formules")[["Frais de personnel"]], "DN621 + DN631 + DN633 + DN64")
  # Avec fonction : la somme sur les fonctions redonne l'agrégat
  b$fonction <- c("212", "212", NA, NA, NA, "212", NA)
  vf <- ventiler_ofgl(b, "Frais de personnel", COMMUNE)
  expect_equal(totaux_ofgl(vf), totaux_ofgl(v)["Frais de personnel"])
  expect_equal(unique(ventiler_ofgl(b, "Remboursements d'emprunts hors GAD", COMMUNE)$fonction), "01")
})

test_that("le contrôle compare aux montants publiés", {
  pub <- data.frame(exercice = c(2024L, 2024L), agregat = c("A", "B"), montant = c(10, 20))
  c <- controle_ofgl(c(A = 10, B = 19.5, C = 3), pub, 2024)
  expect_equal(c$ecart, c(0, -0.5, NA))
})
