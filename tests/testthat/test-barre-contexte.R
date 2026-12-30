test_that("la pastille montre l'exercice, sans « comptes » ni « réalisé »", {
  ns <- shiny::NS("ve")
  html <- as.character(pastille_annee(ns, 2024, 2020:2025))
  expect_match(html, '<option value="2024" selected>2024</option>', fixed = TRUE)
  expect_no_match(html, "Comptes|réalisé")
  expect_match(html, 'title="Exercice clos"', fixed = TRUE)
  derniere <- as.character(pastille_annee(ns, 2025, 2020:2025))
  expect_match(derniere, "Dernière année disponible")
  expect_match(derniere, 'aria-label="Exercice suivant" disabled', fixed = TRUE)
})

test_that("le menu Affichage signale les réglages modifiés", {
  ns <- shiny::NS("ve")
  defaut <- as.character(menu_affichage(ligne_affichage("Unités", choix_unite(ns, "M€"))))
  expect_no_match(defaut, "mbl-affichage-actifs")
  expect_match(defaut, 'class="actif" aria-pressed="true"[^>]*>M€', perl = TRUE)
  modifie <- as.character(menu_affichage(ligne_affichage("Unités", choix_unite(ns, "k€")), actifs = 1))
  expect_match(modifie, '<span class="mbl-affichage-actifs">1</span>', fixed = TRUE)
})
