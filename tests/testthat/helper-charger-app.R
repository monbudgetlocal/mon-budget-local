# Charge les fonctions de l'app (dossier R/), comme le fait Shiny au
# démarrage. testthat exécute les tests depuis tests/testthat/.
for (fichier in list.files(file.path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(fichier, encoding = "UTF-8")
}

#' Petit référentiel de test, au format de collectivites_reference()
reference_test <- function() {
  ref <- data.frame(
    nom = c(
      "Lyon", "Saint-Denis", "Saint-Denis", "Marseille", "Vert-Saint-Denis",
      "L'Île-Saint-Denis", "Saint-Denis-de-Pile", "Mars"
    ),
    strate = "Commune",
    siren = c("216901231", "219740115", "219300662", "211300553", "217704955", "219300399", "213304025", "210701521"),
    complement = c("69", "974", "93", "13", "77", "93", "33", "07"),
    population = c(519127, 153000, 113000, 873000, 7000, 7700, 5500, 300),
    stringsAsFactors = FALSE
  )
  ref <- ref[order(-ref$population), ]
  ref$nom_normalise <- normaliser_texte(ref$nom)
  row.names(ref) <- NULL
  ref
}
