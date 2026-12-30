# Collectivités à mettre en cache avant un déploiement : sélection commune à
# 09_prechauffer_cache.R et 09_progression.R

#' @param seuil population minimale des communes
#' @return lignes du référentiel, des plus peuplées aux moins peuplées, avec
#'   la colonne `groupe` (strate détaillée)
selection_cache <- function(seuil = 40000) {
  ref <- readRDS(file.path("data-raw", "collectivites_reference.rds"))
  groupements <- readRDS(file.path("data-raw", "banatic.rds"))$groupements
  # Nature BANATIC ; à défaut, d'après le nom
  nature <- groupements$nature[match(ref$siren, groupements$siren)]
  nature <- ifelse(is.na(nature), sub(" .*", "", ref$nom), nature)
  libelles <- c(METRO = "Métropoles", MET69 = "Métropoles", CU = "Communautés urbaines",
                CA = "Communautés d'agglomération", EPT = "Territoires du Grand Paris")
  ref$groupe <- NA_character_
  ref$groupe[ref$strate == "Région"] <- "Régions"
  ref$groupe[ref$strate == "Département"] <- "Départements"
  communes <- ref$strate == "Commune" & !is.na(ref$population) & ref$population >= seuil
  ref$groupe[communes] <- ifelse(ref$population[communes] >= 100000, "Communes de 100 000 hab. et plus",
                                 "Autres communes")
  # Toutes les intercommunalités sauf les communautés de communes
  epci <- ref$strate == "Intercommunalité" & nature != "CC"
  ref$groupe[epci] <- ifelse(nature[epci] %in% names(libelles), libelles[nature[epci]], "Autres intercommunalités")
  ref <- ref[!is.na(ref$groupe), ]
  ref[order(-ref$population), ]
}
