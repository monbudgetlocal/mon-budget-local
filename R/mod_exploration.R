# Module Mode exploration : données agrégées, cartes, comparaisons à grande
# échelle — sans collectivité sélectionnée (pas de barre de recherche).
# Mise en page via mod_mode.R.

#' Rubriques du mode exploration (tuiles d'accueil = entrées du menu)
mod_exploration_rubriques <- function() {
  list(
    list(
      id = "echantillon_dynamique", icone = "activity",
      titre = "Analyse dynamique d'un échantillon",
      description = "Composez un échantillon de collectivités et voyez quels postes de dépenses et de recettes montent, si la tendance est générale et qui la tire.",
      module = list(ui = mod_echantillon_dynamique_ui, server = mod_echantillon_dynamique_server)
    ),
    list(
      id = "echantillon_dynamique_fonction", icone = "layers",
      titre = "Analyse dynamique des recettes et des dépenses d'un échantillon (par fonction)",
      description = "Quelles politiques publiques d'un échantillon montent, si la tendance est générale et qui la tire ; croisement possible avec un chapitre de nature.",
      module = list(ui = mod_echantillon_fonction_ui, server = mod_echantillon_fonction_server)
    ),
    list(
      id = "echantillon_investissement", icone = "building",
      titre = TITRE_ECHANTILLON_INVESTISSEMENT,
      description = "Composez un échantillon de collectivités et voyez quels postes d'investissement montent ou reculent, si la tendance est générale et qui la tire.",
      module = list(ui = mod_echantillon_investissement_ui, server = mod_echantillon_investissement_server)
    ),
    list(
      id = "echantillon_investissement_fonction", icone = "layers",
      titre = TITRE_ECHANTILLON_INVESTISSEMENT_FONCTION,
      description = "Vers quelles politiques publiques se porte l'investissement d'un échantillon, si la tendance est générale et qui la tire ; croisement possible avec un chapitre de nature.",
      module = list(ui = mod_echantillon_investissement_fonction_ui, server = mod_echantillon_investissement_fonction_server)
    ),
    list(
      id = "comparer_sante", icone = "balance",
      titre = "Comparer la santé financière des collectivités",
      description = "Situer les collectivités d'un échantillon les unes par rapport aux autres selon leur épargne et le poids de leur dette.",
      module = list(ui = mod_sante_comparee_ui, server = mod_sante_comparee_server)
    ),
    list(
      id = "cartographier", icone = "map",
      titre = "Cartographier les finances locales",
      description = "Visualisez sur une carte les indicateurs financiers, par commune, intercommunalité, département ou région."
    )
  )
}

#' Interface du mode exploration
#' @param id identifiant du module
mod_exploration_ui <- function(id) {
  mod_mode_ui(
    id, rubriques_publiees("exploration", mod_exploration_rubriques()),
    libelle_accueil_mode = "Accueil exploration",
    avec_selecteur = FALSE
  )
}

#' Logique du mode exploration
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal partagé (non utilisé ici, mais conservé
#'   tel quel pour être retrouvé en revenant au mode citoyen)
#' @return liste de reactiveVal (retour_accueil_globale, changer_mode)
mod_exploration_server <- function(id, collectivite_rv) {
  mod_mode_server(id, rubriques_publiees("exploration", mod_exploration_rubriques()), collectivite_rv, avec_selecteur = FALSE)
}
