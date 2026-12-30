# Module Mode citoyen : rubriques propres, mise en page via mod_mode.R

#' Rubriques du mode citoyen (tuiles d'accueil = entrées du menu)
mod_citoyen_rubriques <- function() {
  list(
    list(
      id = "vue_ensemble", icone = "bar-chart",
      titre = "Vue d'ensemble",
      description = "Les grands chiffres de votre collectivité.",
      module = list(ui = mod_vue_ensemble_ui, server = mod_vue_ensemble_server)
    ),
    list(
      id = "recettes_depenses", icone = "euro",
      titre = "Recettes & dépenses",
      description = "D'où viennent les moyens financiers de la collectivité et à quoi servent-ils ?",
      module = list(ui = mod_recettes_depenses_ui, server = mod_recettes_depenses_server)
    ),
    list(
      id = "sante_financiere", icone = "activity",
      titre = "Santé financière",
      description = "Ma collectivité est-elle en bonne santé financière ?",
      module = list(ui = mod_sante_financiere_ui, server = mod_sante_financiere_server)
    ),
    list(
      id = "investissement", icone = "building",
      titre = "Investissement",
      description = "Dans quoi ma collectivité investit-elle et comment finance-t-elle ces investissements ?",
      module = list(ui = mod_investissement_ui, server = mod_investissement_server)
    ),
    list(
      id = "dette", icone = "trending-down",
      titre = "Dette",
      description = "Comment ma collectivité recourt-elle à l'endettement ?",
      module = list(ui = mod_dette_ui, server = mod_dette_server)
    ),
    list(
      id = "impots_locaux", icone = "receipt",
      titre = "Impôts locaux",
      description = "Quels impôts financent ma collectivité ?",
      module = list(ui = mod_impots_locaux_ui, server = mod_impots_locaux_server)
    ),
    list(
      id = "intercommunalite", icone = "users",
      titre = "Intercommunalité",
      description = "Qui exerce quoi entre la commune, l'intercommunalité et les syndicats et quels flux financiers circulent entre eux ?",
      module = list(ui = mod_intercommunalite_ui, server = mod_intercommunalite_server),
      # Sans objet pour les régions et départements (menu et tuile désactivés)
      sans_objet = STRATES_SANS_INTERCOMMUNALITE
    ),
    list(
      id = "comparer", icone = "balance",
      titre = "Comparer",
      description = "Comparez votre collectivité à des collectivités similaires.",
      module = list(ui = mod_comparer_ui, server = mod_comparer_server)
    ),
    list(
      id = "explorer_comptes", icone = "search",
      titre = "Explorer les comptes",
      description = "Suivez dans le temps une ou deux variables du budget et comparez votre collectivité à des collectivités similaires.",
      module = list(ui = mod_explorer_ui, server = mod_explorer_server)
    )
  )
}

#' Interface du mode citoyen
#' @param id identifiant du module
mod_citoyen_ui <- function(id) {
  mod_mode_ui(id, mod_citoyen_rubriques(), libelle_accueil_mode = "Accueil citoyen·ne",
              recherche_d_abord = TRUE)
}

#' Logique du mode citoyen
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal partagé portant la collectivité
#'   sélectionnée (défini dans app.R, pour persister entre les pages/modes)
#' @return liste de reactiveVal (retour_accueil_globale, changer_mode)
mod_citoyen_server <- function(id, collectivite_rv) {
  mod_mode_server(id, mod_citoyen_rubriques(), collectivite_rv)
}
