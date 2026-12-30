# Dépenses d'équipement par fonction, sur plusieurs exercices, pour la
# rubrique Investissement et le catalogue de l'explorateur.
#
# Contraintes des données (balances DGFiP nature × fonction) :
#   - publiées à partir de 2012 ;
#   - absentes pour les communes de moins de 3 500 habitants ;
#   - les fonctions dépendent de la nomenclature (M14, M52, M71, puis M57) :
#     seules les années de la nomenclature la plus récente sont comparables
#     fonction par fonction (pas de table de correspondance) ;
#   - pas de moyenne de strate par fonction (l'OFGL ne la publie pas).

SEUIL_POPULATION_FONCTIONS <- 3500

#' Historique des dépenses d'équipement par fonction
#'
#' @param siren,famille,population collectivité (famille DGFiP)
#' @param charger chargeur des balances par fonction (remplaçable en test)
#' @param convertir TRUE pour reclasser en M57 les années tenues dans une
#'   autre nomenclature (table CORRESPONDANCE_FONCTIONS_M57, estimation)
#' @return list(par_fonction = equipement_par_fonction() restreint à la
#'   nomenclature la plus récente, toutes = toutes les années (chacune dans
#'   sa nomenclature), nomenclature, ruptures = années écartées, raison =
#'   texte si aucune donnée) ; en mode converti, aussi converties = années
#'   reclassées, origines = nomenclatures d'origine, fiabilite = parts par
#'   exercice, fonction et fiabilité (data.frame)
historique_equipement_fonction <- function(siren, famille, population = NA_real_,
                                           charger = balances_fonction_dgfip, convertir = FALSE) {
  vide <- list(par_fonction = NULL, toutes = NULL, nomenclature = NULL, ruptures = integer(), raison = NULL,
               converties = integer(), convertir = convertir)
  if (identical(famille, "communes") && !is.na(population) && population < SEUIL_POPULATION_FONCTIONS) {
    vide$raison <- "Pas de présentation par fonction pour les communes de moins de 3 500 habitants"
    return(vide)
  }
  balance <- tryCatch(charger(siren), error = function(e) NULL)
  conversion <- NULL
  if (convertir && !is.null(balance) && nrow(balance) > 0) {
    balance <- convertir_balance_m57(balance)
    conversion <- detail_conversion(balance)
  }
  par_fonction <- if (!is.null(balance) && nrow(balance) > 0) equipement_par_fonction(balance)
  if (is.null(par_fonction) || nrow(par_fonction) == 0) {
    vide$raison <- "Présentation par fonction non publiée pour cette collectivité"
    return(vide)
  }
  famille_nomenclature <- substr(par_fonction$nomenclature, 1, 3)
  reference <- famille_nomenclature[which.max(par_fonction$exercice)]
  garde <- famille_nomenclature == reference
  list(par_fonction = par_fonction[garde, ], toutes = par_fonction, nomenclature = reference,
       ruptures = sort(unique(par_fonction$exercice[!garde])), raison = NULL, convertir = convertir,
       converties = if (!is.null(conversion)) sort(unique(conversion$exercice)) else integer(),
       origines = if (!is.null(conversion)) unique(conversion$origine) else character(),
       fiabilite = conversion)
}

#' Fiabilité de la conversion par exercice et fonction M57 : part des
#' montants convertis par une règle exacte, de regroupement ou approximative
#' @param balance_convertie résultat de convertir_balance_m57()
#' @keywords internal
detail_conversion <- function(balance_convertie) {
  e <- lignes_equipement_fonction(balance_convertie)
  e <- e[e$fiabilite != "M57", ]
  if (nrow(e) == 0) return(NULL)
  e$fonction <- ifelse(e$fonction %in% c(FONCTION_NON_VENTILABLE, FONCTION_NON_REPARTIE), e$fonction,
                       substr(e$fonction, 1, 1))
  e$origine <- substr(e$origine_nomenclature, 1, 3)
  res <- aggregate(montant ~ exercice + fonction + origine + fiabilite, data = e, FUN = sum)
  res$part <- 100 * res$montant / ave(res$montant, res$exercice, res$fonction, FUN = sum)
  res
}

#' Texte de bulle : origine et fiabilité d'un montant converti
#' @keywords internal
texte_conversion <- function(fonctions, exercice, fonction) {
  f <- fonctions$fiabilite
  if (is.null(f)) return(rep("", length(exercice)))
  vapply(seq_along(exercice), function(i) {
    x <- f[f$exercice == exercice[i] & f$fonction == fonction[i] & f$montant != 0, ]
    if (nrow(x) == 0) return("")
    x <- x[order(-x$part), ]
    sprintf("\nConverti depuis la %s (estimation) : %s", x$origine[1],
            paste(sprintf("%s %% %s", format_nombre(x$part, 0), x$fiabilite), collapse = ", "))
  }, "")
}

#' Identifiant de catalogue d'une fonction
id_fonction <- function(code) paste0("fonction_", code)

#' Fiches de catalogue des fonctions de la collectivité (nomenclature la
#' plus récente, opérations non ventilables exclues)
#' @param fonctions résultat de historique_equipement_fonction()
variables_fonctions <- function(fonctions) {
  pf <- fonctions$par_fonction
  if (is.null(pf) || nrow(pf) == 0) return(list())
  pf <- pf[pf$ventilable, ]
  codes <- sort(unique(pf$fonction))
  depuis <- min(pf$exercice)
  fiches <- lapply(codes, function(code) {
    variable_catalogue(
      id_fonction(code), "Équipement par fonction", unique(pf$libelle[pf$fonction == code])[1],
      paste0("Dépenses d'équipement, subventions d'équipement versées comprises, consacrées à cette fonction ",
             sprintf("(nomenclature %s, données comparables depuis %s). ", fonctions$nomenclature, depuis),
             "Pas de moyenne de strate par fonction.")
    )
  })
  stats::setNames(fiches, vapply(fiches, `[[`, "", "id"))
}

#' Ajoute aux indicateurs une colonne par fonction (NA hors des années comparables)
ajouter_colonnes_fonctions <- function(ind, fonctions) {
  pf <- fonctions$par_fonction
  if (is.null(ind) || is.null(pf) || nrow(pf) == 0) return(ind)
  comparables <- ind$exercice %in% pf$exercice
  for (code in unique(pf$fonction[pf$ventilable])) {
    x <- pf[pf$fonction == code, ]
    montant <- x$montant[match(ind$exercice, x$exercice)]
    # Année comparable sans dépense pour cette fonction : zéro, pas de trou
    ind[[id_fonction(code)]] <- ifelse(comparables & is.na(montant), 0, montant)
  }
  ind
}

#' Catalogue complet d'une collectivité : agrégats, ratios et fonctions
catalogue_collectivite <- function(fonctions = NULL) {
  c(CATALOGUE_VARIABLES, variables_ofgl(), if (!is.null(fonctions)) variables_fonctions(fonctions))
}
