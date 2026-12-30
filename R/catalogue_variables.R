# Catalogue des variables de la rubrique « Explorer les comptes » : une
# fiche par variable (famille, libellé citoyen, aide, nature), calculée à
# partir des indicateurs déjà produits pour les autres rubriques
# (historique_vue_ensemble() pour la collectivité, series_strate_ofgl()
# pour la moyenne de strate, par habitant). Définitions OFGL.
#
# Deux natures :
#   - « montant » : en euros, présentable en montant, par habitant, en % des
#     recettes ou des dépenses de fonctionnement, ou en base 100 ;
#   - « ratio » : unité propre (%, années), présenté tel quel.

#' Fiche d'une variable
#' @keywords internal
variable_catalogue <- function(id, famille, libelle, aide, nature = "montant", unite = "€") {
  list(id = id, famille = famille, libelle = libelle, aide = aide, nature = nature, unite = unite)
}

CATALOGUE_VARIABLES <- list(
  variable_catalogue("rrf", "Fonctionnement", "Recettes de fonctionnement",
                     "Recettes réelles de fonctionnement, hors cessions d'immobilisations (comptes 7)."),
  variable_catalogue("drf", "Fonctionnement", "Dépenses de fonctionnement",
                     "Dépenses réelles de fonctionnement (comptes 6), intérêts de la dette compris."),
  variable_catalogue("personnel", "Fonctionnement", "Dépenses de personnel",
                     "Rémunérations et charges du personnel (comptes 621, 631, 633 et 64), nettes des remboursements."),
  variable_catalogue("impots_taxes", "Fonctionnement", "Impôts et taxes",
                     "Impôts locaux, fractions d'impôts nationaux et autres taxes (comptes 73), nets des reversements."),
  variable_catalogue("dgf", "Fonctionnement", "Dotation globale de fonctionnement",
                     "Principale dotation de l'État (compte 741). Les régions n'en perçoivent plus depuis 2018, une fraction de TVA l'ayant remplacée."),
  variable_catalogue("epargne_gestion", "Fonctionnement", "Épargne de gestion",
                     "Recettes moins dépenses de fonctionnement, hors intérêts de la dette et opérations exceptionnelles."),
  variable_catalogue("epargne_brute", "Fonctionnement", "Épargne brute",
                     "Recettes moins dépenses de fonctionnement, ce qui reste pour rembourser la dette et investir."),
  variable_catalogue("epargne_nette", "Fonctionnement", "Épargne nette",
                     "Épargne brute moins capital de la dette remboursé, ce qui reste pour investir sans emprunter."),
  variable_catalogue("depenses_equipement", "Investissement", "Dépenses d'équipement",
                     "Travaux, acquisitions et équipements de la collectivité (comptes 20, 21 et 23, hors subventions versées)."),
  variable_catalogue("subventions_equipement", "Investissement", "Subventions d'équipement versées",
                     "Subventions versées à d'autres pour financer leurs investissements (compte 204)."),
  variable_catalogue("investissement", "Investissement", "Dépenses d'investissement (hors dette)",
                     "Dépenses d'équipement et subventions d'équipement versées."),
  variable_catalogue("encours_dette", "Dette", "Encours de la dette",
                     "Capital restant dû au 31 décembre (comptes 16, hors intérêts courus non échus)."),
  variable_catalogue("emprunts", "Dette", "Nouveaux emprunts",
                     "Emprunts encaissés dans l'année, hors gestion active de la dette (refinancements, crédits renouvelables)."),
  variable_catalogue("capital_rembourse", "Dette", "Capital remboursé",
                     "Remboursement du capital des emprunts, hors gestion active de la dette."),
  variable_catalogue("flux_net_dette", "Dette", "Endettement net",
                     "Nouveaux emprunts moins capital remboursé. La dette augmente quand il est positif et diminue quand il est négatif."),
  variable_catalogue("interets", "Dette", "Intérêts de la dette",
                     "Charges financières de l'année (comptes 66)."),
  variable_catalogue("annuite", "Dette", "Annuité de la dette",
                     "Capital remboursé et intérêts payés dans l'année."),
  variable_catalogue("taux_epargne", "Ratios", "Taux d'épargne brute",
                     "Épargne brute en % des recettes de fonctionnement. La vigilance commence sous 15 %, l'alerte sous 10 %.",
                     nature = "ratio", unite = "%"),
  variable_catalogue("taux_epargne_gestion", "Ratios", "Taux d'épargne de gestion",
                     "Épargne de gestion en % des recettes de fonctionnement.", nature = "ratio", unite = "%"),
  variable_catalogue("capacite_desendettement", "Ratios", "Capacité de désendettement",
                     "Encours de la dette divisé par l'épargne brute, soit le nombre d'années nécessaires pour rembourser toute la dette.",
                     nature = "ratio", unite = "ans"),
  variable_catalogue("taux_apparent", "Ratios", "Taux d'intérêt apparent",
                     "Intérêts de l'année divisés par l'encours moyen (31 décembre de l'année et de la précédente).",
                     nature = "ratio", unite = "%"),
  variable_catalogue("taux_epargne_nette", "Ratios", "Taux d'épargne nette",
                     "Épargne nette en % des recettes de fonctionnement. Négatif, il signifie que la collectivité emprunte pour rembourser sa dette.",
                     nature = "ratio", unite = "%"),
  variable_catalogue("marge_autofinancement", "Ratios", "Fonctionnement et remboursement de la dette, rapportés aux recettes",
                     paste("Dépenses de fonctionnement et capital remboursé, en % des recettes de fonctionnement (ratio",
                           "réglementaire R7). Au-delà de 100 %, les recettes ne suffisent plus à couvrir les deux."),
                     nature = "ratio", unite = "%"),
  variable_catalogue("taux_endettement", "Ratios", "Dette rapportée aux recettes de fonctionnement",
                     "Encours de la dette en % des recettes de fonctionnement (ratio réglementaire R9).",
                     nature = "ratio", unite = "%"),
  variable_catalogue("part_personnel", "Ratios", "Part du personnel dans les dépenses de fonctionnement",
                     "Dépenses de personnel en % des dépenses de fonctionnement (ratio réglementaire R6).",
                     nature = "ratio", unite = "%"),
  variable_catalogue("effort_equipement", "Ratios", "Dépenses d'équipement rapportées aux recettes de fonctionnement",
                     "Dépenses d'équipement en % des recettes de fonctionnement (ratio réglementaire R8).",
                     nature = "ratio", unite = "%"),
  variable_catalogue("rigidite", "Ratios", "Rigidité des dépenses",
                     paste("Dépenses de personnel et intérêts de la dette, en % des dépenses de fonctionnement, soit la part",
                           "des dépenses difficiles à réduire à court terme."), nature = "ratio", unite = "%"),
  variable_catalogue("evolution_drf", "Ratios", "Évolution des dépenses de fonctionnement",
                     "Variation des dépenses de fonctionnement par rapport à l'année précédente, en %.",
                     nature = "ratio", unite = "%"),
  variable_catalogue("evolution_rrf", "Ratios", "Évolution des recettes de fonctionnement",
                     "Variation des recettes de fonctionnement par rapport à l'année précédente, en %.",
                     nature = "ratio", unite = "%"),
  variable_catalogue("taux_autofinancement", "Ratios", "Part de l'investissement financée par l'épargne",
                     paste("Épargne nette en % des dépenses d'investissement (équipement et subventions versées).",
                           "Le reste est financé par les subventions reçues, le FCTVA, les cessions et l'emprunt."),
                     nature = "ratio", unite = "%"),
  variable_catalogue("part_interets", "Ratios", "Part des intérêts dans les dépenses de fonctionnement",
                     "Intérêts de la dette en % des dépenses réelles de fonctionnement.", nature = "ratio", unite = "%")
)
names(CATALOGUE_VARIABLES) <- vapply(CATALOGUE_VARIABLES, `[[`, "", "id")

FAMILLES_VARIABLES <- c("Fonctionnement", "Fiscalité et dotations", "Action sociale (départements)", "Investissement",
                        "Dette", "Équilibre et trésorerie", "Ratios", "Équipement par fonction")

#' Présentations d'une variable en montant
PRESENTATIONS <- c(montant = "Montant", habitant = "Par habitant", pct_rrf = "En % des recettes de fonct.",
                   pct_drf = "En % des dépenses de fonct.", base100 = "Évolution (base 100)")

# Libellés longs, pour la légende et les bulles
PRESENTATIONS_LONGUES <- c(montant = "en montant", habitant = "par habitant",
                           pct_rrf = "en % des recettes de fonctionnement",
                           pct_drf = "en % des dépenses de fonctionnement", base100 = "en base 100")

#' Ajoute aux indicateurs les ratios calculés à la volée (sur tout
#' l'historique, avant restriction à la période)
#' @param x indicateurs de la collectivité ou de la strate, triés par exercice
#' @keywords internal
completer_ratios <- function(x) {
  if (is.null(x) || nrow(x) == 0) return(x)
  x <- x[order(x$exercice), ]
  if (all(c("interets", "encours_dette") %in% names(x))) {
    x$taux_apparent <- taux_apparent(x$interets, x$encours_dette, x$exercice)
  }
  if (all(c("interets", "drf") %in% names(x))) x$part_interets <- part_interets(x$interets, x$drf)
  rapport <- function(numerateur, denominateur) {
    ifelse(!is.na(denominateur) & denominateur > 0, round(100 * numerateur / denominateur, 2), NA_real_)
  }
  x$epargne_nette <- colonne(x, "epargne_brute") - colonne(x, "capital_rembourse")
  x$taux_epargne_nette <- rapport(x$epargne_nette, colonne(x, "rrf"))
  x$marge_autofinancement <- rapport(colonne(x, "drf") + colonne(x, "capital_rembourse"), colonne(x, "rrf"))
  x$taux_endettement <- rapport(colonne(x, "encours_dette"), colonne(x, "rrf"))
  x$part_personnel <- rapport(colonne(x, "personnel"), colonne(x, "drf"))
  x$effort_equipement <- rapport(colonne(x, "depenses_equipement"), colonne(x, "rrf"))
  x$rigidite <- rapport(colonne(x, "personnel") + colonne(x, "interets"), colonne(x, "drf"))
  # Évolution sur un an (en %), seulement entre deux exercices consécutifs
  evolution <- function(v) {
    precedent <- v[match(x$exercice - 1, x$exercice)]
    ifelse(!is.na(precedent) & precedent > 0, round(100 * (v / precedent - 1), 2), NA_real_)
  }
  x$evolution_drf <- evolution(colonne(x, "drf"))
  x$evolution_rrf <- evolution(colonne(x, "rrf"))
  if (!"investissement" %in% names(x) && all(c("depenses_equipement", "subventions_equipement") %in% names(x))) {
    x$investissement <- x$depenses_equipement + x$subventions_equipement
  }
  if ("investissement" %in% names(x)) x$taux_autofinancement <- rapport(x$epargne_nette, x$investissement)
  x
}

#' Colonne d'un data.frame, ou NA si absente
#' @keywords internal
colonne <- function(x, nom) {
  if (is.null(x) || !nom %in% names(x)) rep(NA_real_, NROW(x)) else as.numeric(x[[nom]])
}

#' Disponibilité des variables pour une collectivité : une variable est
#' grisée si elle n'a aucune valeur (absente ou nulle sur tout l'historique)
#'
#' @param ind,strates indicateurs complétés par completer_ratios()
#' @param catalogue catalogue de la collectivité (catalogue_collectivite())
#' @return data.frame id, disponible, strate (moyenne disponible), raison
disponibilite_variables <- function(ind, strates, catalogue = CATALOGUE_VARIABLES) {
  ids <- names(catalogue)
  a_valeur <- function(x, id) {
    v <- colonne(x, id)
    any(!is.na(v) & v != 0)
  }
  dispo <- vapply(ids, function(id) a_valeur(ind, id), TRUE)
  strate <- vapply(ids, function(id) !is.null(strates) && nrow(strates) > 0 && a_valeur(strates, id), TRUE)
  data.frame(id = ids, disponible = dispo, strate = strate,
             raison = ifelse(dispo, "", "Non disponible pour cette collectivité"), row.names = NULL)
}

#' Valeurs d'une variable dans une présentation, pour la collectivité et la
#' moyenne de sa strate
#'
#' @param id identifiant du catalogue
#' @param presentation une des PRESENTATIONS (ignorée pour un ratio)
#' @param ind,strates indicateurs de la période (completer_ratios), strates
#'   par habitant ; les exercices de strates sont alignés sur ind
#' @param population population de chaque exercice (vecteur aligné sur ind),
#'   ou une seule valeur pour tous les exercices
#' @param catalogue catalogue de la collectivité (catalogue_collectivite())
#' @return list(valeurs, strate, unite = "€" | "€/hab" | "%" | "ans" |
#'   "indice", libelle_presentation)
serie_variable <- function(id, presentation, ind, strates, population = NA_real_,
                           catalogue = CATALOGUE_VARIABLES) {
  fiche <- catalogue[[id]]
  st <- if (!is.null(strates) && nrow(strates) > 0) strates[match(ind$exercice, strates$exercice), ] else NULL
  x <- colonne(ind, id)
  s <- if (is.null(st)) rep(NA_real_, nrow(ind)) else colonne(st, id)
  if (fiche$nature == "ratio") {
    return(list(valeurs = x, strate = s, unite = fiche$unite, libelle_presentation = NULL))
  }
  population <- rep_len(population, nrow(ind))
  pop_ok <- !is.na(population) & population > 0
  base <- function(v) {
    premiere <- v[!is.na(v) & v != 0][1]
    if (is.na(premiere)) rep(NA_real_, length(v)) else 100 * v / premiere
  }
  pct <- function(v, denominateur) ifelse(!is.na(denominateur) & denominateur > 0, 100 * v / denominateur, NA_real_)
  res <- switch(
    presentation,
    habitant = list(valeurs = ifelse(pop_ok, x / population, NA_real_), strate = s, unite = "€/hab"),
    pct_rrf = list(valeurs = pct(x, colonne(ind, "rrf")), strate = pct(s, colonne(st, "rrf")), unite = "%"),
    pct_drf = list(valeurs = pct(x, colonne(ind, "drf")), strate = pct(s, colonne(st, "drf")), unite = "%"),
    base100 = list(valeurs = base(x), strate = base(s), unite = "indice"),
    # Montant : la moyenne de strate (par habitant) est ramenée à la population
    # de l'année
    list(valeurs = x, strate = ifelse(pop_ok, s * population, NA_real_), unite = "€")
  )
  if (length(res$strate) == 0) res$strate <- rep(NA_real_, nrow(ind))
  res$libelle_presentation <- PRESENTATIONS_LONGUES[[presentation]] %||% PRESENTATIONS_LONGUES[["montant"]]
  res
}

#' Formatage d'une valeur selon son unité (unite_montant : €, k€, M€ ou Mds€)
#' @keywords internal
format_unite <- function(x, unite, unite_montant = "M€") {
  switch(unite,
         "€" = format_montant(x, unite_montant),
         "€/hab" = paste0(format_nombre(x, 0), " €/hab"),
         "%" = format_pct(x),
         "ans" = paste0(format_nombre(x, 1), " ans"),
         "jours" = paste0(format_nombre(x, 0), " jours"),
         format_nombre(x, 1))
}
