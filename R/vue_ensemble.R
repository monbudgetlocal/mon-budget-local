# Données de la rubrique « Vue d'ensemble » (mode citoyen) : indicateurs
# par exercice et ratios, calculés depuis la balance DGFiP avec les
# définitions OFGL (comparables d'une collectivité à l'autre, voir
# R/agregats_financiers.R).

# Seuils de capacité de désendettement (années : vigilance, alerte), repères
# ANAFI par strate ; taux d'épargne brute : 15 % et 10 %.
SEUILS_DESENDETTEMENT <- list(
  Commune = c(9, 12), Intercommunalité = c(9, 12),
  Département = c(8, 10), Région = c(9, 12)
)
SEUILS_TAUX_EPARGNE <- c(vigilance = 15, alerte = 10)

#' Comptes commençant par l'un des préfixes
commence_par_un <- function(comptes, prefixes) {
  Reduce(`|`, lapply(prefixes, function(p) startsWith(comptes, p)), FALSE)
}

#' Somme, par exercice, des opérations réelles de comptes donnés
#'
#' @param prefixes préfixes de comptes retenus
#' @param sens "debit" ou "credit"
#' @keywords internal
somme_reelle <- function(balance, prefixes, sens, exercices) {
  b <- balance[balance$operation == "reel" & balance$sens == sens, ]
  garde <- Reduce(`|`, lapply(prefixes, function(p) startsWith(b$compte, p)), FALSE)
  s <- as.numeric(tapply(b$montant[garde], factor(b$exercice[garde], levels = exercices), sum))
  s[is.na(s)] <- 0
  s
}

#' Indicateurs de la vue d'ensemble, par exercice
#'
#' Définitions OFGL ; en plus des agrégats de R/agregats_financiers.R :
#'   frais de personnel = débits réels 621, 631, 633 et 64, moins les
#'     atténuations (crédits réels 6419, 6459, 6479) — OFGL au centime
#'   DGF = crédits réels 741 — OFGL au centime
#'   impôts et taxes = crédits réels 73 moins les atténuations de produits
#'     (débits réels 739) — OFGL au centime ; comprend les impôts locaux,
#'     la fiscalité reversée par l'intercommunalité et les autres taxes
#'
#' @param balance table normalisée (balances_dgfip), budget principal retenu
#' @return data.frame par exercice : rrf, drf, epargne_brute, taux_epargne
#'   (%), epargne_gestion, resultat_financier, resultat_exceptionnel,
#'   taux_epargne_gestion (%), personnel, dgf,
#'   impots_taxes, depenses_equipement,
#'   subventions_equipement, investissement (équipement + subventions),
#'   encours_dette, capital_rembourse, capacite_desendettement, interets,
#'   emprunts, flux_net_dette, annuite, source
indicateurs_vue_ensemble <- function(balance) {
  principal <- balance[balance$type_budget == "principal", ]
  f <- agregats_fonctionnement(principal, definition = "ofgl")
  d <- agregats_investissement_dette(principal, definition = "ofgl")
  ex <- f$exercice
  # Épargne de gestion : épargne brute hors résultat financier (66 − 76) et
  # exceptionnel (67 − 77, cessions 775 déjà exclues) — OFGL au centime
  net <- function(prefixes, sens_plus, sens_moins, exclus = character()) {
    garde <- principal[!commence_par_un(principal$compte, exclus), ]
    somme_reelle(garde, prefixes, sens_plus, ex) - somme_reelle(garde, prefixes, sens_moins, ex)
  }
  hors_dette <- c(COMPTES_HORS_CAPITAL)
  emprunts <- round(somme_reelle(principal[!commence_par_un(principal$compte, hors_dette), ], "16", "credit", ex), 2)
  # Résultats financier (76 − 66) et exceptionnel (77 hors cessions − 67) :
  # positifs, ils font passer l'épargne brute au-dessus de l'épargne de gestion
  resultat_financier <- round(net("76", "credit", "debit") - net("66", "debit", "credit"), 2)
  resultat_exceptionnel <- round(net("77", "credit", "debit", exclus = "775") - net("67", "debit", "credit"), 2)
  epargne_gestion <- round(f$epargne_brute - resultat_financier - resultat_exceptionnel, 2)
  # Recettes d'investissement hors emprunts, FCTVA et autres dotations et
  # subventions : formules OFGL (M14, M57), appliquées aux opérations réelles
  credit <- function(p) somme_reelle(principal, p, "credit", ex)
  debit <- function(p) somme_reelle(principal, p, "debit", ex)
  recettes_inv <- round(credit("775") - debit("775") +
                          credit(c("102", "13", "20", "21", "231", "232", "26", "27", "454", "455", "456", "458")) -
                          credit(c("1027", "10229", "139", "269", "279", "2768")), 2)
  fctva <- round(credit("10222"), 2)
  dotations_inv <- round(credit(c("102", "13")) - credit(c("1027", "10222", "10229", "139")), 2)

  res <- data.frame(
    exercice = ex,
    rrf = f$rrf,
    drf = f$drf,
    epargne_brute = f$epargne_brute,
    taux_epargne = ifelse(f$rrf > 0, round(100 * f$epargne_brute / f$rrf, 1), NA_real_),
    epargne_gestion = epargne_gestion,
    resultat_financier = resultat_financier,
    resultat_exceptionnel = resultat_exceptionnel,
    taux_epargne_gestion = ifelse(f$rrf > 0, round(100 * epargne_gestion / f$rrf, 1), NA_real_),
    personnel = round(somme_reelle(principal, c("621", "631", "633", "64"), "debit", ex) -
                        somme_reelle(principal, c("6419", "6459", "6479"), "credit", ex), 2),
    dgf = round(somme_reelle(principal, "741", "credit", ex), 2),
    impots_taxes = round(somme_reelle(principal, "73", "credit", ex) -
                           somme_reelle(principal, "739", "debit", ex), 2),
    depenses_equipement = d$depenses_equipement,
    subventions_equipement = d$subventions_equipement,
    investissement = round(d$depenses_equipement + d$subventions_equipement, 2),
    encours_dette = d$encours_dette,
    capital_rembourse = d$capital_rembourse,
    capacite_desendettement = d$capacite_desendettement,
    # Dette : intérêts (débits 66), emprunts de l'année (crédits 16 hors gestion
    # active de dette et intérêts courus), endettement net et annuité
    interets = f$charges_financieres,
    emprunts = emprunts,
    flux_net_dette = round(emprunts - d$capital_rembourse, 2),
    annuite = round(d$capital_rembourse + f$charges_financieres, 2),
    recettes_investissement = recettes_inv,
    fctva = fctva,
    dotations_investissement = dotations_inv,
    source = "balance DGFiP"
  )
  res
}

#' Les dix ratios réglementaires (M57) d'un exercice
#'
#' Calculés avec les définitions OFGL ; la population est celle du
#' référentiel (millésime OFGL le plus récent), d'où de légers écarts avec
#' les ratios publiés dans les comptes, qui retiennent la population DGF de
#' l'exercice.
#'
#' @param ind une ligne de indicateurs_vue_ensemble()
#' @param population nombre d'habitants
#' @return data.frame : code, libelle, valeur, libelle_citoyen, unite ("€/hab" ou "%")
ratios_reglementaires <- function(ind, population) {
  par_hab <- function(x) if (is.na(population) || population <= 0) NA_real_ else x / population
  pct <- function(x, base) if (base > 0) 100 * x / base else NA_real_
  data.frame(
    code = paste0("R", 1:10),
    libelle = c(
      "Dépenses de fonctionnement par habitant",
      "Recettes de fonctionnement par habitant",
      "Équipement brut par habitant",
      "Dette par habitant",
      "Dotation globale de fonctionnement par habitant",
      "Personnel / dépenses de fonctionnement",
      "Fonctionnement et remboursement de la dette / recettes",
      "Équipement brut / recettes de fonctionnement",
      "Dette / recettes de fonctionnement",
      "Épargne brute / recettes de fonctionnement"
    ),
    valeur = c(
      par_hab(ind$drf), par_hab(ind$rrf), par_hab(ind$depenses_equipement),
      par_hab(ind$encours_dette), par_hab(ind$dgf),
      pct(ind$personnel, ind$drf), pct(ind$drf + ind$capital_rembourse, ind$rrf),
      pct(ind$depenses_equipement, ind$rrf), pct(ind$encours_dette, ind$rrf),
      pct(ind$epargne_brute, ind$rrf)
    ),
    # Intitulés sans abréviation, pour le mode citoyen
    libelle_citoyen = c(
      "Dépenses de fonctionnement par habitant",
      "Recettes de fonctionnement par habitant",
      "Dépenses d'équipement par habitant",
      "Dette par habitant",
      "Dotation globale de fonctionnement de l'État par habitant",
      "Part du personnel dans les dépenses de fonctionnement",
      "Fonctionnement et remboursement de la dette, rapportés aux recettes",
      "Dépenses d'équipement rapportées aux recettes de fonctionnement",
      "Dette rapportée aux recettes de fonctionnement",
      "Épargne brute rapportée aux recettes de fonctionnement"
    ),
    unite = rep(c("€/hab", "%"), each = 5),
    stringsAsFactors = FALSE
  )
}

#' Niveau d'alerte d'un indicateur au regard des seuils ANAFI
#'
#' @param valeur taux d'épargne brute (%) ou capacité de désendettement (ans)
#' @param type "taux_epargne" ou "desendettement"
#' @return "bon", "vigilance", "alerte" ou NA
niveau_alerte <- function(valeur, type, strate = "Commune") {
  if (is.null(valeur) || is.na(valeur)) return(NA_character_)
  if (type == "taux_epargne") {
    if (valeur < SEUILS_TAUX_EPARGNE[["alerte"]]) return("alerte")
    if (valeur < SEUILS_TAUX_EPARGNE[["vigilance"]]) return("vigilance")
    return("bon")
  }
  seuils <- SEUILS_DESENDETTEMENT[[strate]] %||% SEUILS_DESENDETTEMENT$Commune
  if (valeur > seuils[2]) return("alerte")
  if (valeur > seuils[1]) return("vigilance")
  "bon"
}

# Formats français (espace insécable comme séparateur de milliers)
format_nombre <- function(x, decimales = 0) {
  ifelse(is.na(x), "–",
         formatC(x, format = "f", digits = decimales, big.mark = " ", decimal.mark = ","))
}
format_meuros <- function(x) paste0(format_nombre(x / 1e6, 1), " M€")

# Unités d'affichage des montants : diviseur et nombre de décimales
UNITES_MONTANT <- list(`€` = c(1, 0), `k€` = c(1e3, 0), `M€` = c(1e6, 1), `Mds€` = c(1e9, 2))
format_montant <- function(x, unite = "M€") {
  u <- UNITES_MONTANT[[unite]] %||% UNITES_MONTANT[["M€"]]
  paste0(format_nombre(x / u[1], u[2]), "\u00a0", unite)
}
format_euros <- function(x) paste0(format_nombre(x, 0), " €")
format_pct <- function(x) paste0(format_nombre(x, 1), " %")

#' Pourcentage signé (« +4,1 % », « -0,2 % »)
#' @keywords internal
format_pct_signe <- function(x) paste0(ifelse(!is.na(x) & x > 0, "+", ""), format_pct(x))

#' Durée en années, « an » au singulier sous 2 (1,8 an ; 2,5 ans)
#' @keywords internal
format_annees <- function(x) paste(format_nombre(x, 1), ifelse(!is.na(x) & abs(x) < 2, "an", "ans"))

#' Pluriel d'une strate en minuscules (« Commune » → « communes »)
#' @keywords internal
strate_pluriel <- function(strate) paste0(tolower(strate), "s")

#' Historique complet de la vue d'ensemble : balance DGFiP aussi loin que
#' possible, agrégats OFGL pour les exercices antérieurs (ou manquants)
#'
#' @param charger_balances,charger_ofgl chargeurs (remplaçables en test)
#' @return data.frame de indicateurs_vue_ensemble(), trié par exercice, ou NULL
historique_vue_ensemble <- function(siren, famille,
                                    charger_balances = balances_dgfip,
                                    charger_ofgl = indicateurs_ofgl,
                                    charger_population = populations_annuelles) {
  balance <- tryCatch(charger_balances(siren, famille, annees_balances_dgfip(famille)),
                      error = function(e) NULL)
  dgfip <- if (!is.null(balance) && nrow(balance) > 0) indicateurs_vue_ensemble(balance)
  manquants <- setdiff(ANNEES_OFGL[[famille]], dgfip$exercice)
  ofgl <- if (length(manquants) > 0) {
    tryCatch(charger_ofgl(siren, famille, manquants), error = function(e) NULL)
  }
  if (is.null(dgfip) && is.null(ofgl)) return(NULL)
  colonnes <- names(dgfip %||% ofgl)
  res <- rbind(dgfip, if (!is.null(ofgl)) ofgl[, colonnes])
  res <- res[order(res$exercice), ]
  row.names(res) <- NULL
  # Population de chaque exercice (montants par habitant)
  ajouter_populations(res, tryCatch(charger_population(siren, famille), error = function(e) NULL))
}
