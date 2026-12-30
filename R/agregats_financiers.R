# Agrégats financiers calculés à partir de la table normalisée des balances
# DGFiP (voir R/balances_dgfip.R). Deux définitions du fonctionnement,
# reproduites au centime sur Marseille 2024 et 2025 :
#
# « compte_administratif » (chiffres du CA et du CFU) :
#   recettes réelles de fonctionnement (RRF) = crédits réels des classes 6 et 7
#   dépenses réelles de fonctionnement (DRF) = débits réels des classes 6 et 7
#
# « ofgl » (agrégats OFGL ; comparables d'une collectivité à l'autre) :
#   RRF = crédits réels de la classe 7, hors cessions (775), moins les
#         atténuations de produits (débits réels de la classe 7)
#   DRF = débits réels de la classe 6, moins les atténuations de charges
#         (crédits réels de la classe 6)
#   Écart d'épargne brute avec le CA : le seul produit des cessions
#   (Marseille 2024 : 159 565 149,74 € contre 164 750 299,74 €).
#
# Dans les deux cas, épargne brute = RRF − DRF.
DEFINITIONS_FONCTIONNEMENT <- c("compte_administratif", "ofgl")
COMPTES_CESSIONS <- "775"

#' Agrégats de fonctionnement par exercice
#'
#' @param balance table normalisée (une ou plusieurs années)
#' @param types_budget budgets retenus : "principal", "annexe" ou les deux
#' @param definition "compte_administratif" ou "ofgl" (voir ci-dessus)
#' @return data.frame : exercice, rrf, drf, epargne_brute,
#'   charges_financieres (débits réels des comptes 66)
agregats_fonctionnement <- function(balance, types_budget = "principal",
                                    definition = "compte_administratif") {
  definition <- match.arg(definition, DEFINITIONS_FONCTIONNEMENT)
  reel <- balance[balance$operation == "reel" & balance$type_budget %in% types_budget, ]
  classe <- substr(reel$compte, 1, 1)
  debit <- reel$sens == "debit"
  credit <- reel$sens == "credit"

  exercices <- sort(unique(balance$exercice))
  somme <- function(garde) {
    s <- as.numeric(tapply(reel$montant[garde], factor(reel$exercice[garde], levels = exercices), sum))
    s[is.na(s)] <- 0
    s
  }
  if (definition == "compte_administratif") {
    rrf <- somme(classe %in% c("6", "7") & credit)
    drf <- somme(classe %in% c("6", "7") & debit)
  } else {
    cessions <- startsWith(reel$compte, COMPTES_CESSIONS)
    rrf <- somme(classe == "7" & credit & !cessions) - somme(classe == "7" & debit)
    drf <- somme(classe == "6" & debit) - somme(classe == "6" & credit)
  }
  res <- data.frame(
    exercice = exercices,
    rrf = rrf,
    drf = drf,
    charges_financieres = somme(startsWith(reel$compte, "66") & debit)
  )
  res$epargne_brute <- res$rrf - res$drf
  montants <- c("rrf", "drf", "epargne_brute", "charges_financieres")
  res[montants] <- lapply(res[montants], round, 2)  # au centime, sans résidu flottant
  res[, c("exercice", montants)]
}

# Investissement et dette : définitions des agrégats OFGL, reproduites au
# centime sur Marseille 2024 et 2025 (comparables d'une collectivité à l'autre).
#   dépenses d'équipement = débits réels des comptes 20 (hors 204), 21 et 23,
#     moins les avances remboursées (crédits réels du compte 238)
#   subventions d'équipement versées = débits réels des comptes 204
#   encours de dette au 31/12 = soldes créditeurs nets des comptes 16, hors
#     intérêts courus non échus (1688)
#   capital remboursé = débits réels des comptes 16, hors 1688 et hors
#     opérations de gestion active de dette (GAD) : refinancements (166),
#     tirages sur lignes de trésorerie (16449) et crédits revolving (1645)
#   capacité de désendettement (années) = encours / épargne brute (selon la
#     définition du fonctionnement demandée ; « ofgl » pour l'OFGL)
#
# Écarts connus avec l'annexe B1.2 du compte administratif (état de la dette) :
#   - encours : la B1.2 ne reprend que partiellement les dépôts et
#     cautionnements (165) et les autres dettes (16818) ; Marseille 2024 :
#     1 307 106 428,64 € ici contre 1 306 838 509,43 € dans la B1.2 ;
#   - capital : la B1.2 retient les remboursements sur revolving nets des
#     tirages (débits 16451 − crédits 16451) ; Marseille 2024 :
#     149 698 608,19 € ici contre 150 870 608,19 € dans la B1.2
#     (5 058 000 € remboursés − 3 886 000 € tirés sur 16451).
COMPTES_HORS_ENCOURS <- "1688"
COMPTES_HORS_CAPITAL <- c("1688", "166", "16449", "1645")

#' Agrégats d'investissement et de dette par exercice
#'
#' @inheritParams agregats_fonctionnement
#' @param definition définition de l'épargne brute (voir agregats_fonctionnement)
#' @return data.frame : exercice, depenses_equipement, subventions_equipement,
#'   encours_dette, capital_rembourse, epargne_brute,
#'   capacite_desendettement (années ; NA si l'épargne brute est nulle ou
#'   négative)
agregats_investissement_dette <- function(balance, types_budget = "principal",
                                          definition = "compte_administratif") {
  b <- balance[balance$type_budget %in% types_budget, ]
  exercices <- sort(unique(balance$exercice))
  commence_par <- function(prefixes) {
    Reduce(`|`, lapply(prefixes, function(p) startsWith(b$compte, p)), FALSE)
  }
  somme <- function(garde, signe = rep(1, nrow(b))) {
    s <- tapply(signe[garde] * b$montant[garde], factor(b$exercice[garde], levels = exercices), sum)
    s <- as.numeric(s)
    s[is.na(s)] <- 0
    s
  }
  reel_debit <- b$operation == "reel" & b$sens == "debit"
  reel_credit <- b$operation == "reel" & b$sens == "credit"
  dette <- startsWith(b$compte, "16")
  signe_sortie <- ifelse(b$sens == "credit", 1, -1)

  res <- data.frame(
    exercice = exercices,
    depenses_equipement = somme(reel_debit & commence_par(c("20", "21", "23")) & !commence_par("204")) -
      somme(reel_credit & commence_par("238")),
    subventions_equipement = somme(reel_debit & commence_par("204")),
    encours_dette = somme(b$operation == "sortie" & dette & !commence_par(COMPTES_HORS_ENCOURS),
                          signe_sortie),
    capital_rembourse = somme(reel_debit & dette & !commence_par(COMPTES_HORS_CAPITAL)),
    epargne_brute = agregats_fonctionnement(balance, types_budget, definition)$epargne_brute
  )
  montants <- setdiff(names(res), "exercice")
  res[montants] <- lapply(res[montants], round, 2)
  res$capacite_desendettement <- ifelse(res$epargne_brute > 0,
                                        round(res$encours_dette / res$epargne_brute, 2), NA_real_)
  res
}

# Fonctions de premier niveau (le premier chiffre du code fonction). Le
# code « 01 » (opérations non ventilables) est commun aux nomenclatures
# (M57 ; avant elle M14 pour les communes, M52 pour les départements, M71
# pour les régions). Elles n'ont pas les mêmes fonctions : sans table de
# correspondance, les exercices M14 ne se comparent pas fonction par
# fonction aux exercices M57.
FONCTIONS <- list(
  M57 = c(`0` = "Services généraux", `1` = "Sécurité",
          `2` = "Enseignement et formation",
          `3` = "Culture, vie sociale, jeunesse, sports et loisirs",
          `4` = "Santé et action sociale", `5` = "Aménagement du territoire et habitat",
          `6` = "Action économique", `7` = "Environnement", `8` = "Transports"),
  M14 = c(`0` = "Services généraux", `1` = "Sécurité et salubrité publiques",
          `2` = "Enseignement et formation", `3` = "Culture", `4` = "Sport et jeunesse",
          `5` = "Interventions sociales et santé", `6` = "Famille", `7` = "Logement",
          `8` = "Aménagement et services urbains, environnement", `9` = "Action économique"),
  M52 = c(`0` = "Services généraux", `1` = "Sécurité", `2` = "Enseignement",
          `3` = "Culture, vie sociale, jeunesse, sports et loisirs",
          `4` = "Prévention médico-sociale", `5` = "Action sociale",
          `6` = "Réseaux et infrastructures", `7` = "Aménagement et environnement",
          `8` = "Transports", `9` = "Développement économique"),
  M71 = c(`0` = "Services généraux", `1` = "Formation professionnelle et apprentissage",
          `2` = "Enseignement", `3` = "Culture, sports et loisirs",
          `4` = "Santé et action sociale", `5` = "Aménagement des territoires",
          `6` = "Gestion des fonds européens", `7` = "Environnement",
          `8` = "Transports", `9` = "Action économique")
)
FONCTION_NON_VENTILABLE <- "01"

#' Libellé d'une fonction de premier niveau
#'
#' @param code "01" ou un chiffre de 0 à 9
#' @param nomenclature "M57", "M14"… (préfixe : M57 abrégée compte aussi)
libelle_fonction <- function(code, nomenclature) {
  famille <- substr(nomenclature, 1, 3)
  famille[!famille %in% names(FONCTIONS)] <- NA
  libelle <- mapply(function(c, f) {
    if (identical(c, FONCTION_NON_VENTILABLE)) return("Opérations non ventilables")
    if (is.na(f) || is.na(FONCTIONS[[f]][c])) return(paste("Fonction", c))
    unname(FONCTIONS[[f]][c])
  }, code, famille, USE.NAMES = FALSE)
  as.character(libelle)
}

#' Dépenses d'équipement par fonction (subventions d'équipement comprises)
#'
#' Montant = débits réels des comptes 20, 21 et 23 (y compris 204) moins
#' les avances remboursées (crédits réels du 238) : la somme sur toutes les
#' fonctions égale depenses_equipement + subventions_equipement de
#' agregats_investissement_dette(). Les lignes sans fonction sont comptées
#' avec les opérations non ventilables.
#'
#' @param balance_fonction table normalisée avec colonne fonction
#'   (balance_fonction_dgfip)
#' @inheritParams agregats_fonctionnement
#' @return data.frame trié par exercice puis montant décroissant, les
#'   opérations non ventilables en dernier : exercice, nomenclature,
#'   fonction, libelle, montant, part (en % du total de l'exercice),
#'   ventilable
equipement_par_fonction <- function(balance_fonction, types_budget = "principal") {
  b <- lignes_equipement_fonction(balance_fonction, types_budget)
  b$fonction <- ifelse(is.na(b$fonction) | startsWith(b$fonction, FONCTION_NON_VENTILABLE), FONCTION_NON_VENTILABLE,
                       ifelse(b$fonction == FONCTION_NON_REPARTIE, FONCTION_NON_REPARTIE, substr(b$fonction, 1, 1)))
  if (nrow(b) == 0) {
    return(data.frame(exercice = integer(), nomenclature = character(), fonction = character(),
                      libelle = character(), montant = numeric(), part = numeric(),
                      ventilable = logical()))
  }

  res <- aggregate(montant ~ exercice + nomenclature + fonction, data = b, FUN = sum)
  res$montant <- round(res$montant, 2)
  res$libelle <- libelle_fonction(res$fonction, res$nomenclature)
  res$libelle[res$fonction == FONCTION_NON_REPARTIE] <- "Non réparti (conversion en M57)"
  total <- ave(res$montant, res$exercice, FUN = sum)
  res$part <- round(100 * res$montant / total, 1)
  res$ventilable <- !res$fonction %in% c(FONCTION_NON_VENTILABLE, FONCTION_NON_REPARTIE)
  res <- res[order(res$exercice, !res$ventilable, -res$montant), ]
  row.names(res) <- NULL
  res[, c("exercice", "nomenclature", "fonction", "libelle", "montant", "part", "ventilable")]
}

#' Lignes de dépenses d'équipement d'une balance par fonction : débits
#' réels des comptes 20, 21 et 23, moins les avances remboursées (crédits
#' du 238, en négatif) ; code fonction tel que publié
#' @keywords internal
lignes_equipement_fonction <- function(balance_fonction, types_budget = "principal") {
  b <- balance_fonction[balance_fonction$type_budget %in% types_budget &
                          balance_fonction$operation == "reel", ]
  equipement <- substr(b$compte, 1, 2) %in% c("20", "21", "23") & b$sens == "debit"
  avances <- startsWith(b$compte, "238") & b$sens == "credit"
  b <- b[equipement | avances, ]
  b$montant[startsWith(b$compte, "238") & b$sens == "credit"] <-
    -b$montant[startsWith(b$compte, "238") & b$sens == "credit"]
  b
}

#' Les n premières fonctions d'équipement d'un exercice (hors non ventilable)
top_fonctions_equipement <- function(par_fonction, exercice, n = 5) {
  x <- par_fonction[par_fonction$exercice == exercice & par_fonction$ventilable, ]
  utils::head(x, n)
}
