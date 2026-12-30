# Cadrans des dépenses d'investissement (par nature et par fonction) : mêmes
# calculs que les cadrans de fonctionnement (R/cadran.R, R/cadran_fonction.R),
# sur les dépenses réelles d'investissement du budget principal, en M57.
#
# Périmètres emboîtés (à la place des retraitements Klopfer), définitions
# OFGL 2025 en M57 (data-raw/formules_ofgl.rds) :
#   - equipement : dépenses d'équipement et subventions d'équipement versées
#       D20 + D21 + D23 − C236 − C237 − C238
#   - hors_dette (défaut) : dépenses d'investissement hors remboursements
#       + D102 − D1027 − D10229 + D13 − D139 + D26 − D269 + D27 − D279 − D2768
#       + D454 + D455 + D458 + D481
#   - avec_dette : + capital remboursé hors gestion active de la dette
#       (débits 16 hors 1688, 166, 16449, 1645 : R/agregats_financiers.R)
# D = débits réels, C = crédits réels (OBNET − OOB). Les avances remboursées
# (crédits 236 à 238) sont comptées en négatif sur leur compte.
#
# Chapitres : préfixes du plan (20 hors 204, 204, 21, 23…) ; 2324
# (subventions d'équipement en cours) est rangé avec le 204, comme le fait
# l'OFGL pour les subventions d'équipement versées.
#
# Libellés des comptes : plan de comptes M57 des classes 1, 2 et 4
# (data-raw/05_plan_comptes_m57.R, élément `investissement`) ; chapitres
# identiques aux attributs DR du plan (vérifié le 6 décembre 2026).

PERIMETRES_INVESTISSEMENT <- c(equipement = "Équipement", hors_dette = "Hors dette", avec_dette = "Avec la dette")
PERIMETRE_INVESTISSEMENT_DEFAUT <- "hors_dette"

# Règles par périmètre (cumulatives) : préfixes retenus, sens de l'écriture,
# signe, et sous-comptes exclus
REGLES_INVESTISSEMENT <- list(
  equipement = list(
    list(prefixes = c("20", "21", "23"), sens = "debit", signe = 1, hors = character()),
    list(prefixes = c("236", "237", "238"), sens = "credit", signe = -1, hors = character())
  ),
  hors_dette = list(
    list(prefixes = "102", sens = "debit", signe = 1, hors = c("1027", "10229")),
    list(prefixes = "13", sens = "debit", signe = 1, hors = "139"),
    list(prefixes = "26", sens = "debit", signe = 1, hors = "269"),
    list(prefixes = "27", sens = "debit", signe = 1, hors = c("279", "2768")),
    list(prefixes = c("454", "455", "458", "481"), sens = "debit", signe = 1, hors = character())
  ),
  avec_dette = list(
    list(prefixes = "16", sens = "debit", signe = 1, hors = COMPTES_HORS_CAPITAL)
  )
)

CHAPITRES_INVESTISSEMENT <- c(
  `10` = "Dotations, fonds divers et réserves (reversements)",
  `13` = "Subventions d'investissement (remboursements)",
  `16` = "Emprunts et dettes assimilées (capital remboursé)",
  `20` = "Immobilisations incorporelles (hors 204)",
  `204` = "Subventions d'équipement versées",
  `21` = "Immobilisations corporelles",
  `22` = "Immobilisations reçues en affectation",
  `23` = "Immobilisations en cours",
  `26` = "Participations et créances rattachées",
  `27` = "Autres immobilisations financières",
  `45` = "Opérations pour compte de tiers",
  `481` = "Charges à répartir sur plusieurs exercices"
)

#' Comptes et règles retenus par un périmètre (cumul des périmètres inférieurs)
#' @param perimetre une des clés de PERIMETRES_INVESTISSEMENT
regles_investissement <- function(perimetre = PERIMETRE_INVESTISSEMENT_DEFAUT) {
  rang <- match(perimetre, names(REGLES_INVESTISSEMENT))
  if (is.na(rang)) stop("Périmètre d'investissement inconnu : ", perimetre)
  unlist(REGLES_INVESTISSEMENT[seq_len(rang)], recursive = FALSE)
}

#' Signe de chaque écriture dans les dépenses d'investissement d'un périmètre
#'
#' @param comptes codes de compte
#' @param sens "debit" ou "credit" (un par compte, ou un seul pour tous)
#' @return 1 (dépense), −1 (avance remboursée, en déduction) ou 0 (hors
#'   périmètre)
signe_investissement <- function(comptes, sens, perimetre = PERIMETRE_INVESTISSEMENT_DEFAUT) {
  comptes <- as.character(comptes)
  sens <- rep_len(sens, length(comptes))
  debute <- function(prefixes) Reduce(`|`, lapply(prefixes, function(p) startsWith(comptes, p)), rep(FALSE, length(comptes)))
  signe <- rep(0, length(comptes))
  for (r in regles_investissement(perimetre)) {
    signe[debute(r$prefixes) & sens == r$sens & !debute(r$hors)] <- r$signe
  }
  signe
}

#' Lignes réelles d'investissement d'une balance, montant signé
#'
#' @param balance table normalisée (avec ou sans colonne fonction)
#' @return les lignes retenues (budget principal, M57), montant signé
#'   (dépense positive, avance remboursée négative)
#' @keywords internal
lignes_investissement <- function(balance, perimetre = PERIMETRE_INVESTISSEMENT_DEFAUT) {
  b <- balance[balance$operation == "reel" & balance$type_budget == "principal" &
                 substr(balance$nomenclature, 1, 3) == "M57", ]
  signe <- signe_investissement(b$compte, b$sens, perimetre)
  b <- b[signe != 0, ]
  b$montant <- b$montant * signe[signe != 0]
  b
}

#' Chapitre d'investissement d'un compte (préfixe du plan)
#' @param comptes codes de compte
chapitre_investissement <- function(comptes) {
  comptes <- as.character(comptes)
  ifelse(startsWith(comptes, "204") | startsWith(comptes, "2324"), "204",
         ifelse(startsWith(comptes, "481"), "481", substr(comptes, 1, 2)))
}

#' Libellé officiel d'un compte des classes 1, 2 et 4 (M57)
#'
#' Codes à 2 chiffres et chapitre 204 : libellé du chapitre. Sinon libellé
#' du plan de comptes M57 (data-raw/05_plan_comptes_m57.R), précédé de
#' celui du compte parent à partir de 4 chiffres, car les libellés fins
#' sont souvent elliptiques (« 2188 Autres », « 20412 Régions ») :
#' « Autres immobilisations corporelles · Autres ». Compte absent du plan
#' (subdivision locale) : libellé de l'ancêtre le plus proche, suivi de
#' « (subdivision) ».
#' @param codes codes de compte
libelle_compte_investissement <- function(codes, plan = plan_comptes_m57()) {
  codes <- as.character(codes)
  table <- plan$investissement
  officiels <- if (is.null(table)) COMPTES_OFFICIELS$M57 else stats::setNames(table$libelle, table$compte)
  # Libellé d'un code présent dans le plan, précédé de celui de son parent
  compose <- function(code) {
    lib <- officiels[[code]]
    if (nchar(code) >= 4) {
      parent <- officiels[substr(code, 1, nchar(code) - 1)]
      if (!is.na(parent)) lib <- paste(parent, lib, sep = " · ")
    }
    lib
  }
  vapply(codes, function(code) {
    if (nchar(code) <= 2 || identical(code, "204")) {
      if (!is.na(CHAPITRES_INVESTISSEMENT[code])) return(unname(CHAPITRES_INVESTISSEMENT[code]))
    }
    if (!is.na(officiels[code])) return(compose(code))
    for (k in (nchar(code) - 1):3) {
      if (k >= 3 && !is.na(officiels[substr(code, 1, k)])) return(paste0(compose(substr(code, 1, k)), " (subdivision)"))
    }
    NA_character_
  }, "", USE.NAMES = FALSE)
}

#' Montants des dépenses d'investissement par compte et par exercice
#'
#' @param balance table normalisée (R/balances_dgfip.R), plusieurs exercices
#' @param perimetre clé de PERIMETRES_INVESTISSEMENT
#' @return data.frame(compte, chapitre, exercice, montant), comme
#'   montants_cadran()
montants_investissement <- function(balance, perimetre = PERIMETRE_INVESTISSEMENT_DEFAUT) {
  b <- lignes_investissement(balance, perimetre)
  if (nrow(b) == 0) return(data.frame(compte = character(), chapitre = character(), exercice = integer(), montant = numeric()))
  m <- stats::aggregate(montant ~ compte + exercice, b, sum)
  m <- m[abs(m$montant) > 0.005, ]
  m$chapitre <- chapitre_investissement(m$compte)
  m <- m[order(m$exercice, m$compte), c("compte", "chapitre", "exercice", "montant")]
  row.names(m) <- NULL
  m
}

#' Montants des dépenses d'investissement par fonction, chapitre de nature
#' et exercice
#'
#' @param balance table normalisée avec colonne fonction
#'   (balances_fonction_dgfip)
#' @inheritParams montants_investissement
#' @return data.frame(compte = code fonction, chapitre = fonction de premier
#'   niveau, nature = chapitre d'investissement, exercice, montant), comme
#'   montants_fonction()
montants_investissement_fonction <- function(balance, perimetre = PERIMETRE_INVESTISSEMENT_DEFAUT) {
  b <- lignes_investissement(balance, perimetre)
  if (nrow(b) == 0) {
    return(data.frame(compte = character(), chapitre = character(), nature = character(),
                      exercice = integer(), montant = numeric()))
  }
  agreger_fonction_nature(data.frame(compte = b$compte, fonction = b$fonction, exercice = as.integer(b$exercice),
                                     montant = b$montant, stringsAsFactors = FALSE), "investissement")
}
