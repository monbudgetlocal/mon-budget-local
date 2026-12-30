# Cadran par fonction (mode pro et mode Explorateur·ice) : mêmes calculs que
# le cadran par nature (R/cadran.R), les postes étant les codes fonction de
# la présentation croisée nature × fonction des balances DGFiP.
#
# Choix arrêtés :
#   - M57 seulement : pas de conversion des fonctions M14, M52 ou M71 ;
#   - mailles : fonction (1 chiffre, « 01 Opérations non ventilables » à
#     part), sous-fonction (2 chiffres), rubrique (3 chiffres), code complet
#     (4 chiffres) ; une collectivité qui ventile moins finement garde son
#     code à la maille fine (« 42 » reste « 42 » à 3 chiffres) ;
#   - retraitements Klopfer appliqués sur les comptes de nature, comme dans
#     le cadran par nature ; totaux identiques à l'euro ;
#   - croisement : on peut restreindre les montants à un chapitre de nature
#     (« fonction 42 × chapitre 65 ») ; le total affiché est alors celui du
#     chapitre ;
#   - balances par fonction absentes pour les communes de moins de 3 500
#     habitants.
#
# Dans les montants, la colonne `compte` porte le code fonction et
# `chapitre` la fonction de premier niveau, pour réutiliser code_maille()
# et donnees_cadran() ; `nature` porte le chapitre de nature.

# Mailles d'agrégation par fonction, de la plus large à la plus fine
MAILLES_FONCTION <- c(chapitre = "Fonction", `2` = "Sous-fonction", `3` = "3 chiffres", compte = "4 chiffres")

.fonctions_m57_cache <- new.env(parent = emptyenv())

#' Nomenclature fonctionnelle M57 (data-raw/fonctions_m57.rds)
fonctions_m57 <- function() {
  if (is.null(.fonctions_m57_cache$table)) {
    chemins <- file.path(c(".", file.path("..", "..")), "data-raw", "fonctions_m57.rds")
    chemin <- chemins[file.exists(chemins)][1]
    if (is.na(chemin)) stop("Nomenclature fonctionnelle M57 introuvable. Exécutez : Rscript data-raw/07_fonctions_m57.R")
    .fonctions_m57_cache$table <- readRDS(chemin)
  }
  .fonctions_m57_cache$table
}

#' Mailles d'agrégation d'un axe de lecture
#' @param axe "nature" ou "fonction"
mailles_axe <- function(axe = "nature") {
  if (identical(axe, "fonction")) MAILLES_FONCTION else MAILLES_CADRAN
}

#' Fonction de premier niveau d'un code fonction (« 01 » à part)
#' @param codes codes fonction M57
fonction_niveau1 <- function(codes) {
  codes <- as.character(codes)
  ifelse(startsWith(codes, FONCTION_NON_VENTILABLE), FONCTION_NON_VENTILABLE, substr(codes, 1, 1))
}

#' Libellé d'un code fonction M57 à une maille
#'
#' Code absent de la nomenclature (subdivision locale) : libellé du parent
#' le plus proche, suivi de « (subdivision) ».
#' @param codes codes fonction (à la maille affichée)
libelle_fonction_m57 <- function(codes, table = fonctions_m57()) {
  codes <- as.character(codes)
  lib <- table$libelle[match(codes, table$code)]
  for (i in which(is.na(lib) & nchar(codes) > 1)) {
    for (k in (nchar(codes[i]) - 1):1) {
      l <- table$libelle[match(substr(codes[i], 1, k), table$code)]
      if (!is.na(l)) { lib[i] <- paste0(l, " (subdivision)"); break }
    }
  }
  ifelse(is.na(lib), paste("Fonction", codes), lib)
}

#' Montants nets par fonction, chapitre de nature et exercice (opérations
#' réelles, budget principal, M57), hors comptes retirés par l'hypothèse
#' Klopfer
#'
#' @param balance table normalisée avec colonne fonction
#'   (balances_fonction_dgfip, chapitres fonctionnels des régions décodés)
#' @param sens "depenses" ou "recettes"
#' @return data.frame(compte = code fonction, chapitre = fonction de premier
#'   niveau, nature = chapitre de nature, exercice, montant)
montants_fonction <- function(balance, sens = c("depenses", "recettes"), hypothese = "H2",
                              plan = plan_comptes_m57()) {
  sens <- match.arg(sens)
  classe <- if (sens == "depenses") "6" else "7"
  b <- balance[balance$operation == "reel" & balance$type_budget == "principal" &
                 substr(balance$nomenclature, 1, 3) == "M57" & substr(balance$compte, 1, 1) == classe, ]
  vide <- data.frame(compte = character(), chapitre = character(), nature = character(),
                     exercice = integer(), montant = numeric())
  retires <- comptes_klopfer(hypothese, sens)
  if (length(retires) > 0 && nrow(b) > 0) b <- b[!Reduce(`|`, lapply(retires, function(r) startsWith(b$compte, r))), ]
  if (nrow(b) == 0) return(vide)
  signe <- if (sens == "depenses") ifelse(b$sens == "debit", 1, -1) else ifelse(b$sens == "credit", 1, -1)
  agreger_fonction_nature(data.frame(compte = b$compte, fonction = b$fonction, exercice = as.integer(b$exercice),
                                     montant = b$montant * signe, stringsAsFactors = FALSE), sens, plan)
}

#' Regroupe des montants signés par compte de nature et fonction en montants
#' par fonction et chapitre de nature (colonnes en plus de compte, fonction,
#' exercice, montant gardées comme clés : siren pour l'échantillon)
#' @keywords internal
agreger_fonction_nature <- function(x, sens, plan = plan_comptes_m57()) {
  x$fonction[is.na(x$fonction) | x$fonction == ""] <- FONCTION_NON_VENTILABLE
  comptes <- unique(x$compte)
  chap <- chapitre_compte(comptes, sens, plan)
  chap[is.na(chap)] <- "?"
  x$nature <- chap[match(x$compte, comptes)]
  cles <- setdiff(names(x), c("compte", "montant"))
  a <- stats::aggregate(x["montant"], x[cles], sum)
  names(a)[names(a) == "fonction"] <- "compte"
  a$chapitre <- fonction_niveau1(a$compte)
  a <- a[abs(a$montant) > 0.005, ]
  premieres <- intersect(c("siren", "compte", "chapitre", "nature", "exercice", "montant"), names(a))
  a <- a[, premieres]
  row.names(a) <- NULL
  a
}

#' Restreint des montants par fonction à un chapitre de nature
#' @param nature chapitre de nature ("012"…), "" ou NULL : tous
filtrer_nature <- function(montants, nature = NULL) {
  if (is.null(nature) || !nzchar(nature) || !"nature" %in% names(montants)) return(montants)
  montants[montants$nature == nature, ]
}

#' Chapitres de nature présents dans des montants par fonction, du plus
#' lourd au plus léger (vecteur nommé code → « code libellé »)
#' @param montants résultat de montants_fonction()
natures_presentes <- function(montants, plan = plan_comptes_m57()) {
  if (nrow(montants) == 0 || !"nature" %in% names(montants)) return(character())
  poids <- sort(tapply(abs(montants$montant), montants$nature, sum), decreasing = TRUE)
  codes <- names(poids)
  lib <- plan$chapitres$libelle[match(codes, plan$chapitres$chapitre)]
  lib[is.na(lib)] <- CHAPITRES_INVESTISSEMENT[codes[is.na(lib)]]
  stats::setNames(paste(codes, ifelse(is.na(lib), "", lib)), codes)
}
