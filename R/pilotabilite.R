# Pilotabilité des comptes M57 (mode pro, analyse dynamique) : échelle
# ordinale à trois niveaux, sans score continu.
#   subi    : la collectivité ne décide ni du montant ni de son évolution ;
#   inertie : pilotable sur un mandat (contrats, effectifs, taux votés) ;
#   court   : pilotable au budget suivant (subventions, achats, tarifs).
#
# Table par défaut : data-raw/pilotabilite_m57.rds (règles par préfixe de
# data-raw/regles_pilotabilite.csv, appliquées par data-raw/06_pilotabilite_m57.R).
# L'utilisateur la modifie pour la collectivité étudiée (hypothèse) : ses
# choix (« surcharges ») portent sur un compte ou sur un chapitre et
# l'emportent sur la table par défaut ; un choix sur un compte s'applique à
# ses sous-comptes que l'utilisateur n'a pas réglés eux-mêmes.

NIVEAUX_PILOTABILITE <- c(subi = "Subi", inertie = "Pilotable avec inertie", court = "Pilotable à court terme")
NIVEAUX_COURTS <- c(subi = "subi", inertie = "inertie", court = "court terme")

.pilotabilite_cache <- new.env(parent = emptyenv())

#' Table de pilotabilité par défaut (compte, libelle, chapitre, niveau, regle, motif)
pilotabilite_m57 <- function() {
  if (is.null(.pilotabilite_cache$table)) {
    chemins <- file.path(c(".", file.path("..", "..")), "data-raw", "pilotabilite_m57.rds")
    chemin <- chemins[file.exists(chemins)][1]
    if (is.na(chemin)) stop("Table de pilotabilité introuvable. Exécutez : Rscript data-raw/06_pilotabilite_m57.R")
    t <- readRDS(chemin)
    t$niveau <- as.character(t$niveau)
    .pilotabilite_cache$table <- t
  }
  .pilotabilite_cache$table
}

#' Préfixe le plus long de `codes` pour chaque compte (NA si aucun)
#' @keywords internal
plus_long_prefixe <- function(comptes, codes) {
  if (length(codes) == 0) return(rep(NA_character_, length(comptes)))
  codes <- codes[order(-nchar(codes))]
  vapply(as.character(comptes), function(a) {
    k <- which(startsWith(a, codes))
    if (length(k) == 0) NA_character_ else codes[k[1]]
  }, "", USE.NAMES = FALSE)
}

#' Niveau de pilotabilité de chaque compte
#'
#' Ordre de priorité : choix de l'utilisateur sur le compte ou son plus
#' proche parent ; choix de l'utilisateur sur le chapitre ; table par défaut
#' (préfixe le plus long du plan, pour couvrir les subdivisions locales).
#' @param comptes codes de compte
#' @param chapitres chapitre de chaque compte (pour les choix par chapitre)
#' @param surcharges vecteur nommé code → niveau ; code « chap:011 » pour un chapitre
#' @return list(niveau, origine) ; origine : "compte", "chapitre" ou "defaut"
niveau_comptes <- function(comptes, chapitres = NULL, surcharges = character(), table = pilotabilite_m57()) {
  n <- length(comptes)
  niveau <- rep(NA_character_, n)
  origine <- rep("defaut", n)
  if (is.null(names(surcharges))) surcharges <- stats::setNames(as.character(surcharges), rep("", length(surcharges)))
  sur_chap <- surcharges[startsWith(names(surcharges), "chap:")]
  sur_cpt <- surcharges[!startsWith(names(surcharges), "chap:")]
  if (length(sur_cpt) > 0) {
    p <- plus_long_prefixe(comptes, names(sur_cpt))
    ok <- !is.na(p)
    niveau[ok] <- unname(sur_cpt[p[ok]]); origine[ok] <- "compte"
  }
  if (length(sur_chap) > 0 && !is.null(chapitres)) {
    v <- unname(sur_chap[paste0("chap:", chapitres)])
    ok <- is.na(niveau) & !is.na(v)
    niveau[ok] <- v[ok]; origine[ok] <- "chapitre"
  }
  reste <- is.na(niveau)
  if (any(reste)) {
    p <- plus_long_prefixe(comptes[reste], table$compte)
    niveau[reste] <- table$niveau[match(p, table$compte)]
  }
  # Compte hors plan et sans parent connu : subi par prudence
  niveau[is.na(niveau)] <- "subi"
  list(niveau = niveau, origine = origine)
}

#' Ajoute le niveau de pilotabilité aux montants du cadran
#' @param montants résultat de montants_cadran()
pilotabilite_montants <- function(montants, surcharges = character()) {
  montants$niveau <- if (nrow(montants) == 0) character() else niveau_comptes(montants$compte, montants$chapitre, surcharges)$niveau
  montants
}

#' Décomposition de l'évolution par niveau de pilotabilité
#'
#' @param v0,v1 montants de départ et d'arrivée par compte
#' @param niveau niveau de chaque compte
#' @param total0 dénominateur (total de départ de la collectivité)
#' @return data.frame(niveau, v0, v1, part0, contribution), un niveau par ligne
#' @keywords internal
decomposer_niveaux <- function(v0, v1, niveau, total0) {
  n <- names(NIVEAUX_PILOTABILITE)
  a0 <- vapply(n, function(k) sum(v0[niveau == k]), 0)
  a1 <- vapply(n, function(k) sum(v1[niveau == k]), 0)
  data.frame(niveau = n, v0 = a0, v1 = a1,
             part0 = if (total0 != 0) a0 / total0 else NA_real_,
             contribution = if (total0 != 0) (a1 - a0) / total0 else NA_real_,
             row.names = NULL, stringsAsFactors = FALSE)
}

