# Cadran de l'analyse dynamique des recettes et des dépenses (mode pro) : chaque poste de dépenses (ou de
# recettes) réelles de fonctionnement placé selon
#   - en abscisse, sa part dans les DRF (ou RRF) de l'année de départ ;
#   - en ordonnée, son taux d'évolution sur la période (cumulé ou annuel moyen).
#
# Part de départ plutôt que part finale : la part finale vaut
# s1 = s0 × (1 + g) / (1 + G) et dépend donc du taux g porté en ordonnée
# (corrélation mécanique). Avec la part de départ, part × taux cumulé donne
# exactement la contribution du poste à l'évolution du total :
#   (T1 − T0) / T0 = Σ s0_i × g_i
#
# Choix arrêtés (prototype) :
#   - exercices en nomenclature M57 seulement (pas de rupture M14 → M57) ;
#   - opérations réelles du budget principal, nettes par compte (définition
#     OFGL) : DRF = débits − crédits de la classe 6, RRF = crédits − débits de
#     la classe 7 ; un compte à solde négatif (atténuations : 6419, 739…) est
#     un point à part, à gauche de 0 ;
#   - retraitements Klopfer H0 ⊂ H1 ⊂ H2 ⊂ H3 (H2 par défaut) : les comptes
#     retirés sortent des postes et du total ;
#   - postes sous un seuil de part regroupés en « Autres » (seuil appliqué au
#     périmètre affiché : le total, ou le poste dans lequel on est descendu) ;
#     un poste nul à l'une des bornes (né ou disparu sur la période) y va aussi ;
#   - lissage des bornes facultatif : moyenne des deux premières années contre
#     moyenne des deux dernières.

# Mailles d'agrégation, de la plus large à la plus fine
MAILLES_CADRAN <- c(chapitre = "Chapitre", `2` = "2 chiffres", `3` = "3 chiffres",
                    `4` = "4 chiffres", compte = "Compte")

# Comptes retirés par hypothèse de retraitement Klopfer (M57), cumulatifs
KLOPFER_M57 <- list(
  H0 = list(recettes = "775", depenses = character()),
  H1 = list(recettes = "773", depenses = "673"),
  H2 = list(recettes = c("755", "756", "7584"),
            depenses = c("6583", "6584", "6585", "65131", "65132")),
  H3 = list(recettes = "75888", depenses = c("65888", "65138", "65181"))
)
HYPOTHESES_KLOPFER <- c(H0 = "H0 · cessions", H1 = "H1 · + produits et charges exceptionnels",
                        H2 = "H2 · + annulations et régularisations", H3 = "H3 · + autres régularisations")

#' Comptes retirés par une hypothèse Klopfer (cumul des hypothèses inférieures)
#' @param sens "depenses" ou "recettes"
comptes_klopfer <- function(hypothese = "H2", sens = c("depenses", "recettes")) {
  sens <- match.arg(sens)
  rang <- match(hypothese, names(KLOPFER_M57))
  if (is.na(rang)) return(character())
  unlist(lapply(KLOPFER_M57[seq_len(rang)], `[[`, sens), use.names = FALSE)
}

.plan_m57_cache <- new.env(parent = emptyenv())

#' Plan de comptes M57 des classes 6 et 7 (data-raw/plan_comptes_m57.rds)
plan_comptes_m57 <- function() {
  if (is.null(.plan_m57_cache$plan)) {
    chemins <- file.path(c(".", file.path("..", "..")), "data-raw", "plan_comptes_m57.rds")
    chemin <- chemins[file.exists(chemins)][1]
    if (is.na(chemin)) stop("Plan de comptes M57 introuvable. Exécutez : Rscript data-raw/05_plan_comptes_m57.R")
    .plan_m57_cache$plan <- readRDS(chemin)
  }
  .plan_m57_cache$plan
}

#' Chapitre budgétaire des opérations réelles de chaque compte
#'
#' Chapitre de dépense (DR) d'abord pour la classe 6, de recette (RR) d'abord
#' pour la classe 7 ; à défaut l'autre (6419 → 013 côté dépenses, 739 → 014
#' côté recettes). Un compte absent du plan (subdivision locale, compte
#' agrégé) prend le chapitre de ses subdivisions, sinon celui de son parent.
#' @param comptes codes de compte
#' @param sens "depenses", "recettes" ou "investissement"
chapitre_compte <- function(comptes, sens = c("depenses", "recettes", "investissement"), plan = plan_comptes_m57()) {
  sens <- match.arg(sens)
  # Investissement : chapitres par préfixe (R/cadran_investissement.R)
  if (sens == "investissement") return(chapitre_investissement(comptes))
  p <- plan$comptes
  chap <- if (sens == "depenses") ifelse(nzchar(p$dr), p$dr, p$rr) else ifelse(nzchar(p$rr), p$rr, p$dr)
  feuilles <- p$compte[nzchar(chap)]
  chap <- chap[nzchar(chap)]
  # Chapitre de chaque préfixe : le plus fréquent parmi ses subdivisions
  prefixes <- do.call(rbind, lapply(seq_len(max(nchar(feuilles))), function(k) {
    garde <- nchar(feuilles) >= k
    data.frame(prefixe = substr(feuilles[garde], 1, k), chapitre = chap[garde], stringsAsFactors = FALSE)
  }))
  compte_par <- table(paste(prefixes$prefixe, prefixes$chapitre))
  cles <- strsplit(names(compte_par), " ", fixed = TRUE)
  t <- data.frame(prefixe = vapply(cles, `[`, "", 1), chapitre = vapply(cles, `[`, "", 2),
                  n = as.integer(compte_par), stringsAsFactors = FALSE)
  t <- t[order(t$prefixe, -t$n), ]
  t <- t[!duplicated(t$prefixe), ]
  table_chap <- stats::setNames(t$chapitre, t$prefixe)
  vapply(as.character(comptes), function(a) {
    for (k in nchar(a):1) {
      ch <- table_chap[substr(a, 1, k)]
      if (!is.na(ch)) return(unname(ch))
    }
    NA_character_
  }, "", USE.NAMES = FALSE)
}

#' Code de regroupement d'un compte à une maille
#' @keywords internal
code_maille <- function(comptes, chapitres, maille) {
  if (identical(maille, "chapitre")) return(chapitres)
  if (identical(maille, "compte")) return(comptes)
  n <- as.integer(maille)
  ifelse(nchar(comptes) <= n, comptes, substr(comptes, 1, n))
}

#' Libellé d'un poste du cadran
#' @keywords internal
libelle_poste <- function(codes, maille, plan = plan_comptes_m57(), axe = "nature") {
  if (identical(axe, "fonction")) {
    return(ifelse(codes == FONCTION_NON_VENTILABLE, "Opérations non ventilables", libelle_fonction_m57(codes)))
  }
  # Comptes d'investissement (classes 1, 2, 4) : hors du plan des classes 6 et 7
  invest <- substr(codes, 1, 1) %in% c("1", "2", "4")
  if (identical(maille, "chapitre")) {
    lib <- plan$chapitres$libelle[match(codes, plan$chapitres$chapitre)]
    lib[invest] <- CHAPITRES_INVESTISSEMENT[codes[invest]]
    return(ifelse(is.na(lib), paste("Chapitre", codes), lib))
  }
  lib <- plan$comptes$libelle[match(codes, plan$comptes$compte)]
  lib[invest] <- libelle_compte_investissement(codes[invest])
  # Subdivision locale absente du plan : libellé du parent le plus proche
  manque <- which(is.na(lib) & !invest)
  for (i in manque) {
    for (k in (nchar(codes[i]) - 1):1) {
      l <- plan$comptes$libelle[match(substr(codes[i], 1, k), plan$comptes$compte)]
      if (!is.na(l)) { lib[i] <- paste0(l, " (subdivision)"); break }
    }
  }
  ifelse(is.na(lib), paste("Compte", codes), lib)
}

#' Montants nets par compte et par exercice (opérations réelles, budget
#' principal, M57), hors comptes retirés par l'hypothèse Klopfer
#'
#' @param balance table normalisée (R/balances_dgfip.R), plusieurs exercices
#' @param sens "depenses" (classe 6, débit − crédit) ou "recettes" (classe 7,
#'   crédit − débit)
#' @return data.frame(compte, chapitre, exercice, montant)
montants_cadran <- function(balance, sens = c("depenses", "recettes"), hypothese = "H2",
                            plan = plan_comptes_m57()) {
  sens <- match.arg(sens)
  classe <- if (sens == "depenses") "6" else "7"
  b <- balance[balance$operation == "reel" & balance$type_budget == "principal" &
                 substr(balance$nomenclature, 1, 3) == "M57" & substr(balance$compte, 1, 1) == classe, ]
  retires <- comptes_klopfer(hypothese, sens)
  if (length(retires) > 0) {
    hors <- Reduce(`|`, lapply(retires, function(r) startsWith(b$compte, r)))
    b <- b[!hors, ]
  }
  if (nrow(b) == 0) return(data.frame(compte = character(), chapitre = character(), exercice = integer(), montant = numeric()))
  signe <- if (sens == "depenses") ifelse(b$sens == "debit", 1, -1) else ifelse(b$sens == "credit", 1, -1)
  b$net <- b$montant * signe
  m <- stats::aggregate(net ~ compte + exercice, b, sum)
  names(m)[names(m) == "net"] <- "montant"
  m$chapitre <- chapitre_compte(m$compte, sens, plan)
  m$chapitre[is.na(m$chapitre)] <- "?"
  m[, c("compte", "chapitre", "exercice", "montant")]
}

#' Exercices en M57 du budget principal
exercices_m57 <- function(balance) {
  b <- balance[balance$type_budget == "principal", ]
  sort(unique(b$exercice[substr(b$nomenclature, 1, 3) == "M57"]))
}

#' Données d'un cadran
#'
#' @param montants résultat de montants_cadran()
#' @param debut,fin bornes de la période (exercices)
#' @param maille une des clés de MAILLES_CADRAN
#' @param filtre chemin de descente : liste de list(maille, code) ; seuls les
#'   comptes qui appartiennent à chacun de ces postes sont gardés
#' @param seuil part minimale (en fraction du périmètre affiché) en deçà de
#'   laquelle un poste rejoint « Autres »
#' @param lisser moyenne des deux premières et des deux dernières années
#' @param niveaux niveaux de pilotabilité retenus (R/pilotabilite.R) quand
#'   les montants portent une colonne `niveau` : seuls leurs comptes forment
#'   les postes, le dénominateur reste le total de la collectivité ; NULL :
#'   tous les comptes
#' @param axe "nature" (postes = comptes) ou "fonction" (postes = codes
#'   fonction, montants de montants_fonction()) : mailles et libellés
#' @return data.frame, une ligne par poste : code, libelle, v0, v1, part0
#'   (part dans le total de départ), part1, taux (cumulé), tcam,
#'   contribution (points d'évolution du total), autres (TRUE pour le poste
#'   « Autres »), n_comptes, detail (comptes regroupés dans « Autres ») ;
#'   attributs : total0, total1, taux_total, tcam_total, perimetre0 (montant
#'   de départ du périmètre affiché), annees (fenêtres de départ et
#'   d'arrivée), duree, lissage (TRUE s'il a pu s'appliquer) ; si les
#'   montants portent un niveau de pilotabilité : colonnes r_subi, r_inertie,
#'   r_court (répartition du poste) et attributs pilotabilite (décomposition
#'   du périmètre affiché, tous niveaux) et niveaux (niveaux retenus)
donnees_cadran <- function(montants, debut, fin, maille = "chapitre", filtre = list(),
                           seuil = 0.01, lisser = FALSE, niveaux = NULL, plan = plan_comptes_m57(),
                           axe = "nature") {
  fen0 <- debut; fen1 <- fin
  lissage <- isTRUE(lisser) && (fin - debut) >= 3
  if (lissage) { fen0 <- c(debut, debut + 1); fen1 <- c(fin - 1, fin) }
  duree <- mean(fen1) - mean(fen0)
  valeur <- function(m, fen) {
    x <- m[m$exercice %in% fen, ]
    if (nrow(x) == 0) return(stats::setNames(numeric(), character()))
    s <- tapply(x$montant, x$compte, sum) / length(fen)
    s
  }
  # Total de la collectivité (dénominateur commun à tous les niveaux)
  total0 <- sum(montants$montant[montants$exercice %in% fen0]) / length(fen0)
  total1 <- sum(montants$montant[montants$exercice %in% fen1]) / length(fen1)

  m <- montants
  for (f in filtre) m <- m[code_maille(m$compte, m$chapitre, f$maille) == f$code, ]
  comptes <- unique(m$compte)
  v0 <- valeur(m, fen0)[comptes]; v0[is.na(v0)] <- 0
  v1 <- valeur(m, fen1)[comptes]; v1[is.na(v1)] <- 0
  chap <- m$chapitre[match(comptes, m$compte)]
  pilote <- "niveau" %in% names(m)
  decomposition <- NULL
  if (pilote) {
    niv <- m$niveau[match(comptes, m$compte)]
    decomposition <- decomposer_niveaux(v0, v1, niv, total0)
    if (!is.null(niveaux)) {
      garde <- niv %in% niveaux
      comptes <- comptes[garde]; v0 <- v0[garde]; v1 <- v1[garde]; chap <- chap[garde]; niv <- niv[garde]
    }
  }
  code <- code_maille(comptes, chap, maille)

  postes <- data.frame(code = sort(unique(code)), stringsAsFactors = FALSE)
  postes$v0 <- as.numeric(tapply(v0, code, sum)[postes$code])
  postes$v1 <- as.numeric(tapply(v1, code, sum)[postes$code])
  postes$n_comptes <- as.integer(table(code)[postes$code])
  if (pilote) {
    # Répartition du poste par niveau, en valeur absolue (arrivée, à défaut départ)
    poids <- ifelse(abs(v1) > 0.005, abs(v1), abs(v0))
    for (k in names(NIVEAUX_PILOTABILITE)) {
      postes[[paste0("a_", k)]] <- as.numeric(tapply(poids * (niv == k), code, sum)[postes$code])
    }
  }
  postes <- postes[abs(postes$v0) > 0.005 | abs(postes$v1) > 0.005, ]
  perimetre0 <- sum(postes$v0)

  # « Autres » : petits postes (positifs) et postes nés ou disparus
  part_perimetre <- if (abs(perimetre0) > 0) postes$v0 / perimetre0 else rep(0, nrow(postes))
  ne_disparu <- abs(postes$v0) < 0.005 | abs(postes$v1) < 0.005
  petit <- postes$v0 >= 0 & part_perimetre < seuil
  regroupe <- ne_disparu | petit
  # Un seul petit poste ne fait pas un « Autres »
  if (sum(regroupe) == 1 && !ne_disparu[regroupe]) regroupe[] <- FALSE
  postes$autres <- FALSE
  postes$detail <- ""
  if (any(regroupe)) {
    r <- postes[regroupe, ]
    autres <- data.frame(code = "Autres", v0 = sum(r$v0), v1 = sum(r$v1), n_comptes = sum(r$n_comptes),
                         autres = TRUE, stringsAsFactors = FALSE)
    if (pilote) for (k in names(NIVEAUX_PILOTABILITE)) autres[[paste0("a_", k)]] <- sum(r[[paste0("a_", k)]])
    autres$detail <- paste(r$code, collapse = ", ")
    postes <- rbind(postes[!regroupe, ], autres)
  }
  postes$libelle <- ifelse(postes$autres, sprintf("Autres postes (%d)", sum(regroupe)),
                           libelle_poste(postes$code, maille, plan, axe))
  postes$part0 <- if (total0 != 0) postes$v0 / total0 else NA_real_
  postes$part1 <- if (total1 != 0) postes$v1 / total1 else NA_real_
  postes$taux <- ifelse(abs(postes$v0) > 0.005, postes$v1 / postes$v0 - 1, NA_real_)
  rapport <- postes$v1 / postes$v0
  postes$tcam <- ifelse(abs(postes$v0) > 0.005 & rapport > 0 & duree > 0, rapport^(1 / duree) - 1, NA_real_)
  postes$contribution <- if (total0 != 0) (postes$v1 - postes$v0) / total0 else NA_real_
  colonnes <- c("code", "libelle", "v0", "v1", "part0", "part1", "taux", "tcam", "contribution", "autres", "n_comptes", "detail")
  if (pilote) {
    somme <- rowSums(postes[, paste0("a_", names(NIVEAUX_PILOTABILITE)), drop = FALSE])
    for (k in names(NIVEAUX_PILOTABILITE)) postes[[paste0("r_", k)]] <- ifelse(somme > 0, postes[[paste0("a_", k)]] / somme, NA_real_)
    colonnes <- c(colonnes, paste0("r_", names(NIVEAUX_PILOTABILITE)))
  }
  postes <- postes[order(-abs(postes$v0)), colonnes]
  row.names(postes) <- NULL
  structure(postes,
            total0 = total0, total1 = total1,
            taux_total = if (total0 != 0) total1 / total0 - 1 else NA_real_,
            tcam_total = if (total0 > 0 && total1 > 0 && duree > 0) (total1 / total0)^(1 / duree) - 1 else NA_real_,
            perimetre0 = perimetre0, annees = list(depart = fen0, arrivee = fen1),
            duree = duree, lissage = lissage,
            pilotabilite = decomposition, niveaux = if (pilote) niveaux %||% names(NIVEAUX_PILOTABILITE))
}

#' Maille suivante pour descendre dans un poste (NULL au plus fin)
maille_suivante <- function(maille, axe = "nature") {
  mailles <- mailles_axe(axe)
  i <- match(maille, names(mailles))
  if (is.na(i) || i >= length(mailles)) NULL else names(mailles)[i + 1]
}

#' Première maille, à partir de `maille`, qui détaille un poste en plus d'un
#' sous-poste (on saute « chapitre 65 → 65 » ou « 611 → 611 ») ; au plus fin,
#' la maille la plus fine
#' @param montants résultat de montants_cadran()
#' @param filtre chemin de descente (voir donnees_cadran)
maille_utile <- function(montants, filtre, maille, axe = "nature") {
  m <- montants
  for (f in filtre) m <- m[code_maille(m$compte, m$chapitre, f$maille) == f$code, ]
  repeat {
    if (length(unique(code_maille(m$compte, m$chapitre, maille))) > 1) return(maille)
    suivante <- maille_suivante(maille, axe)
    if (is.null(suivante)) return(maille)
    maille <- suivante
  }
}
