# Moteur des agrégats OFGL : les formules publiées par l'OFGL
# (data-raw/02_formules_ofgl.R) sont appliquées à la balance DGFiP, compte par
# compte (et fonction par fonction pour la balance croisée nature × fonction).
#
# Résultat additif : la somme des contributions d'un agrégat sur ses comptes
# (et ses fonctions) redonne l'agrégat publié par l'OFGL, au centime.
#
# Grammaire des formules (montants des opérations réelles, OBNET − OOB) :
#   D / C   débits / crédits bruts des comptes commençant par le préfixe
#   DN / CN débits − crédits / crédits − débits
#   SD / SC soldes débiteurs / créditeurs de sortie (encours de dette)
#   minimum(D16449 ; C16449)  le plus petit des deux montants (gestion
#                             active de la dette)
#   Nom d'agrégat             renvoi à un autre agrégat (développé)
#   « (…) »                   commentaire, ignoré

# Profils particuliers (SIREN) : type de collectivité au sens de l'OFGL et
# variantes de formules. La Corse et les CTU de Guyane et de Martinique sont
# rangées par la DGFiP avec les départements, par l'OFGL avec les régions.
PROFILS_OFGL_PARTICULIERS <- list(
  `217500016` = list(type = "Communes", variantes = c("paris", "mgp"), base = "communes"),
  `237500079` = list(type = "Régions", variantes = "idf", base = "regions"),
  `200076958` = list(type = "Régions", variantes = "corse", base = "regions"),
  `200052678` = list(type = "Régions", variantes = "guyane_martinique", base = "regions"),
  `200055507` = list(type = "Régions", variantes = "guyane_martinique", base = "regions"),
  `200046977` = list(type = "Groupements à fiscalité propre", variantes = "lyon", base = "gfp")
)
SIREN_METROPOLE_GRAND_PARIS <- "200054781"

# Repérage des variantes dans les remarques de l'OFGL
MOTIFS_VARIANTES_OFGL <- c(
  paris = "Ville de Paris",
  mgp = "communes (de la|appartenant à la) Métropole du Grand Paris",
  ept = "établissements publics territoriaux",
  lyon = "Métropole de Lyon",
  idf = "Ile-de-France",
  guyane_martinique = "CTU de Guyane et de Martinique",
  corse = "Collectivité Corse"
)

TYPES_OFGL <- c(communes = "Communes", gfp = "Groupements à fiscalité propre",
                departements = "Départements", regions = "Régions")

.formules_ofgl_cache <- new.env(parent = emptyenv())

#' Référentiel des formules et définitions OFGL (data-raw/formules_ofgl.rds)
formules_ofgl <- function() {
  if (is.null(.formules_ofgl_cache$ref)) {
    # Depuis la racine du projet (application) ou depuis tests/testthat
    chemins <- file.path(c(".", file.path("..", "..")), "data-raw", "formules_ofgl.rds")
    chemin <- chemins[file.exists(chemins)][1]
    if (is.na(chemin)) {
      stop("Formules OFGL introuvables. Exécutez : Rscript data-raw/02_formules_ofgl.R")
    }
    .formules_ofgl_cache$ref <- readRDS(chemin)
  }
  .formules_ofgl_cache$ref
}

#' Profil OFGL d'une collectivité : type de collectivité des formules,
#' variantes applicables (Paris, Métropole du Grand Paris, EPT…) et base
#' OFGL où lire les montants publiés
#'
#' @param famille famille DGFiP (colonne famille_dgfip du référentiel)
#' @return list(type, variantes, base)
profil_ofgl <- function(siren, famille, reference = collectivites_reference()) {
  p <- PROFILS_OFGL_PARTICULIERS[[siren]]
  if (!is.null(p)) return(p)
  variantes <- character()
  if (famille == "communes") {
    ligne <- reference[reference$siren == siren, ]
    if (nrow(ligne) > 0 && identical(ligne$siren_gfp[1], SIREN_METROPOLE_GRAND_PARIS)) variantes <- "mgp"
  }
  if (famille == "gfp" && siren %in% reference$siren_ept) variantes <- "ept"
  list(type = TYPES_OFGL[[famille]], variantes = variantes, base = famille)
}

#' Formule OFGL d'un agrégat, pour un profil, un exercice et une nomenclature
#'
#' Choix de la variante : formule spécifique au profil s'il en existe une ;
#' sinon formule générale ; sinon formule « à l'exclusion de … » qui
#' n'exclut pas le profil. Exercice postérieur au dernier millésime publié :
#' formules du dernier millésime. Nomenclature abrégée (M14A, M57A) sans
#' formule : celle de la nomenclature développée.
#'
#' @return chaîne, NA sans formule
formule_ofgl <- function(agregat, profil, annee, nomenclature) {
  f <- formules_ofgl()$formules
  f <- f[f$type == profil$type & f$agregat == agregat, ]
  if (nrow(f) == 0) return(NA_character_)
  annee <- min(annee, max(f$annee))
  f <- f[f$annee == annee, ]
  x <- f[f$nomenclature == nomenclature, ]
  if (nrow(x) == 0) x <- f[f$nomenclature == sub("A$", "", nomenclature), ]
  if (nrow(x) == 0) return(NA_character_)
  motifs <- MOTIFS_VARIANTES_OFGL[profil$variantes]
  concerne <- function(r) any(vapply(motifs, function(m) grepl(m, r), TRUE))
  specifique <- startsWith(x$remarque, "formule spécifique")
  for (m in motifs) {
    s <- specifique & grepl(m, x$remarque)
    if (any(s)) return(x$formule[s][1])
  }
  if (any(x$remarque == "")) return(x$formule[x$remarque == ""][1])
  exclusion <- grepl("exclusion", x$remarque) & !vapply(x$remarque, concerne, TRUE)
  if (any(exclusion)) return(x$formule[exclusion][1])
  NA_character_
}

#' Termes élémentaires d'une formule OFGL, renvois aux autres agrégats
#' développés
#'
#' @return data.frame : code (D, C, DN, CN, SD, SC, SDN, SCN ; MIND… pour
#'   un minimum), prefixe, code2 et prefixe2 (second terme d'un minimum),
#'   coef (+1 / −1)
termes_ofgl <- function(agregat, profil, annee, nomenclature, profondeur = 0) {
  vide <- data.frame(code = character(), prefixe = character(), code2 = character(),
                     prefixe2 = character(), coef = numeric(), stringsAsFactors = FALSE)
  f <- formule_ofgl(agregat, profil, annee, nomenclature)
  if (is.na(f) || profondeur > 8) return(NULL)
  f <- gsub("\\s*\\([^;()]*[a-zé][^;()]*\\)", "", f)   # commentaires
  f <- gsub("minimum\\(\\s*([A-Z]+[0-9]+)\\s*;\\s*([A-Z]+[0-9]+)\\s*\\)", "MIN[\\1,\\2]", f)
  morceaux <- regmatches(f, gregexpr("(^|[+-])\\s*[^+-]+", f))[[1]]
  res <- list(vide)
  for (t in morceaux) {
    signe <- if (grepl("^\\s*-", t)) -1 else 1
    t <- trimws(sub("^\\s*[+-]\\s*", "", t))
    if (!nzchar(t)) next
    mm <- regmatches(t, regexec("^MIN\\[([A-Z]+)([0-9]+),([A-Z]+)([0-9]+)\\]$", t))[[1]]
    if (length(mm) == 5) {
      res[[length(res) + 1]] <- data.frame(code = paste0("MIN", mm[2]), prefixe = mm[3], code2 = mm[4], prefixe2 = mm[5],
                                           coef = signe, stringsAsFactors = FALSE)
      next
    }
    m <- regmatches(t, regexec("^(SDN|SCN|SD|SC|DN|CN|D|C)([0-9]+)$", t))[[1]]
    if (length(m) == 3) {
      res[[length(res) + 1]] <- data.frame(code = m[2], prefixe = m[3], code2 = NA_character_,
                                           prefixe2 = NA_character_, coef = signe, stringsAsFactors = FALSE)
      next
    }
    sous <- termes_ofgl(t, profil, annee, nomenclature, profondeur + 1)
    if (is.null(sous)) return(NULL)   # renvoi sans formule : agrégat incalculable
    sous$coef <- sous$coef * signe
    res[[length(res) + 1]] <- sous
  }
  do.call(rbind, res)
}

#' Ventilation d'agrégats OFGL sur les lignes d'une balance
#'
#' @param balance table normalisée d'un seul exercice (balance_dgfip ou
#'   balance_fonction_dgfip) ; seul le budget principal est retenu
#' @param agregats noms d'agrégats OFGL
#' @param profil résultat de profil_ofgl()
#' @return data.frame : exercice, agregat, compte, fonction (si la balance en
#'   porte une), montant — contributions non nulles ; attribut « formules »
#'   (formule de chaque agrégat, NA si incalculable)
ventiler_ofgl <- function(balance, agregats, profil) {
  b <- balance[balance$type_budget == "principal", ]
  stopifnot(length(unique(b$exercice)) <= 1)
  avec_fonction <- "fonction" %in% names(b)
  formules <- stats::setNames(rep(NA_character_, length(agregats)), agregats)
  if (nrow(b) == 0) {
    res <- data.frame(exercice = integer(), agregat = character(), compte = character(), montant = numeric())
    if (avec_fonction) res$fonction <- character()
    attr(res, "formules") <- formules
    return(res)
  }
  an <- b$exercice[1]
  nomenclature <- b$nomenclature[1]
  reel <- b$operation == "reel"
  sortie <- b$operation == "sortie"
  debit <- b$sens == "debit"
  credit <- b$sens == "credit"
  prefixes <- new.env(parent = emptyenv())
  garde_prefixe <- function(p) {
    if (is.null(prefixes[[p]])) prefixes[[p]] <- startsWith(b$compte, p)
    prefixes[[p]]
  }
  # Contribution signée de chaque ligne de la balance à un terme élémentaire
  valeur_terme <- function(code, p) {
    g <- garde_prefixe(p)
    switch(code,
      D = ifelse(g & reel & debit, b$montant, 0),
      C = ifelse(g & reel & credit, b$montant, 0),
      DN = ifelse(g & reel, ifelse(debit, b$montant, -b$montant), 0),
      CN = ifelse(g & reel, ifelse(credit, b$montant, -b$montant), 0),
      SD = ifelse(g & sortie & debit, b$montant, 0),
      SC = ifelse(g & sortie & credit, b$montant, 0),
      SDN = ifelse(g & sortie, ifelse(debit, b$montant, -b$montant), 0),
      SCN = ifelse(g & sortie, ifelse(credit, b$montant, -b$montant), 0)
    )
  }
  morceaux <- list()
  for (ag in agregats) {
    t <- termes_ofgl(ag, profil, an, nomenclature)
    if (is.null(t)) next
    formules[[ag]] <- formule_ofgl(ag, profil, an, nomenclature)
    v <- numeric(nrow(b))
    for (i in seq_len(nrow(t))) {
      if (startsWith(t$code[i], "MIN")) {
        # Le plus petit des deux montants, sur l'ensemble de la collectivité
        a <- valeur_terme(sub("^MIN", "", t$code[i]), t$prefixe[i])
        z <- valeur_terme(t$code2[i], t$prefixe2[i])
        v <- v + t$coef[i] * (if (sum(a) <= sum(z)) a else z)
      } else {
        v <- v + t$coef[i] * valeur_terme(t$code[i], t$prefixe[i])
      }
    }
    garde <- v != 0
    if (!any(garde)) next
    m <- data.frame(exercice = an, agregat = ag, compte = b$compte[garde], montant = v[garde],
                    stringsAsFactors = FALSE)
    if (avec_fonction) m$fonction <- b$fonction[garde]
    morceaux[[length(morceaux) + 1]] <- m
  }
  res <- if (length(morceaux)) do.call(rbind, morceaux) else {
    data.frame(exercice = integer(), agregat = character(), compte = character(), montant = numeric())
  }
  if (avec_fonction) {
    if (!"fonction" %in% names(res)) res$fonction <- character()
    res$fonction[is.na(res$fonction) | res$fonction == ""] <- "01"
  }
  cles <- intersect(c("exercice", "agregat", "compte", "fonction"), names(res))
  if (nrow(res) > 0) {
    res <- stats::aggregate(res["montant"], res[cles], sum)
    res$montant <- round(res$montant, 2)
    res <- res[res$montant != 0, ]
  }
  rownames(res) <- NULL
  attr(res, "formules") <- formules
  res
}

#' Total par agrégat d'une ventilation
totaux_ofgl <- function(ventilation) {
  if (nrow(ventilation) == 0) return(stats::setNames(numeric(), character()))
  s <- tapply(ventilation$montant, ventilation$agregat, sum)
  round(stats::setNames(as.numeric(s), names(s)), 2)
}

#' Montants publiés par l'OFGL pour une collectivité (budget principal)
#'
#' @param profil résultat de profil_ofgl() (sa base désigne le jeu OFGL)
#' @return data.frame : exercice, agregat, montant
agregats_publies_ofgl <- function(siren, profil, dossier_cache = file.path("cache", "ofgl")) {
  jeu <- STRATES_OFGL[[profil$base]]$jeu
  fichier <- file.path(dossier_cache, sprintf("publies_%s_%s.rds", profil$base, siren))
  vide <- data.frame(exercice = integer(), agregat = character(), montant = numeric())
  if (absence_notee(fichier)) return(vide)
  table_gardee(fichier, function() {
    x <- ods_csv(PORTAIL_OFGL, jeu, select = "exer,agregat,montant",
                 where = sprintf("siren='%s' and type_de_budget='Budget principal'", siren))
    if (nrow(x) == 0) {
      noter_absence(fichier)
      return(vide)
    }
    data.frame(exercice = as.integer(substr(x$exer, 1, 4)), agregat = x$agregat,
               montant = round(as.numeric(x$montant), 2), stringsAsFactors = FALSE)
  })
}

#' Écarts entre agrégats recalculés et agrégats publiés par l'OFGL
#'
#' @param totaux vecteur nommé (totaux_ofgl) d'un exercice
#' @param publies résultat de agregats_publies_ofgl()
#' @return data.frame : agregat, recalcule, publie, ecart (NA si non publié)
controle_ofgl <- function(totaux, publies, exercice) {
  p <- publies[publies$exercice == exercice, ]
  publie <- p$montant[match(names(totaux), p$agregat)]
  data.frame(agregat = names(totaux), recalcule = unname(totaux), publie = publie,
             ecart = round(unname(totaux) - publie, 2), stringsAsFactors = FALSE)
}
