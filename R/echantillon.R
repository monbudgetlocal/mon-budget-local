# Échantillon de collectivités (mode Explorateur·ice) : composition, montants
# par collectivité et par compte, panel constant en M57, agrégation et
# diffusion d'une tendance.
#
# Choix arrêtés :
#   - un type de collectivité par échantillon ; filtres cumulés (tranche de
#     population, puis un territoire), plus des ajouts et retraits à la main ;
#   - plafond strict (PLAFOND_ECHANTILLON) : au-delà, on demande d'affiner ;
#   - panel constant : seules les collectivités dont le budget principal est
#     en M57 (développée ou abrégée) sur toute la période sont gardées ;
#   - cadran des postes = somme des montants de l'échantillon (« consolidé »,
#     contributions exactes) ; la diffusion (part des collectivités en hausse,
#     évolution médiane) dit si la tendance est générale ou tirée par
#     quelques-unes.
#
# Données : balances DGFiP agrégées côté serveur par l'API Opendatasoft
# (somme par SIREN et par compte, budget principal, classes 6 et 7 ; pour
# l'investissement, comptes 10, 13, 16, 2, 45 et 481), par lots de SIREN ;
# cache disque par collectivité et par exercice, un dossier par section.

PLAFOND_ECHANTILLON <- 600
LOT_SIREN <- 150

TYPES_ECHANTILLON <- c(communes = "Communes", gfp = "Intercommunalités",
                       departements = "Départements", regions = "Régions")

# Bornes des tranches de population : strates publiées par l'OFGL (champs
# tranche_population, gfp_tranche_population, dep_tranche_population ;
# libellés dans R/strates_ofgl.R et R/comparaison.R) ; aucune pour les
# régions
BORNES_TRANCHES <- list(
  communes = c(0, 100, 200, 500, 2000, 3500, 5000, 10000, 20000, 50000, 100000, Inf),
  gfp = c(0, 15000, 25000, 50000, 100000, 300000, Inf),
  departements = c(0, 250000, 500000, 750000, 1000000, Inf)
)

# Natures juridiques des intercommunalités (codes BANATIC regroupés)
NATURES_ECHANTILLON <- c(CC = "Communautés de communes", CA = "Communautés d'agglomération",
                         CU = "Communautés urbaines", METRO = "Métropoles", EPT = "Établissements territoriaux")

# SIREN de la Collectivité de Corse (rattachement des communes et intercos)
SIREN_CORSE <- "200076958"

# Territoires proposés par type de collectivité
TERRITOIRES_ECHANTILLON <- list(
  communes = c(france = "Toute la France", gfp = "Même interco", departement = "Même département",
               region = "Même région", choix = "Au choix"),
  gfp = c(france = "Toute la France", departement = "Même département", region = "Même région", choix = "Au choix"),
  departements = c(france = "Toute la France", region = "Même région", outremer = "Hexagone + Corse / outre-mer",
                   choix = "Au choix"),
  regions = c(france = "Toute la France", outremer = "Hexagone + Corse / outre-mer", choix = "Au choix")
)

# Territoires de la comparaison de santé financière : l'Hexagone, avec ou
# sans la Corse, et l'outre-mer se choisissent directement
TERRITOIRES_SANTE <- list(
  communes = c(france = "Toute la France", hexagone = "Hexagone", hexagone_corse = "Hexagone et Corse",
               outremer_seul = "Outre-mer", gfp = "Même interco", departement = "Même département",
               region = "Même région", choix = "Au choix"),
  gfp = c(france = "Toute la France", hexagone = "Hexagone", hexagone_corse = "Hexagone et Corse",
          outremer_seul = "Outre-mer", departement = "Même département", region = "Même région", choix = "Au choix"),
  departements = c(france = "Toute la France", hexagone = "Hexagone", outremer_seul = "Outre-mer",
                   region = "Même région", choix = "Au choix"),
  regions = c(france = "Toute la France", hexagone = "Hexagone", hexagone_corse = "Hexagone et Corse",
              outremer_seul = "Outre-mer", choix = "Au choix")
)
CHAMP_TERRITOIRE <- c(gfp = "siren_gfp", departement = "siren_dep", region = "siren_reg")

#' Tranches de population d'un type de collectivité (libellés nommés par code)
tranches_echantillon <- function(famille) {
  switch(famille, communes = TRANCHES_COMMUNES, gfp = TRANCHES_GFP, departements = TRANCHES_DEPARTEMENTS, NULL)
}

#' Zone géographique : "hexagone", "corse" ou "outremer"
#'
#' Régions et départements d'après leur code (outre_mer()) et la Collectivité
#' de Corse ; communes et intercommunalités d'après leur région de
#' rattachement (le code INSEE des intercommunalités n'est pas renseigné).
#' @param x lignes du référentiel
#' @param ref référentiel complet (régions de rattachement)
zone_geographique <- function(x, ref = x) {
  locale <- x$famille_dgfip %in% c("communes", "gfp")
  om <- outre_mer(x)
  regions <- ref[ref$strate == "Région", ]
  om_reg <- regions$siren[outre_mer(regions) %in% TRUE]
  om[locale] <- x$siren_reg[locale] %in% om_reg
  corse <- x$siren == SIREN_CORSE | (locale & x$siren_reg %in% SIREN_CORSE)
  ifelse(corse, "corse", ifelse(om %in% TRUE, "outremer", "hexagone"))
}

#' Code de tranche de population ("0", "1"…) ; NA sans strate publiée
tranche_population <- function(population, famille) {
  b <- BORNES_TRANCHES[[famille]]
  if (is.null(b)) return(rep(NA_character_, length(population)))
  as.character(findInterval(population, b, rightmost.closed = TRUE) - 1L)
}

#' Collectivité d'outre-mer ?
#' @param ref lignes du référentiel
outre_mer <- function(ref) {
  # Régions et collectivités territoriales uniques (Martinique, Guyane, Corse : rangées parmi
  # les départements, strate « Région ») portent un code région : outre-mer = 01 à 06.
  code_region <- ref$famille_dgfip == "regions" |
    (ref$famille_dgfip == "departements" & !is.na(ref$strate) & ref$strate == "Région")
  code <- ifelse(ref$famille_dgfip %in% c("regions", "departements"), ref$code_insee,
                 substr(ref$code_insee, 1, 2))
  ifelse(code_region, suppressWarnings(as.integer(code)) < 10, startsWith(code, "97"))
}

#' Valeurs possibles d'un territoire (SIREN nommés par leur nom)
#' @param ref référentiel complet
valeurs_territoire <- function(ref, famille, mode) {
  champ <- CHAMP_TERRITOIRE[mode]
  if (is.na(champ)) return(character())
  sirens <- unique(stats::na.omit(ref[[champ]][ref$famille_dgfip == famille]))
  noms <- ref$nom[match(sirens, ref$siren)]
  ok <- !is.na(noms)
  v <- stats::setNames(sirens[ok], noms[ok])
  v[order(normaliser_texte(names(v)))]
}

#' Compose l'échantillon
#'
#' @param ref référentiel complet (collectivites_reference())
#' @param famille type de collectivité (famille DGFiP)
#' @param tranches codes de tranche retenus (vide : toutes)
#' @param mode territoire (clé de TERRITOIRES_ECHANTILLON[[famille]])
#' @param valeur SIREN du territoire, ou "metropole" / "outremer"
#' @param natures natures juridiques retenues (colonne nature, intercommunalités)
#' @param ajouts,retraits SIREN ajoutés ou retirés à la main
#' @return lignes du référentiel, avec la colonne origine ("filtre", "ajout")
composer_echantillon <- function(ref, famille, tranches = character(), mode = "france", valeur = NULL,
                                 ajouts = character(), retraits = character(), natures = character()) {
  base <- ref[ref$famille_dgfip == famille, ]
  zones <- function() zone_geographique(base, ref)
  garde <- switch(
    mode,
    france = rep(TRUE, nrow(base)),
    hexagone = zones() == "hexagone",
    hexagone_corse = zones() != "outremer",
    outremer_seul = zones() == "outremer",
    choix = rep(FALSE, nrow(base)),
    outremer = if (is.null(valeur)) rep(TRUE, nrow(base))
               else outre_mer(base) == identical(valeur, "outremer"),
    { champ <- CHAMP_TERRITOIRE[mode]
      if (is.na(champ) || is.null(valeur) || !nzchar(valeur)) rep(FALSE, nrow(base))
      else !is.na(base[[champ]]) & base[[champ]] == valeur }
  )
  garde[is.na(garde)] <- FALSE
  if (length(tranches) > 0 && !is.null(BORNES_TRANCHES[[famille]])) {
    garde <- garde & tranche_population(base$population, famille) %in% tranches
  }
  if (length(natures) > 0 && "nature" %in% names(base)) {
    garde <- garde & base$nature %in% natures
  }
  garde <- garde | base$siren %in% ajouts
  garde <- garde & !base$siren %in% retraits
  e <- base[garde, ]
  e$origine <- ifelse(e$siren %in% ajouts, "ajout", "filtre")
  e[order(-e$population), ]
}

# ---- Données ----

#' Requête des montants réels nets par SIREN et compte (classes 6 et 7,
#' budget principal) pour un lot de collectivités et un exercice
#' @return URL d'export CSV
url_montants_echantillon <- function(famille, sirens, exercice, section = "fonctionnement",
                                     budgets = "principal") {
  def <- BALANCES_DGFIP[[famille]]
  filtre_ex <- switch(def$exer, aucun = NULL, texte = sprintf("exer='%d'", exercice), date = sprintf("year(exer)=%d", exercice))
  where <- paste(c(if (identical(budgets, "principal")) "cbudg='1'", sprintf("siren in (%s)", paste0("'", sirens, "'", collapse = ",")),
                   filtre_comptes_section(section), filtre_ex), collapse = " and ")
  ods_url_csv(PORTAIL_DGFIP, def$jeu(exercice),
              select = "siren, compte, nomen, sum(obnetdeb) as obnetdeb, sum(oobdeb) as oobdeb, sum(obnetcre) as obnetcre, sum(oobcre) as oobcre",
              where = where, group_by = "siren, compte, nomen")
}

#' Requête des montants réels nets par SIREN, compte et fonction (classes 6
#' et 7, budget principal) : présentation croisée nature × fonction, un jeu
#' par exercice, tous types de collectivités confondus
#' @return URL d'export CSV
url_montants_fonction <- function(sirens, exercice, section = "fonctionnement") {
  where <- paste(c("cbudg='1'", sprintf("siren in (%s)", paste0("'", sirens, "'", collapse = ",")),
                   filtre_comptes_section(section)), collapse = " and ")
  ods_url_csv(PORTAIL_DGFIP, jeu_balance_fonction(exercice),
              select = "siren, compte, fonction, nomen, sum(obnetdeb) as obnetdeb, sum(oobdeb) as oobdeb, sum(obnetcre) as obnetcre, sum(oobcre) as oobcre",
              where = where, group_by = "siren, compte, fonction, nomen")
}

# Préfixes des comptes demandés à l'API, par section (investissement : tous
# les comptes des périmètres de R/cadran_investissement.R)
PREFIXES_SECTION <- list(fonctionnement = c("6", "7"),
                         investissement = c("10", "13", "16", "2", "45", "481"))

#' Clause where des comptes d'une section
#' @keywords internal
filtre_comptes_section <- function(section = "fonctionnement") {
  sprintf("(%s)", paste(sprintf("startswith(compte,'%s')", PREFIXES_SECTION[[section]]), collapse = " or "))
}

#' Requête des nomenclatures du budget principal (toutes les collectivités
#' d'un type) pour un exercice
url_nomenclatures <- function(famille, exercice) {
  def <- BALANCES_DGFIP[[famille]]
  filtre_ex <- switch(def$exer, aucun = NULL, texte = sprintf("exer='%d'", exercice), date = sprintf("year(exer)=%d", exercice))
  ods_url_csv(PORTAIL_DGFIP, def$jeu(exercice), select = "siren, nomen",
              where = paste(c("cbudg='1'", filtre_ex), collapse = " and "), group_by = "siren, nomen")
}

.echantillon_memoire <- new.env(parent = emptyenv())

#' Nomenclature du budget principal de chaque collectivité d'un type, par
#' exercice (cache disque par exercice : une requête nationale légère)
#' @return data.frame(siren, exercice, nomen)
nomenclatures_echantillon <- function(famille, exercices = annees_balances_dgfip(famille),
                                      dossier_cache = file.path("cache", "echantillon"),
                                      telecharger = ods_csv_simultanes) {
  fichiers <- file.path(dossier_cache, sprintf("nomen_%s_%d.rds", famille, exercices))
  manque <- !file.exists(fichiers)
  if (any(manque)) {
    res <- telecharger(vapply(exercices[manque], function(a) url_nomenclatures(famille, a), ""))
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    for (k in seq_along(res)) {
      x <- res[[k]]
      if (is.null(x) || nrow(x) == 0) next
      saveRDS(data.frame(siren = x$siren, exercice = exercices[manque][k], nomen = x$nomen, stringsAsFactors = FALSE),
              fichiers[manque][k])
    }
  }
  presents <- fichiers[file.exists(fichiers)]
  if (length(presents) == 0) return(data.frame(siren = character(), exercice = integer(), nomen = character()))
  do.call(rbind, lapply(presents, readRDS))
}

#' Collectivités en M57 (développée ou abrégée) sur tous les exercices donnés
#' @param nomen résultat de nomenclatures_echantillon()
panel_m57 <- function(nomen, sirens, exercices) {
  m57 <- nomen[startsWith(nomen$nomen, "M57") & nomen$exercice %in% exercices, ]
  n <- table(m57$siren[!duplicated(paste(m57$siren, m57$exercice))])
  intersect(sirens, names(n)[n == length(unique(exercices))])
}

#' Montants réels par collectivité et par compte (avec cache disque)
#'
#' Les couples (collectivité, exercice) absents du cache sont demandés par
#' lots de LOT_SIREN collectivités. Une collectivité sans données un exercice
#' donné n'est pas mise en cache (retentée plus tard), sauf en mémoire de
#' session.
#' @param section "fonctionnement" (classes 6 et 7) ou "investissement"
#'   (PREFIXES_SECTION), chacune dans son dossier de cache
#' @param axe "nature" (balances par compte) ou "fonction" (présentation
#'   croisée nature × fonction : colonne fonction en plus, chapitres
#'   fonctionnels des régions décodés à la lecture ; absente pour les
#'   communes de moins de 3 500 habitants)
#' @param budgets "principal" (défaut) ou "tous" (budget principal et
#'   budgets annexes additionnés ; axe "nature" seulement), dans son dossier
#'   de cache
#' @return data.frame(siren, exercice, compte, nomen, debit, credit) :
#'   débits et crédits réels (OBNET − OOB) ; plus fonction par fonction
montants_echantillon_bruts <- function(sirens, famille, exercices, dossier_cache = NULL,
                                       telecharger = ods_csv_simultanes, axe = "nature", section = "fonctionnement",
                                       budgets = "principal") {
  par_fonction <- identical(axe, "fonction")
  invest <- identical(section, "investissement")
  tous <- identical(budgets, "tous") && !par_fonction
  dossier_cache <- dossier_cache %||% file.path("cache", paste0(if (par_fonction) "echantillon_fonction" else "echantillon",
                                                                if (invest) "_investissement", if (tous) "_tous_budgets"))
  # Clé distincte par section et par périmètre, y compris en mémoire de session
  cle <- function(s, a) sprintf("%s%s%s%s_%d", if (tous) "t_" else "", if (invest) "i_" else "",
                                if (par_fonction) "f_" else "", s, a)
  grille <- expand.grid(siren = sirens, exercice = exercices, stringsAsFactors = FALSE)
  grille$fichier <- file.path(dossier_cache, paste0(cle(grille$siren, grille$exercice), ".rds"))
  vide_memoire <- vapply(cle(grille$siren, grille$exercice), function(k) isTRUE(.echantillon_memoire[[k]]), TRUE)
  manque <- !file.exists(grille$fichier) & !vide_memoire
  if (any(manque)) {
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    a_faire <- grille[manque, ]
    lots <- do.call(rbind, lapply(split(a_faire, a_faire$exercice), function(g) {
      idx <- split(seq_len(nrow(g)), ceiling(seq_len(nrow(g)) / LOT_SIREN))
      do.call(rbind, lapply(idx, function(i) data.frame(exercice = g$exercice[1], sirens = I(list(g$siren[i])))))
    }))
    urls <- vapply(seq_len(nrow(lots)), function(k) {
      if (par_fonction) url_montants_fonction(lots$sirens[[k]], lots$exercice[k], section)
      else url_montants_echantillon(famille, lots$sirens[[k]], lots$exercice[k], section,
                                    budgets = if (tous) "tous" else "principal")
    }, "")
    res <- telecharger(urls)
    nombre <- function(x) { x[is.na(x) | x == ""] <- "0"; as.numeric(x) }
    for (k in seq_along(res)) {
      x <- res[[k]]
      if (is.null(x)) next   # échec : retenté au prochain appel
      d <- data.frame(siren = as.character(x$siren), compte = as.character(x$compte), nomen = x$nomen,
                      debit = round(nombre(x$obnetdeb) - nombre(x$oobdeb), 2),
                      credit = round(nombre(x$obnetcre) - nombre(x$oobcre), 2), stringsAsFactors = FALSE)
      if (par_fonction) d$fonction <- as.character(x$fonction)
      colonnes <- c("compte", if (par_fonction) "fonction", "nomen", "debit", "credit")
      for (s in lots$sirens[[k]]) {
        ds <- d[d$siren == s, colonnes]
        if (nrow(ds) > 0) saveRDS(ds, file.path(dossier_cache, paste0(cle(s, lots$exercice[k]), ".rds")))
        else .echantillon_memoire[[cle(s, lots$exercice[k])]] <- TRUE
      }
    }
  }
  presents <- file.exists(grille$fichier)
  if (!any(presents)) {
    vide <- data.frame(siren = character(), exercice = integer(), compte = character(), nomen = character(),
                       debit = numeric(), credit = numeric())
    if (par_fonction) vide$fonction <- character()
    return(vide)
  }
  do.call(rbind, lapply(which(presents), function(i) {
    d <- readRDS(grille$fichier[i])
    # Cache tel que publié ; chapitres fonctionnels (régions) décodés à la lecture
    if (par_fonction) d$fonction <- decoder_chapitres_fonctionnels(d$fonction)
    cbind(siren = grille$siren[i], exercice = grille$exercice[i], d, stringsAsFactors = FALSE)
  }))
}

#' Montants nets par collectivité, compte et exercice pour un sens, hors
#' comptes retirés par l'hypothèse Klopfer (M57 seulement)
#' @param bruts résultat de montants_echantillon_bruts()
#' @param axe "nature" ou "fonction" (compte = code fonction, chapitre =
#'   fonction de premier niveau, plus nature = chapitre de nature ; voir
#'   montants_fonction())
#' @return data.frame(siren, compte, chapitre, exercice, montant)
montants_echantillon <- function(bruts, sens = c("depenses", "recettes"), hypothese = "H2", plan = plan_comptes_m57(),
                                 axe = "nature") {
  sens <- match.arg(sens)
  classe <- if (sens == "depenses") "6" else "7"
  b <- bruts[substr(bruts$compte, 1, 1) == classe & startsWith(bruts$nomen, "M57"), ]
  retires <- comptes_klopfer(hypothese, sens)
  if (length(retires) > 0 && nrow(b) > 0) b <- b[!Reduce(`|`, lapply(retires, function(r) startsWith(b$compte, r))), ]
  if (nrow(b) == 0) {
    vide <- data.frame(siren = character(), compte = character(), chapitre = character(),
                       exercice = integer(), montant = numeric())
    if (identical(axe, "fonction")) vide$nature <- character()
    return(vide)
  }
  montant <- if (sens == "depenses") b$debit - b$credit else b$credit - b$debit
  if (identical(axe, "fonction")) {
    return(agreger_fonction_nature(data.frame(siren = b$siren, compte = b$compte, fonction = b$fonction,
                                              exercice = as.integer(b$exercice), montant = montant,
                                              stringsAsFactors = FALSE), sens, plan))
  }
  m <- data.frame(siren = b$siren, compte = b$compte, exercice = as.integer(b$exercice), montant = montant,
                  stringsAsFactors = FALSE)
  comptes <- unique(m$compte)
  chap <- chapitre_compte(comptes, sens, plan)
  chap[is.na(chap)] <- "?"
  m$chapitre <- chap[match(m$compte, comptes)]
  m[, c("siren", "compte", "chapitre", "exercice", "montant")]
}

#' Dépenses d'investissement par collectivité, compte et exercice (M57
#' seulement), selon un périmètre de R/cadran_investissement.R
#' @param bruts résultat de montants_echantillon_bruts(section = "investissement")
#' @param axe "nature" ou "fonction" (comme montants_echantillon())
#' @return data.frame(siren, compte, chapitre, exercice, montant), plus
#'   nature par fonction
montants_echantillon_investissement <- function(bruts, perimetre = PERIMETRE_INVESTISSEMENT_DEFAUT, axe = "nature") {
  b <- bruts[startsWith(bruts$nomen, "M57"), ]
  montant <- b$debit * signe_investissement(b$compte, "debit", perimetre) +
    b$credit * signe_investissement(b$compte, "credit", perimetre)
  garde <- montant != 0
  b <- b[garde, ]; montant <- montant[garde]
  if (nrow(b) == 0) {
    vide <- data.frame(siren = character(), compte = character(), chapitre = character(),
                       exercice = integer(), montant = numeric())
    if (identical(axe, "fonction")) vide$nature <- character()
    return(vide)
  }
  if (identical(axe, "fonction")) {
    return(agreger_fonction_nature(data.frame(siren = b$siren, compte = b$compte, fonction = b$fonction,
                                              exercice = as.integer(b$exercice), montant = montant,
                                              stringsAsFactors = FALSE), "investissement"))
  }
  data.frame(siren = b$siren, compte = b$compte, chapitre = chapitre_investissement(b$compte),
             exercice = as.integer(b$exercice), montant = montant, stringsAsFactors = FALSE)
}

#' Agrège les montants de l'échantillon (somme par compte et exercice)
agreger_echantillon <- function(m) {
  if (nrow(m) == 0) return(data.frame(compte = character(), chapitre = character(), exercice = integer(), montant = numeric()))
  a <- stats::aggregate(montant ~ compte + chapitre + exercice, m, sum)
  if ("niveau" %in% names(m)) a$niveau <- m$niveau[match(a$compte, m$compte)]
  a[, intersect(c("compte", "chapitre", "exercice", "montant", "niveau"), names(a))]
}

# ---- Diffusion ----

#' Valeurs de départ et d'arrivée par collectivité et par poste
#' @keywords internal
valeurs_par_collectivite <- function(m, d, maille, filtre) {
  for (f in filtre) m <- m[code_maille(m$compte, m$chapitre, f$maille) == f$code, ]
  if (!is.null(attr(d, "niveaux")) && "niveau" %in% names(m)) m <- m[m$niveau %in% attr(d, "niveaux"), ]
  annees <- attr(d, "annees")
  m$code <- code_maille(m$compte, m$chapitre, maille)
  somme <- function(fen) {
    x <- m[m$exercice %in% fen, ]
    if (nrow(x) == 0) return(data.frame(siren = character(), code = character(), v = numeric()))
    a <- stats::aggregate(montant ~ siren + code, x, sum)
    a$montant <- a$montant / length(fen)
    a
  }
  v0 <- somme(annees$depart); v1 <- somme(annees$arrivee)
  names(v0)[3] <- "v0"; names(v1)[3] <- "v1"
  v <- merge(v0, v1, by = c("siren", "code"), all = TRUE)
  v$v0[is.na(v$v0)] <- 0; v$v1[is.na(v$v1)] <- 0
  v
}

#' Ajoute aux postes d'un cadran la diffusion de leur évolution
#'
#' Pour chaque poste : n_ct (collectivités qui le portent au départ),
#' n_hausse, part_hausse (part de celles dont le montant augmente, en valeur
#' absolue pour un poste négatif), mediane (évolution médiane). Le poste
#' « Autres » est traité comme la somme des postes qu'il regroupe.
#' Attribut diffusion_total : la même chose pour le total affiché.
#' @param d résultat de donnees_cadran() sur les montants agrégés
#' @param m montants par collectivité (montants_echantillon(), éventuellement
#'   avec leur niveau de pilotabilité)
diffusion_postes <- function(d, m, maille, filtre = list()) {
  v <- valeurs_par_collectivite(m, d, maille, filtre)
  stat <- function(x) {
    if (nrow(x) == 0) return(c(n_ct = 0, n_hausse = 0, part_hausse = NA, mediane = NA))
    a <- stats::aggregate(cbind(v0, v1) ~ siren, x, sum)
    a <- a[abs(a$v0) > 0.5, ]
    if (nrow(a) == 0) return(c(n_ct = 0, n_hausse = 0, part_hausse = NA, mediane = NA))
    taux <- a$v1 / a$v0 - 1
    c(n_ct = nrow(a), n_hausse = sum(taux > 0), part_hausse = mean(taux > 0), mediane = stats::median(taux))
  }
  res <- t(vapply(seq_len(nrow(d)), function(i) {
    codes <- if (isTRUE(d$autres[i])) strsplit(d$detail[i], ", ", fixed = TRUE)[[1]] else d$code[i]
    stat(v[v$code %in% codes, ])
  }, c(n_ct = 0, n_hausse = 0, part_hausse = 0, mediane = 0)))
  if (nrow(d) == 0) res <- matrix(numeric(), 0, 4, dimnames = list(NULL, c("n_ct", "n_hausse", "part_hausse", "mediane")))
  d$n_ct <- as.integer(res[, "n_ct"]); d$n_hausse <- as.integer(res[, "n_hausse"])
  d$part_hausse <- res[, "part_hausse"]; d$mediane <- res[, "mediane"]
  attr(d, "diffusion_total") <- stat(v)
  d
}

# ---- Vue par collectivité ----

#' Données du cadran « une bulle par collectivité » pour un poste
#'
#' Abscisse : part du poste dans le total (DRF ou RRF) de la collectivité au
#' départ ; ordonnée : évolution du poste ; contribution : points
#' d'évolution du total de la collectivité. Ligne de référence : évolution
#' du poste pour l'échantillon agrégé.
#' @param m montants par collectivité
#' @param d cadran des postes (période, fenêtres, niveaux retenus)
#' @param code poste (à la maille de d), dans le chemin `filtre`
#' @param ref référentiel (noms)
#' @return data.frame au format de donnees_cadran() (code = SIREN), plus
#'   etiquette et population ; attributs : total0, total1, taux_total,
#'   tcam_total, annees, duree, lissage, sans_depart (collectivités sans
#'   montant de départ, hors graphique)
donnees_par_collectivite <- function(m, d, maille, filtre, code, ref) {
  annees <- attr(d, "annees"); duree <- attr(d, "duree")
  # Total de chaque collectivité (dénominateur de sa part)
  tot <- function(fen) {
    x <- m[m$exercice %in% fen, ]
    if (nrow(x) == 0) return(stats::setNames(numeric(), character()))
    tapply(x$montant, x$siren, sum) / length(fen)
  }
  t0 <- tot(annees$depart)
  v <- valeurs_par_collectivite(m, d, maille, filtre)
  v <- v[v$code == code, ]
  if (nrow(v) == 0) {
    return(structure(data.frame(code = character(), libelle = character(), v0 = numeric(), v1 = numeric(),
                                part0 = numeric(), part1 = numeric(), taux = numeric(), tcam = numeric(),
                                contribution = numeric(), autres = logical(), n_comptes = integer(), detail = character(),
                                etiquette = character(), population = numeric()),
                     total0 = 0, total1 = 0, taux_total = NA_real_, tcam_total = NA_real_, annees = annees,
                     duree = duree, lissage = attr(d, "lissage"), sans_depart = 0L))
  }
  t1 <- tot(annees$arrivee)
  sans_depart <- sum(abs(v$v0) <= 0.5)
  v <- v[abs(v$v0) > 0.5, ]
  i <- match(v$siren, ref$siren)
  noms <- ifelse(is.na(i), v$siren, ref$nom[i])
  den0 <- as.numeric(t0[v$siren]); den1 <- as.numeric(t1[v$siren])
  rapport <- v$v1 / v$v0
  out <- data.frame(
    code = v$siren, libelle = noms, v0 = v$v0, v1 = v$v1,
    part0 = v$v0 / den0, part1 = ifelse(is.na(den1) | den1 == 0, NA_real_, v$v1 / den1),
    taux = rapport - 1, tcam = ifelse(rapport > 0 & duree > 0, rapport^(1 / duree) - 1, NA_real_),
    contribution = (v$v1 - v$v0) / den0, autres = FALSE, n_comptes = 1L, detail = "",
    etiquette = ifelse(nchar(noms) > 22, paste0(substr(noms, 1, 21), "…"), noms),
    population = if (is.null(ref$population)) NA_real_ else ref$population[i],
    stringsAsFactors = FALSE
  )
  out <- out[order(-abs(out$v1)), ]
  row.names(out) <- NULL
  s0 <- sum(v$v0); s1 <- sum(v$v1)
  structure(out, total0 = s0, total1 = s1, taux_total = if (s0 != 0) s1 / s0 - 1 else NA_real_,
            tcam_total = if (s0 > 0 && s1 > 0 && duree > 0) (s1 / s0)^(1 / duree) - 1 else NA_real_,
            annees = annees, duree = duree, lissage = attr(d, "lissage"), sans_depart = sans_depart)
}
