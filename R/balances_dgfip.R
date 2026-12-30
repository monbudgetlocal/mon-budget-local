# Balances comptables DGFiP : choix du jeu, téléchargement filtré par SIREN,
# normalisation et cache local.
#
# Table normalisée (une ligne par compte, opération et sens) :
#   siren, exercice, budget (identifiant DGFiP du budget), type_budget
#   (principal / annexe), libelle_budget, nomenclature, compte,
#   operation (reel, ordre, entree, sortie), sens (debit, credit), montant,
#   source (identifiant du jeu DGFiP), et fonction pour les balances
#   croisées nature × fonction (NA si la ligne n'est pas ventilée)
# Opérations réelles = opérations budgétaires nettes (OBNET) moins les
# opérations d'ordre (OOB) ; entree / sortie = balances d'entrée et de
# sortie (soldes au 1er janvier et au 31 décembre).

#' Jeux de balances DGFiP par famille de collectivités
#'
#' `exer` indique comment filtrer l'exercice : "aucun" (un jeu par année),
#' "texte" ou "date" (type du champ exer dans le jeu).
BALANCES_DGFIP <- list(
  communes = list(annees = 2010:2025, exer = "aucun",
                  jeu = function(an) sprintf("balances-comptables-des-communes-en-%d", an)),
  gfp = list(annees = 2019:2025, exer = "texte",
             jeu = function(an) "balances-comptables-des-groupements-a-fiscalite-propre-depuis-2010"),
  departements = list(annees = 2019:2025, exer = "date",
                      jeu = function(an) "balances-comptables-des-departements"),
  regions = list(annees = 2020:2025, exer = "date",
                 jeu = function(an) "balances-comptables-des-regions-")
)

#' Années publiées pour une famille de collectivités
annees_balances_dgfip <- function(famille) {
  BALANCES_DGFIP[[famille]]$annees
}

#' Jeu et filtre à interroger pour une collectivité et un exercice
#'
#' @param famille famille DGFiP (colonne famille_dgfip du référentiel)
#' @return list(jeu, where)
requete_balance_dgfip <- function(famille, siren, exercice) {
  def <- BALANCES_DGFIP[[famille]]
  if (is.null(def)) stop("Famille DGFiP inconnue : ", famille)
  if (!exercice %in% def$annees) {
    stop(sprintf("Exercice %s non publié pour la famille %s", exercice, famille))
  }
  filtre_exercice <- switch(
    def$exer,
    aucun = NULL,
    texte = sprintf("exer='%d'", exercice),
    date = sprintf("year(exer)=%d", exercice)
  )
  list(
    jeu = def$jeu(exercice),
    where = paste(c(sprintf("siren='%s'", siren), filtre_exercice), collapse = " and ")
  )
}

#' Passe une balance brute DGFiP (une ligne par compte) en table normalisée
#'
#' @param brut data.frame tel que renvoyé par l'API (colonnes en caractères)
#' @param source identifiant du jeu DGFiP d'origine
normaliser_balance_dgfip <- function(brut, source) {
  vide <- data.frame(
    siren = character(), exercice = integer(), budget = character(),
    type_budget = character(), libelle_budget = character(), nomenclature = character(),
    compte = character(), operation = character(), sens = character(),
    montant = numeric(), source = character(), stringsAsFactors = FALSE
  )
  if (nrow(brut) == 0) return(vide)

  nombre <- function(x) {
    x[is.na(x) | x == ""] <- "0"
    as.numeric(x)
  }
  # Jusqu'en 2015, le budget est codé « BP » / « BA » (champ budget) et non
  # 1 / 3 (champ cbudg).
  if (!"cbudg" %in% names(brut)) brut$cbudg <- ifelse(brut$budget == "BP", "1", "3")
  cols <- c("bedeb", "becre", "obnetdeb", "obnetcre", "oobdeb", "oobcre", "sd", "sc")
  m <- lapply(brut[cols], nombre)

  base <- data.frame(
    siren = brut$siren,
    exercice = as.integer(substr(brut$exer, 1, 4)),
    budget = brut$ident,
    type_budget = ifelse(brut$cbudg == "1", "principal", "annexe"),
    libelle_budget = brut$lbudg,
    nomenclature = brut$nomen,
    compte = brut$compte,
    stringsAsFactors = FALSE
  )
  if ("fonction" %in% names(brut)) {
    base$fonction <- ifelse(is.na(brut$fonction) | brut$fonction == "", NA_character_, brut$fonction)
  }
  bloc <- function(operation, sens, montant) {
    cbind(base, operation = operation, sens = sens, montant = round(montant, 2),
          stringsAsFactors = FALSE)
  }
  long <- rbind(
    bloc("reel", "debit", m$obnetdeb - m$oobdeb),
    bloc("reel", "credit", m$obnetcre - m$oobcre),
    bloc("ordre", "debit", m$oobdeb),
    bloc("ordre", "credit", m$oobcre),
    bloc("entree", "debit", m$bedeb),
    bloc("entree", "credit", m$becre),
    bloc("sortie", "debit", m$sd),
    bloc("sortie", "credit", m$sc)
  )
  long <- long[long$montant != 0, ]
  long$source <- source
  row.names(long) <- NULL
  long
}

#' Balance normalisée d'une collectivité pour un exercice (avec cache disque)
#'
#' Un exercice sans données (pas encore publié, collectivité absente) n'est
#' pas mis en cache, pour être retenté plus tard.
#' @param famille famille DGFiP (colonne famille_dgfip du référentiel)
#' @param dossier_cache dossier du cache (ignoré par git)
balance_dgfip <- function(siren, famille, exercice,
                          dossier_cache = file.path("cache", "dgfip")) {
  fichier <- file.path(dossier_cache, sprintf("%s_%d.rds", siren, exercice))
  if (file.exists(fichier)) return(readRDS(fichier))

  requete <- requete_balance_dgfip(famille, siren, exercice)
  brut <- ods_csv(PORTAIL_DGFIP, requete$jeu, where = requete$where)
  balance <- normaliser_balance_dgfip(brut, source = requete$jeu)
  if (nrow(balance) > 0) {
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    saveRDS(balance, fichier)
  }
  balance
}

#' Balances normalisées d'une collectivité sur plusieurs exercices
#'
#' Les exercices absents du cache sont téléchargés simultanément ; un
#' exercice en échec ou sans données est simplement absent du résultat.
balances_dgfip <- function(siren, famille, exercices = annees_balances_dgfip(famille),
                           dossier_cache = file.path("cache", "dgfip")) {
  fichiers <- file.path(dossier_cache, sprintf("%s_%d.rds", siren, exercices))
  en_cache <- file.exists(fichiers)
  balances <- lapply(fichiers[en_cache], readRDS)

  demander <- !en_cache & !absence_notee(fichiers)
  a_charger <- exercices[demander]
  fichiers_a_charger <- fichiers[demander]
  if (length(a_charger) > 0) {
    requetes <- lapply(a_charger, function(an) requete_balance_dgfip(famille, siren, an))
    urls <- vapply(requetes, function(r) ods_url_csv(PORTAIL_DGFIP, r$jeu, where = r$where), "")
    bruts <- ods_csv_simultanes(urls)
    for (i in seq_along(a_charger)) {
      if (is.null(bruts[[i]])) next
      balance <- normaliser_balance_dgfip(bruts[[i]], source = requetes[[i]]$jeu)
      if (nrow(balance) == 0) {
        # Le dernier exercice peut être publié plus tard : jamais noté absent
        if (a_charger[i] < max(annees_balances_dgfip(famille))) noter_absence(fichiers_a_charger[i])
        next
      }
      dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
      saveRDS(balance, fichiers_a_charger[i])
      balances[[length(balances) + 1]] <- balance
    }
  }
  resultat <- do.call(rbind, balances)
  if (is.null(resultat)) normaliser_balance_dgfip(data.frame(), "") else resultat
}

# Balances croisées nature × fonction : un jeu par année, commun à toutes
# les collectivités (communes de 3 500 habitants et plus, intercommunalités,
# départements, régions), aux identifiants irréguliers.
JEUX_BALANCES_FONCTION <- c(
  `2012` = "avec5", `2013` = "avec4", `2014` = "avec3", `2015` = "avec2",
  `2016` = "avec1", `2017` = "avec-", `2018` = "avec0", `2019` = "avec6",
  `2020` = "avec7", `2021` = "avec8", `2022` = "2022",
  `2023` = "balances-comptables-des-collectivites-et-des-epl-avec-fonction-2023",
  `2024` = "avec-la-presentation-croisee-nature-fonction-2024",
  `2025` = "avec-la-presentation-croisee-nature-fonction-2025"
)

#' Années publiées en présentation croisée nature × fonction
annees_balances_fonction <- function() {
  as.integer(names(JEUX_BALANCES_FONCTION))
}

#' Identifiant du jeu nature × fonction d'un exercice
jeu_balance_fonction <- function(exercice) {
  suffixe <- JEUX_BALANCES_FONCTION[as.character(exercice)]
  if (is.na(suffixe)) stop(sprintf("Exercice %s non publié en présentation par fonction", exercice))
  if (startsWith(suffixe, "balances-")) return(unname(suffixe))
  paste0("balances-comptables-des-collectivites-et-des-etablissements-publics-locaux-", suffixe)
}

#' Balance normalisée par fonction d'une collectivité (avec cache disque)
#'
#' Même table que balance_dgfip(), avec la colonne fonction. Une
#' collectivité absente du jeu (commune de moins de 3 500 habitants) donne
#' une table vide, non mise en cache.
balance_fonction_dgfip <- function(siren, exercice,
                                   dossier_cache = file.path("cache", "dgfip_fonction")) {
  fichier <- file.path(dossier_cache, sprintf("%s_%d.rds", siren, exercice))
  # Chapitres fonctionnels des régions ramenés à la fonction (décodage à la
  # lecture : le cache garde la donnée telle que publiée)
  if (file.exists(fichier)) return(decoder_balance_fonction(readRDS(fichier)))

  jeu <- jeu_balance_fonction(exercice)
  brut <- ods_csv(PORTAIL_DGFIP, jeu, where = sprintf("siren='%s'", siren))
  balance <- normaliser_balance_dgfip(brut, source = jeu)
  if (nrow(balance) > 0) {
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    saveRDS(balance, fichier)
  }
  decoder_balance_fonction(balance)
}

#' Balances par fonction de plusieurs exercices, téléchargées simultanément
#' (cache disque par exercice, comme balance_fonction_dgfip)
#'
#' @return table normalisée avec colonne fonction (vide si la collectivité
#'   n'est publiée pour aucun exercice)
balances_fonction_dgfip <- function(siren, exercices = annees_balances_fonction(),
                                    dossier_cache = file.path("cache", "dgfip_fonction")) {
  exercices <- intersect(exercices, annees_balances_fonction())
  fichiers <- file.path(dossier_cache, sprintf("%s_%d.rds", siren, exercices))
  en_cache <- file.exists(fichiers)
  balances <- lapply(fichiers[en_cache], readRDS)
  demander <- !en_cache & !absence_notee(fichiers)
  a_charger <- exercices[demander]
  fichiers_a_charger <- fichiers[demander]
  if (length(a_charger) > 0) {
    jeux <- vapply(a_charger, jeu_balance_fonction, "")
    urls <- vapply(jeux, function(j) ods_url_csv(PORTAIL_DGFIP, j, where = sprintf("siren='%s'", siren)), "")
    bruts <- ods_csv_simultanes(urls)
    for (i in seq_along(a_charger)) {
      if (is.null(bruts[[i]])) next
      balance <- normaliser_balance_dgfip(bruts[[i]], source = jeux[i])
      if (nrow(balance) == 0) {
        # Le dernier exercice peut être publié plus tard : jamais noté absent
        if (a_charger[i] < max(annees_balances_fonction())) noter_absence(fichiers_a_charger[i])
        next
      }
      dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
      saveRDS(balance, fichiers_a_charger[i])
      balances[[length(balances) + 1]] <- balance
    }
  }
  resultat <- do.call(rbind, balances)
  if (is.null(resultat)) normaliser_balance_dgfip(data.frame(), "") else decoder_balance_fonction(resultat)
}
