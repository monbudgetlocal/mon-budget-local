# Arbre du budget pour la rubrique « Recettes & dépenses » (mode citoyen) :
# uniquement des agrégats de l'OFGL, recalculés compte par compte depuis la
# balance DGFiP (moteur R/agregats_ofgl_moteur.R, reproduit au centime).
#
# Par nature : section × sens, puis
#   niveau 1  partition OFGL de la section (impôts et taxes, concours de
#             l'État… ; personnel, achats… ; équipement… ; FCTVA…)
#   niveau 2  sous-agrégats OFGL, montrés seulement s'ils couvrent au moins
#             la moitié du parent, avec un reste « Autres … » par différence
#   niveau 3  sous « Autres impôts et taxes » seulement (TVA, DMTO…)
#
# Par fonction (balance croisée nature × fonction) :
#   dépenses  fonction → sous-fonction → agrégat OFGL de niveau 1 ; le
#             remboursement de la dette à part ; « Non réparti » (01)
#   recettes  « Ressources générales » (impôts et taxes, concours de l'État,
#             FCTVA, emprunts : ils financent toutes les politiques) par
#             agrégat ; recettes liées à une politique (ventes, subventions et
#             participations, autres recettes) par fonction → sous-fonction →
#             agrégat.
#
# Format de l'arbre : section, sens, n1, l1, n2, l2, n3, l3 (identifiant et
# libellé de chaque niveau, NA sous une feuille), o1, o2, o3 (référence
# officielle : formule OFGL, code de fonction), montant.

#' Nœud de la nomenclature citoyenne : agrégat OFGL, libellé affiché,
#' pictogramme, sous-agrégats et libellé du reste par différence
#' @param general TRUE pour une ressource générale (non rattachée à une
#'   politique dans la présentation par fonction)
noeud_ofgl <- function(id, agregat, libelle = agregat, icone = NULL, enfants = NULL,
                       reste = NULL, general = FALSE) {
  list(id = id, agregat = agregat, libelle = libelle, icone = icone, enfants = enfants,
       reste = reste, general = general)
}

NOMENCLATURE_CITOYENNE <- list(
  fonctionnement = list(
    recettes = list(
      noeud_ofgl("impots", "Impôts et taxes", icone = "receipt", general = TRUE, enfants = list(
        noeud_ofgl("impots_locaux", "Impôts locaux"),
        noeud_ofgl("autres_impots", "Autres impôts et taxes", reste = "Autres taxes", enfants = list(
          noeud_ofgl("tva", "TVA", "Part de TVA nationale"),
          noeud_ofgl("dmto", "DMTO après péreq.", "Droits de mutation (DMTO)"),
          noeud_ofgl("ticpe", "TICPE", "Taxe sur les carburants (TICPE)"),
          noeud_ofgl("tsca", "TSCA", "Taxe sur les contrats d'assurance (TSCA)"),
          noeud_ofgl("cartes_grises", "Cartes grises"),
          noeud_ofgl("teom", "Taxe d'enlévement des ordures ménagères", "Taxe d'enlèvement des ordures ménagères"),
          noeud_ofgl("mobilite", "Versement transport", "Versement mobilité (transports)")
        ))
      )),
      noeud_ofgl("concours", "Concours de l'Etat", "Concours de l'État", icone = "landmark", general = TRUE, enfants = list(
        noeud_ofgl("dgf", "Dotation globale de fonctionnement", "Dotation globale de fonctionnement (DGF)"),
        noeud_ofgl("perequation", "Péréquations et compensations fiscales"),
        noeud_ofgl("autres_dotations", "Autres dotations de fonctionnement")
      )),
      noeud_ofgl("subventions", "Subventions reçues et participations", icone = "hand-heart",
                 reste = "Autres subventions et participations", enfants = list(
        noeud_ofgl("cnsa", "CNSA", "Concours de la CNSA (autonomie)"),
        noeud_ofgl("fmdi", "FMDI", "Fonds de mobilisation pour l'insertion (FMDI)")
      )),
      noeud_ofgl("ventes", "Ventes de biens et services", icone = "store"),
      noeud_ofgl("autres", "Autres recettes de fonctionnement", icone = "dots")
    ),
    depenses = list(
      noeud_ofgl("personnel", "Frais de personnel", icone = "users"),
      noeud_ofgl("achats", "Achats et charges externes", icone = "cart"),
      noeud_ofgl("intervention", "Dépenses d'intervention", icone = "hand-heart",
                 reste = "Autres dépenses d'intervention", enfants = list(
        noeud_ofgl("rsa", "Allocations RSA", "Revenu de solidarité active (RSA)"),
        noeud_ofgl("apa", "Allocations APA", "Allocation personnalisée d'autonomie (APA)"),
        noeud_ofgl("pch", "Allocations PCH", "Prestation de compensation du handicap (PCH)"),
        noeud_ofgl("hebergement", "Frais d'hébergement"),
        noeud_ofgl("sdis", "Contributions aux SDIS", "Contribution au service d'incendie et de secours (SDIS)"),
        noeud_ofgl("transport", "Contributions aux organismes de transport"),
        noeud_ofgl("subventions_privees", "Subventions aux personnes de droit privé",
                   "Subventions aux associations et personnes de droit privé")
      )),
      noeud_ofgl("interets", "Charges financières", icone = "percent"),
      noeud_ofgl("autres", "Autres dépenses de fonctionnement", icone = "dots")
    )
  ),
  investissement = list(
    recettes = list(
      noeud_ofgl("fctva", "FCTVA", "Remboursement de TVA (FCTVA)", icone = "receipt", general = TRUE),
      noeud_ofgl("dotations", "Autres dotations et subventions", icone = "hand-heart",
                 reste = "Subventions et autres dotations", enfants = list(
        noeud_ofgl("ddec", "DDEC", "Dotation départementale d'équipement des collèges (DDEC)"),
        noeud_ofgl("dres", "DRES", "Dotation régionale d'équipement scolaire (DRES)")
      )),
      noeud_ofgl("autres", "Autres recettes d'investissement", icone = "dots",
                 reste = "Autres recettes", enfants = list(
        noeud_ofgl("cessions", "Produit des cessions d'immobilisations", "Ventes de biens (cessions)")
      )),
      noeud_ofgl("emprunts", "Emprunts hors GAD", "Emprunts nouveaux", icone = "landmark", general = TRUE)
    ),
    depenses = list(
      noeud_ofgl("equipement", "Dépenses d'équipement", icone = "tools"),
      noeud_ofgl("subventions", "Subventions d'équipement versées", icone = "hand-heart"),
      noeud_ofgl("autres", "Autres dépenses d'investissement", icone = "dots"),
      noeud_ofgl("dette", "Remboursements d'emprunts hors GAD", "Remboursement de la dette (capital)",
                 icone = "trending-down")
    )
  )
)

# Sous-agrégats montrés s'ils couvrent au moins cette part de leur parent
SEUIL_COUVERTURE_OFGL <- 0.5

# Pictogrammes des fonctions (premier niveau de l'axe fonction)
ICONES_FONCTIONS <- c(
  `0` = "building", `1` = "shield", `2` = "book", `3` = "ticket", `4` = "heart",
  `5` = "home", `6` = "briefcase", `7` = "leaf", `8` = "bus", `9` = "briefcase", `01` = "dots",
  generales = "landmark", dette = "trending-down"
)

ID_RESSOURCES_GENERALES <- "generales"
LIBELLE_RESSOURCES_GENERALES <- "Ressources générales (impôts, dotations de l'État, emprunts)"
LIBELLE_NON_REPARTI <- "Non réparti entre les politiques"

#' Pictogramme d'un agrégat de niveau 1 (nature) ou d'une fonction ; NULL à défaut
icone_poste <- function(section, sens, id) {
  if (length(id) == 0 || is.na(id)) return(NULL)
  for (n in NOMENCLATURE_CITOYENNE[[section]][[sens]]) if (identical(n$id, id)) return(n$icone)
  if (id %in% names(ICONES_FONCTIONS)) return(ICONES_FONCTIONS[[id]])
  NULL
}

SECTIONS_BUDGET <- c(fonctionnement = "Fonctionnement", investissement = "Investissement")
SENS_BUDGET <- c(recettes = "Recettes", depenses = "Dépenses")

#' Libellé complet d'une section et d'un sens (« Dépenses de fonctionnement »)
libelle_section_sens <- function(section, sens) {
  paste(SENS_BUDGET[[sens]], if (section == "investissement") "d'investissement" else "de fonctionnement")
}

#' Agrégats OFGL de la nomenclature citoyenne (tous niveaux)
agregats_nomenclature_citoyenne <- function() {
  parcourir <- function(noeuds) unlist(lapply(noeuds, function(n) c(n$agregat, parcourir(n$enfants))))
  unique(unlist(lapply(NOMENCLATURE_CITOYENNE, function(s) lapply(s, parcourir))))
}

COLONNES_ARBRE <- c("section", "sens", "n1", "l1", "n2", "l2", "n3", "l3", "o1", "o2", "o3")

arbre_vide <- function() {
  a <- as.data.frame(stats::setNames(replicate(length(COLONNES_ARBRE), character(), simplify = FALSE), COLONNES_ARBRE),
                     stringsAsFactors = FALSE)
  a$montant <- numeric()
  a
}

#' Somme des montants par clé (compte, fonction), lignes nulles retirées
sommer_ventilation <- function(d, cles) {
  if (nrow(d) == 0) return(d[c(cles, "montant")])
  s <- stats::aggregate(d["montant"], d[cles], sum)
  s$montant <- round(s$montant, 2)
  s[s$montant != 0, , drop = FALSE]
}

#' Feuilles d'un nœud de la nomenclature : lignes (compte, fonction) du
#' nœud, rangées sous ses sous-agrégats s'ils couvrent assez le parent
#'
#' @param lignes contributions du nœud (ventiler_ofgl, colonnes clés + montant)
#' @param ventilation toutes les contributions de l'exercice
#' @param niveau niveau du nœud (1 à 3)
#' @param reference fonction(noeud) → texte de référence officielle
#' @return data.frame : clés, montant, n1..n3, l1..l3, o1..o3 (niveaux ≥ niveau)
feuilles_noeud <- function(noeud, lignes, ventilation, niveau, cles, reference) {
  res <- NULL
  if (length(noeud$enfants) > 0 && niveau < 3 && nrow(lignes) > 0) {
    parts <- lapply(noeud$enfants, function(e) {
      sommer_ventilation(ventilation[ventilation$agregat == e$agregat, , drop = FALSE], cles)
    })
    total <- sum(lignes$montant)
    couvert <- sum(vapply(parts, function(p) sum(p$montant), 0))
    if (total > 0 && couvert >= SEUIL_COUVERTURE_OFGL * total) {
      morceaux <- list()
      for (i in seq_along(noeud$enfants)) {
        if (nrow(parts[[i]]) == 0) next
        morceaux[[length(morceaux) + 1]] <- feuilles_noeud(noeud$enfants[[i]], parts[[i]], ventilation,
                                                           niveau + 1, cles, reference)
      }
      # Reste par différence : parent − sous-agrégats, clé par clé
      retires <- do.call(rbind, lapply(parts, function(p) { p$montant <- -p$montant; p }))
      reste <- sommer_ventilation(rbind(lignes[c(cles, "montant")], retires), cles)
      if (nrow(reste) > 0) {
        n_reste <- noeud_ofgl(paste0(noeud$id, "_reste"), NA_character_,
                              noeud$reste %||% paste("Autres", tolower(noeud$libelle)))
        n_reste$parent <- noeud$agregat
        morceaux[[length(morceaux) + 1]] <- feuilles_noeud(n_reste, reste, ventilation, niveau + 1, cles, reference)
      }
      res <- do.call(rbind, morceaux)
    }
  }
  if (is.null(res)) {
    res <- lignes[c(cles, "montant")]
    for (k in 1:3) res[paste0(c("n", "l", "o"), k)] <- NA_character_
  }
  res[[paste0("n", niveau)]] <- noeud$id
  res[[paste0("l", niveau)]] <- noeud$libelle
  res[[paste0("o", niveau)]] <- reference(noeud)
  res
}

#' Arbre du budget d'un exercice en agrégats OFGL
#'
#' @param balance table normalisée d'un exercice : balance_dgfip() pour
#'   l'axe « nature », balance_fonction_dgfip() pour l'axe « fonction »
#' @param profil résultat de profil_ofgl()
#' @param axe "nature" ou "fonction"
#' @return data.frame au format de l'arbre (voir en-tête) ; attributs
#'   « totaux » (agrégats recalculés), « formules », « annee_formules » et
#'   « nomenclature »
arbre_ofgl <- function(balance, profil, axe = "nature") {
  b <- balance[balance$type_budget == "principal", , drop = FALSE]
  if (nrow(b) == 0) return(arbre_vide())
  if (axe == "fonction" && !"fonction" %in% names(b)) stop("Balance sans fonction")
  an <- b$exercice[1]
  nomenclature <- b$nomenclature[1]
  v <- ventiler_ofgl(b, agregats_nomenclature_citoyenne(), profil)
  formules <- attr(v, "formules")
  cles <- intersect(c("compte", "fonction"), names(v))
  annee_formules <- min(an, max(formules_ofgl()$formules$annee))
  reference <- function(n) {
    if (is.na(n$agregat)) {
      return(sprintf("Calculé par différence : agrégat OFGL « %s » moins les agrégats détaillés", n$parent))
    }
    f <- formules[[n$agregat]]
    if (is.na(f)) return(sprintf("Agrégat OFGL « %s »", n$agregat))
    sprintf("Agrégat OFGL « %s » (formule %d, %s) : %s", n$agregat, annee_formules,
            sub("A$", "", nomenclature), gsub("\\s+", " ", trimws(f)))
  }

  morceaux <- list()
  for (section in names(NOMENCLATURE_CITOYENNE)) for (sens in names(NOMENCLATURE_CITOYENNE[[section]])) {
    for (n in NOMENCLATURE_CITOYENNE[[section]][[sens]]) {
      lignes <- sommer_ventilation(v[v$agregat == n$agregat, , drop = FALSE], cles)
      if (nrow(lignes) == 0) next
      f <- feuilles_noeud(n, lignes, v, 1, cles, reference)
      f$section <- section
      f$sens <- sens
      f$general <- n$general
      morceaux[[length(morceaux) + 1]] <- f
    }
  }
  if (length(morceaux) == 0) return(arbre_vide())
  feuilles <- do.call(rbind, morceaux)
  if (axe == "fonction") feuilles <- feuilles_par_fonction(feuilles, nomenclature)

  arbre <- agreger_arbre(feuilles)
  attr(arbre, "totaux") <- totaux_ofgl(v)
  attr(arbre, "formules") <- formules
  attr(arbre, "annee_formules") <- annee_formules
  attr(arbre, "nomenclature") <- nomenclature
  arbre
}

#' Recompose les feuilles de nature selon l'axe fonction (voir en-tête)
feuilles_par_fonction <- function(feuilles, nomenclature) {
  fn <- feuilles$fonction
  f <- ifelse(startsWith(fn, "01"), "01", substr(fn, 1, 1))
  sf <- ifelse(f == "01", "01", substr(fn, 1, 2))
  famille <- substr(nomenclature, 1, 3)
  nature <- feuilles[c("n1", "l1", "o1", "n2", "l2", "o2")]
  res <- feuilles
  # Par défaut : fonction → sous-fonction → agrégat de niveau 1
  res$n1 <- f
  res$l1 <- ifelse(f == "01", LIBELLE_NON_REPARTI, libelle_fonction(f, nomenclature))
  res$o1 <- ifelse(f == "01", sprintf("%s · sous-fonction 01 « Opérations non ventilables »", famille),
                   sprintf("%s · fonction %s", famille, f))
  res$n2 <- sf
  res$l2 <- ifelse(f == "01", LIBELLE_NON_REPARTI, libelle_sous_fonction(sf, nomenclature, "citoyen"))
  res$o2 <- ifelse(f == "01", res$o1, sprintf("%s · sous-fonction %s « %s »", famille, sf,
                                              libelle_sous_fonction(sf, nomenclature, "officiel")))
  res$n3 <- nature$n1
  res$l3 <- nature$l1
  res$o3 <- nature$o1
  # Ressources générales : par agrégat, puis sous-agrégat, sans fonction
  g <- feuilles$sens == "recettes" & feuilles$general
  res$n1[g] <- ID_RESSOURCES_GENERALES
  res$l1[g] <- LIBELLE_RESSOURCES_GENERALES
  res$o1[g] <- paste("Impôts, dotations de l'État et emprunts financent l'ensemble des politiques",
                     "et ne sont pas rattachés à l'une d'elles.")
  res[g, c("n2", "l2", "o2", "n3", "l3", "o3")] <- nature[g, c("n1", "l1", "o1", "n2", "l2", "o2")]
  # Remboursement de la dette : à part, quelle que soit la fonction
  d <- feuilles$section == "investissement" & feuilles$sens == "depenses" & feuilles$n1 == "dette"
  res[d, c("n1", "l1", "o1")] <- nature[d, c("n1", "l1", "o1")]
  res[d, c("n2", "l2", "o2", "n3", "l3", "o3")] <- NA_character_

  res
}

#' Agrège les feuilles par nœud (identifiants et libellés des trois niveaux)
agreger_arbre <- function(feuilles) {
  cles <- c("section", "sens", "n1", "l1", "n2", "l2", "n3", "l3")
  cle <- do.call(paste, c(lapply(feuilles[cles], function(x) ifelse(is.na(x), "\001", x)), sep = "\t"))
  sommes <- tapply(feuilles$montant, cle, sum)
  premiere <- !duplicated(cle)
  arbre <- feuilles[premiere, COLONNES_ARBRE]
  arbre$montant <- round(as.numeric(sommes[cle[premiere]]), 2)
  arbre <- arbre[arbre$montant != 0, , drop = FALSE]
  rownames(arbre) <- NULL
  arbre
}

#' Total d'une section et d'un sens (somme des montants de l'arbre)
total_budget <- function(arbre, section = NULL, sens = NULL) {
  garde <- rep(TRUE, nrow(arbre))
  if (!is.null(section)) garde <- garde & arbre$section == section
  if (!is.null(sens)) garde <- garde & arbre$sens == sens
  round(sum(arbre$montant[garde]), 2)
}

#' Enfants d'un nœud de l'arbre : montants agrégés au niveau suivant
#'
#' @param chemin identifiants déjà choisis (n1, puis n2…), vecteur vide à la racine
#' @param positifs TRUE : seulement les montants positifs (mondrian) ; FALSE :
#'   tous les montants non nuls
#' @return data.frame : id, libelle, montant (décroissants), officiel,
#'   a_enfants (le nœud se détaille encore)
enfants_budget <- function(arbre, section, sens, chemin = character(), positifs = TRUE) {
  vide <- data.frame(id = character(), libelle = character(), montant = numeric(),
                     officiel = character(), a_enfants = logical())
  niveau <- length(chemin) + 1
  if (niveau > 3) return(vide)
  garde <- arbre$section == section & arbre$sens == sens
  for (k in seq_along(chemin)) garde <- garde & !is.na(arbre[[paste0("n", k)]]) & arbre[[paste0("n", k)]] == chemin[k]
  a <- arbre[garde, , drop = FALSE]
  n <- paste0("n", niveau)
  a <- a[!is.na(a[[n]]), , drop = FALSE]
  if (nrow(a) == 0) return(vide)
  l <- paste0("l", niveau)
  agr <- stats::aggregate(a["montant"], a[c(n, l)], sum)
  names(agr) <- c("id", "libelle", "montant")
  o <- paste0("o", niveau)
  agr$officiel <- if (o %in% names(a)) a[[o]][match(agr$id, a[[n]])] else NA_character_
  suivant <- paste0("n", niveau + 1)
  agr$a_enfants <- if (niveau < 3 && suivant %in% names(a)) {
    vapply(agr$id, function(i) any(!is.na(a[[suivant]][a[[n]] == i])), TRUE)
  } else FALSE
  agr$montant <- round(agr$montant, 2)
  agr <- agr[if (positifs) agr$montant > 0 else agr$montant != 0, , drop = FALSE]
  agr[order(-agr$montant), , drop = FALSE]
}

#' Arbre mixte : dépenses par fonction, recettes par nature
#'
#' Les attributs (totaux, formules) sont ceux de l'arbre par nature, établi
#' sur la balance complète.
arbre_mixte <- function(nature, fonction) {
  colonnes <- union(names(nature), names(fonction))
  completer <- function(a) {
    for (c in setdiff(colonnes, names(a))) a[[c]] <- NA
    a[colonnes]
  }
  res <- rbind(completer(nature[nature$sens == "recettes", , drop = FALSE]),
               completer(fonction[fonction$sens == "depenses", , drop = FALSE]))
  for (a in c("totaux", "formules", "annee_formules", "nomenclature")) attr(res, a) <- attr(nature, a)
  res
}

#' Libellé d'un nœud (le dernier élément du chemin)
libelle_noeud <- function(arbre, section, sens, chemin) {
  if (length(chemin) == 0) return(libelle_section_sens(section, sens))
  garde <- arbre$section == section & arbre$sens == sens
  for (k in seq_along(chemin)) garde <- garde & !is.na(arbre[[paste0("n", k)]]) & arbre[[paste0("n", k)]] == chemin[k]
  arbre[[paste0("l", length(chemin))]][garde][1]
}
