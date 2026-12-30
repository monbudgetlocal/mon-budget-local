# Moyennes de strate, calculées sur les bases consolidées de l'OFGL (budgets
# principaux). Moyenne de strate = somme des montants / somme des
# populations (moyenne pondérée, comme les ratios publiés par la DGCL),
# avec les mêmes définitions OFGL que la vue d'ensemble.
#
# Strates : tranche de population pour les communes ; nature juridique et
# tranche pour les intercommunalités ; l'ensemble de la catégorie pour les
# départements et les régions (trop peu nombreux pour être découpés).

STRATES_OFGL <- list(
  communes = list(jeu = "ofgl-base-communes", champs = "tranche_population"),
  gfp = list(jeu = "ofgl-base-gfp", champs = c("nat_juridique", "gfp_tranche_population")),
  departements = list(jeu = "ofgl-base-departements", champs = character()),
  regions = list(jeu = "ofgl-base-regions", champs = character())
)

# Tranches de population de l'OFGL (strates DGCL)
TRANCHES_COMMUNES <- c(
  `0` = "de moins de 100 habitants", `1` = "de 100 à 200 habitants",
  `2` = "de 200 à 500 habitants", `3` = "de 500 à 2 000 habitants",
  `4` = "de 2 000 à 3 500 habitants", `5` = "de 3 500 à 5 000 habitants",
  `6` = "de 5 000 à 10 000 habitants", `7` = "de 10 000 à 20 000 habitants",
  `8` = "de 20 000 à 50 000 habitants", `9` = "de 50 000 à 100 000 habitants",
  `10` = "de 100 000 habitants et plus"
)
TRANCHES_GFP <- c(
  `0` = "de moins de 15 000 habitants", `1` = "de 15 000 à 25 000 habitants",
  `2` = "de 25 000 à 50 000 habitants", `3` = "de 50 000 à 100 000 habitants",
  `4` = "de 100 000 à 300 000 habitants", `5` = "de 300 000 habitants et plus"
)
NATURES_GFP <- c(
  CA = "communautés d'agglomération", CC = "communautés de communes",
  CU = "communautés urbaines", EPT = "établissements publics territoriaux",
  M = "métropoles"
)

# Agrégats OFGL ↔ indicateurs de la vue d'ensemble (R/vue_ensemble.R)
AGREGATS_STRATE <- c(
  rrf = "Recettes de fonctionnement",
  drf = "Dépenses de fonctionnement",
  epargne_brute = "Epargne brute",
  epargne_gestion = "Epargne de gestion",
  personnel = "Frais de personnel",
  dgf = "Dotation globale de fonctionnement",
  interets = "Charges financières",
  emprunts = "Emprunts hors GAD",
  impots_taxes = "Impôts et taxes",
  depenses_equipement = "Dépenses d'équipement",
  subventions_equipement = "Subventions d'équipement versées",
  encours_dette = "Encours de dette",
  capital_rembourse = "Remboursements d'emprunts hors GAD",
  recettes_investissement = "Recettes d'investissement hors emprunts",
  fctva = "FCTVA",
  dotations_investissement = "Autres dotations et subventions"
)

ofgl_filtre_exercice <- function(exercice) {
  sprintf("exer=date'%d-01-01' and type_de_budget='Budget principal'", exercice)
}

#' Strate d'une collectivité pour un exercice, selon l'OFGL
#'
#' @return list(valeurs = champs de strate nommés, libelle = « communes de
#'   … »), ou NULL si la collectivité est absente de l'OFGL cette année-là
strate_ofgl <- function(siren, famille, exercice) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def)) return(NULL)
  if (length(def$champs) == 0) return(strate_depuis_valeurs(famille, character()))
  lignes <- profil_comparaison(siren, famille)
  lignes <- lignes[lignes$exercice == exercice, ]
  if (nrow(lignes) == 0) return(NULL)
  strate_depuis_valeurs(famille, vapply(def$champs, function(champ) lignes[[champ]][1], ""))
}

#' Strate (valeurs des champs et libellé) à partir des champs OFGL lus
#' @keywords internal
strate_depuis_valeurs <- function(famille, valeurs) {
  libelle_categorie <- c(departements = "départements", regions = "régions")
  if (length(valeurs) == 0) {
    return(list(valeurs = character(), libelle = paste("des", libelle_categorie[[famille]])))
  }
  libelle <- if (famille == "communes") {
    paste("des communes", TRANCHES_COMMUNES[[valeurs[["tranche_population"]]]])
  } else {
    nature <- NATURES_GFP[valeurs[["nat_juridique"]]]
    if (is.na(nature)) {
      # Métropole de Lyon, Métropole du Grand Paris : seules de leur nature
      valeurs <- valeurs["gfp_tranche_population"]
      nature <- "intercommunalités"
    }
    paste("des", nature, TRANCHES_GFP[[valeurs[["gfp_tranche_population"]]]])
  }
  list(valeurs = valeurs, libelle = libelle)
}

fichier_cache_strate <- function(famille, strate, exercice, dossier_cache) {
  # v3 : tous les agrégats OFGL, recettes d'investissement comprises (des
  # copies v2 ne les avaient pas)
  cle <- paste(c(famille, exercice, strate$valeurs), collapse = "_")
  file.path(dossier_cache, paste0("strate_v3_", cle, ".rds"))
}

#' Requête OFGL des moyennes d'une strate pour un exercice
#' @return list(url, serveur) : serveur = TRUE si l'agrégation est faite par l'API
#' @keywords internal
requete_moyennes_strate <- function(famille, strate, exercice) {
  def <- STRATES_OFGL[[famille]]
  conditions <- c(
    ofgl_filtre_exercice(exercice),
    sprintf("agregat in (%s)", paste(sprintf("\"%s\"", agregats_strate()), collapse = ",")),
    if (length(strate$valeurs) > 0) sprintf("%s='%s'", names(strate$valeurs), strate$valeurs)
  )
  where <- paste(conditions, collapse = " and ")
  if (length(def$champs) > 0) {
    # Agrégation côté serveur (des milliers de communes par strate)
    list(serveur = TRUE, url = ods_url_csv(PORTAIL_OFGL, def$jeu, where = where, group_by = "agregat",
                                           select = "agregat,sum(montant) as montant,sum(ptot) as ptot,count(*) as n"))
  } else {
    # Départements, régions : population stockée en texte, somme côté R
    list(serveur = FALSE, url = ods_url_csv(PORTAIL_OFGL, def$jeu, where = where, select = "agregat,montant,ptot"))
  }
}

#' Moyennes par habitant à partir de la réponse OFGL ; NULL sans données
#' @keywords internal
calculer_moyennes_strate <- function(reponse, serveur) {
  if (is.null(reponse) || nrow(reponse) == 0) return(NULL)
  somme <- if (serveur) reponse else {
    reponse$montant <- as.numeric(reponse$montant)
    reponse$ptot <- as.numeric(reponse$ptot)
    do.call(rbind, lapply(split(reponse, reponse$agregat), function(x) {
      data.frame(agregat = x$agregat[1], montant = sum(x$montant), ptot = sum(x$ptot), n = nrow(x))
    }))
  }
  par_hab <- as.numeric(somme$montant) / as.numeric(somme$ptot)
  ids <- names(agregats_strate())
  names(par_hab) <- ids[match(somme$agregat, agregats_strate())]
  list(par_habitant = stats::setNames(par_hab[ids], ids), nombre = max(as.integer(somme$n)))
}

#' Agrégats demandés pour les moyennes de strate : les treize historiques
#' et tous ceux repris de l'OFGL (R/agregats_ofgl.R), nommés par identifiant
#' @keywords internal
agregats_strate <- function() {
  c(AGREGATS_STRATE, stats::setNames(AGREGATS_OFGL_SEULS$agregat, AGREGATS_OFGL_SEULS$id))
}

#' Moyennes par habitant de la strate, pour un exercice
#'
#' @param strate résultat de strate_ofgl()
#' @return list(par_habitant = valeurs nommées comme AGREGATS_STRATE,
#'   nombre = nombre de collectivités), ou NULL sans données
moyennes_strate_ofgl <- function(famille, strate, exercice,
                                 dossier_cache = file.path("cache", "ofgl")) {
  fichier <- fichier_cache_strate(famille, strate, exercice, dossier_cache)
  if (file.exists(fichier)) return(readRDS(fichier))
  r <- requete_moyennes_strate(famille, strate, exercice)
  resultat <- calculer_moyennes_strate(ods_csv_simultanes(r$url)[[1]], r$serveur)
  if (is.null(resultat)) return(NULL)
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(resultat, fichier)
  resultat
}

#' Moyennes de strate sur plusieurs exercices (téléchargements simultanés)
#'
#' La strate est celle de la collectivité chaque année (une commune peut
#' changer de tranche de population).
#' @return data.frame : exercice, libelle, nombre, puis les indicateurs de
#'   indicateurs_strate() (montants par habitant, taux) ; 0 ligne sans données
series_strate_ofgl <- function(siren, famille, exercices,
                               dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  exercices <- sort(intersect(exercices, ANNEES_OFGL[[famille]]))
  if (is.null(def) || length(exercices) == 0) return(NULL)

  # Strate de la collectivité, chaque année (profil OFGL, gardé en cache)
  strates <- if (length(def$champs) == 0) {
    stats::setNames(lapply(exercices, function(an) strate_depuis_valeurs(famille, character())), exercices)
  } else {
    lignes <- profil_comparaison(siren, famille, dossier_cache)
    stats::setNames(lapply(exercices, function(an) {
      x <- lignes[lignes$exercice == an, ]
      if (nrow(x) == 0) NULL else strate_depuis_valeurs(famille, vapply(def$champs, function(ch) x[[ch]][1], ""))
    }), exercices)
  }
  strates <- strates[!vapply(strates, is.null, TRUE)]
  if (length(strates) == 0) return(NULL)

  # Moyennes : cache, sinon téléchargements simultanés
  ans <- as.integer(names(strates))
  fichiers <- mapply(function(an, st) fichier_cache_strate(famille, st, an, dossier_cache), ans, strates)
  moyennes <- lapply(fichiers, function(f) if (file.exists(f)) readRDS(f))
  manquants <- which(vapply(moyennes, is.null, TRUE))
  if (length(manquants) > 0) {
    requetes <- lapply(manquants, function(i) requete_moyennes_strate(famille, strates[[i]], ans[i]))
    reponses <- ods_csv_simultanes(vapply(requetes, `[[`, "", "url"))
    for (k in seq_along(manquants)) {
      i <- manquants[k]
      moyennes[[i]] <- calculer_moyennes_strate(reponses[[k]], requetes[[k]]$serveur)
      if (!is.null(moyennes[[i]])) {
        dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
        saveRDS(moyennes[[i]], fichiers[i])
      }
    }
  }
  lignes <- lapply(seq_along(ans), function(i) {
    if (is.null(moyennes[[i]])) return(NULL)
    ind <- indicateurs_strate(moyennes[[i]])
    data.frame(exercice = ans[i], libelle = strates[[i]]$libelle, nombre = moyennes[[i]]$nombre,
               as.data.frame(ind[!vapply(ind, is.null, TRUE)]), stringsAsFactors = FALSE)
  })
  do.call(rbind, lignes)
}

#' Indicateurs moyens de la strate, au format de indicateurs_vue_ensemble()
#'
#' Montants par habitant (population = 1) : ratios_reglementaires() s'y
#' applique tel quel.
indicateurs_strate <- function(moyennes) {
  m <- as.list(moyennes$par_habitant)
  m$investissement <- m$depenses_equipement + m$subventions_equipement
  m$taux_epargne <- 100 * m$epargne_brute / m$rrf
  m$taux_epargne_gestion <- if (is.null(m$epargne_gestion)) NA_real_ else 100 * m$epargne_gestion / m$rrf
  m$capacite_desendettement <- if (m$epargne_brute > 0) m$encours_dette / m$epargne_brute else NA_real_
  if (!is.null(m$emprunts)) m$flux_net_dette <- m$emprunts - m$capital_rembourse
  if (!is.null(m$interets)) m$annuite <- m$capital_rembourse + m$interets
  m
}

# Exercices publiés dans les bases consolidées OFGL
ANNEES_OFGL <- list(communes = 2018:2025, gfp = 2018:2025,
                    departements = 2012:2025, regions = 2012:2025)

#' Indicateurs d'une collectivité tirés des agrégats OFGL (budget principal)
#'
#' Complète l'historique de la balance DGFiP : mêmes définitions (OFGL),
#' mêmes colonnes que indicateurs_vue_ensemble(). Tirés des montants publiés,
#' gardés en cache (agregats_publies_ofgl()).
#' @return data.frame, avec source = "OFGL" ; 0 ligne sans données
indicateurs_ofgl <- function(siren, famille, exercices, dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  exercices <- intersect(exercices, ANNEES_OFGL[[famille]])
  if (is.null(def) || length(exercices) == 0) return(NULL)
  lignes <- agregats_publies_ofgl(siren, list(base = famille), dossier_cache)
  lignes <- lignes[lignes$exercice %in% exercices & lignes$agregat %in% AGREGATS_STRATE, ]
  if (nrow(lignes) == 0) return(NULL)
  lignes$indicateur <- names(AGREGATS_STRATE)[match(lignes$agregat, AGREGATS_STRATE)]
  ex <- sort(unique(lignes$exercice))
  valeur <- function(ind) {
    x <- lignes[lignes$indicateur == ind, ]
    round(as.numeric(x$montant)[match(ex, x$exercice)], 2)
  }
  res <- data.frame(exercice = ex)
  for (ind in names(AGREGATS_STRATE)) res[[ind]] <- valeur(ind)
  res$taux_epargne <- ifelse(res$rrf > 0, round(100 * res$epargne_brute / res$rrf, 1), NA_real_)
  res$taux_epargne_gestion <- ifelse(res$rrf > 0, round(100 * res$epargne_gestion / res$rrf, 1), NA_real_)
  res$investissement <- round(res$depenses_equipement + res$subventions_equipement, 2)
  res$flux_net_dette <- round(res$emprunts - res$capital_rembourse, 2)
  # Non détaillés dans les agrégats OFGL
  res$resultat_financier <- NA_real_
  res$resultat_exceptionnel <- NA_real_
  res$annuite <- round(res$capital_rembourse + res$interets, 2)
  res$capacite_desendettement <- ifelse(res$epargne_brute > 0,
                                        round(res$encours_dette / res$epargne_brute, 2), NA_real_)
  res$source <- "OFGL"
  res
}

#' Mention de la strate de comparaison pour l'en-tête gris des rubriques,
#' compacte : « · comparée aux communes de même taille (> 100 000 hab.,
#' 42 communes) », ou « · comparée aux 101 départements »
#'
#' @param strates moyennes de strate (series_strate_ofgl()) ; la dernière
#'   année disponible est retenue, la composition pouvant changer
#' @return texte, vide sans strate
mention_strate <- function(strates) {
  if (is.null(strates) || nrow(strates) == 0) return("")
  derniere <- strates[which.max(strates$exercice), ]
  libelle <- sub("^des ", "", derniere$libelle)
  nombre <- if ("nombre" %in% names(derniere)) derniere$nombre else NA
  effectif <- function(nature) if (is.na(nombre)) nature else paste(format_nombre(nombre), nature)
  # « communes de 100 000 habitants et plus » → nature + tranche abrégée
  motif <- "^(.+?) de ((moins de )?[0-9][0-9 ]*( à [0-9][0-9 ]*)? habitants( et plus)?)$"
  if (!grepl(motif, libelle)) return(sprintf(" · comparée aux %s", effectif(libelle)))
  nature <- sub(motif, "\\1", libelle)
  tranche <- sub(motif, "\\2", libelle)
  tranche <- sub("^moins de (.+) habitants$", "< \\1 hab.", tranche)
  tranche <- sub("^(.+) habitants et plus$", "> \\1 hab.", tranche)
  tranche <- sub(" habitants$", " hab.", tranche)
  sprintf(" · comparée aux %s de même taille (%s)", nature,
          if (is.na(nombre)) tranche else paste0(tranche, ", ", effectif(nature)))
}

#' Groupe de comparaison en langage courant : « des communes de même
#' taille », « des métropoles de même taille », « des départements »…
#'
#' @param libelle libellé(s) de strate (series_strate_ofgl()$libelle) ; le
#'   dernier est retenu. À défaut : « des collectivités de même taille ».
groupe_meme_taille <- function(libelle) {
  libelle <- libelle[!is.na(libelle)]
  if (length(libelle) == 0) return("des collectivités de même taille")
  sub(" de (moins de )?[0-9][0-9 ]*( à [0-9][0-9 ]*)? habitants( et plus)?$", " de même taille",
      libelle[length(libelle)])
}

#' « Moyenne des communes de même taille » (ou « moyenne … », minuscule)
#' @param st moyennes de strate (data.frame avec une colonne libelle) ou NULL
moyenne_groupe <- function(st, majuscule = TRUE) {
  paste(if (majuscule) "Moyenne" else "moyenne", groupe_meme_taille(st$libelle))
}

#' Nom court du groupe, pour les bulles : « Communes de même taille »
nom_groupe <- function(st) {
  g <- sub("^des ", "", groupe_meme_taille(st$libelle))
  paste0(toupper(substr(g, 1, 1)), substr(g, 2, nchar(g)))
}
