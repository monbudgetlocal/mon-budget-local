# Taxe foncière sur les propriétés bâties et TEOM : part payée au titre des
# locaux d'habitation (ménages) et des locaux professionnels (entreprises),
# pour la tuile « Qui paie ses impôts ? ».
#
# Aucune source ouverte ne donne cette part collectivité par collectivité
# (données préparées par data-raw/04_parts_locaux_tf.R). Méthode :
#  - établissements industriels : part exacte de la collectivité, tirée du
#    REI publié par l'OFGL : base exonérée par l'abattement de 50 % (G91_6G
#    commune, G93_6G intercommunalité, égale à la base industrielle restant
#    imposée) / base nette (E11, E31). Variables présentes dans le REI 2024
#    seulement : la part 2024 vaut aussi pour 2025 ;
#  - bureaux, commerces et autres locaux professionnels : estimation, à partir
#    de la part des locaux professionnels dans les bases publiée par la DGCL
#    pour les collectivités de même région et de même taille (Guide
#    statistique de la fiscalité directe locale, 2019-2024), dont on retire
#    la part industrielle moyenne de ces mêmes collectivités ;
#  - locaux d'habitation : le reste (estimation).
# Sans part industrielle exacte (avant 2024), toute la part des locaux
# professionnels est celle de la DGCL. La TEOM, dont les usines sont
# exonérées, ne reçoit que la part des bureaux et commerces.
#
# Usage : la tuile « Qui paie ses impôts ? » n'affiche que la part exacte
# des établissements industriels (estimer = FALSE). L'estimation des bureaux,
# commerces et logements (estimer = TRUE, parts hachurées dans l'anneau) est
# réservée à une future vue du mode pro.

#' Données préparées (data-raw/parts_locaux_tf.rds), en cache
#' @keywords internal
parts_locaux_tf_reference <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      chemin <- file.path("data-raw", "parts_locaux_tf.rds")
      cache <<- if (file.exists(chemin)) readRDS(chemin) else list(parts = NULL, industrie = NULL)
    }
    cache
  }
})

#' Nom de région comparable d'une source à l'autre (« LES-HAUTS-DE-FRANCE »,
#' « Hauts-de-France » → « HAUTSDEFRANCE »)
#' @keywords internal
normaliser_region <- function(x) {
  x <- toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
  x <- gsub("[^A-Z]", "", x)
  sub("^LES", "", x)
}

#' Base de taxe foncière et part industrielle de la collectivité (REI, OFGL)
#'
#' @param col collectivité (siren, famille, code_insee)
#' @return data.frame(exercice, base, industrie) ou NULL (départements,
#'   régions, collectivité absente)
industrie_tf_collectivite <- function(col, dossier_cache = file.path("cache", "ofgl")) {
  where <- if (identical(col$famille, "communes") && !is.null(col$code_insee) && !is.na(col$code_insee)) {
    sprintf("idcom='%s' and var in ('E11','G91_6G')", col$code_insee)
  } else if (identical(col$famille, "gfp")) {
    sprintf("sirepci='%s' and var in ('E31','G93_6G')", col$siren)
  }
  if (is.null(where)) return(NULL)
  fichier <- file.path(dossier_cache, sprintf("rei_industrie_%s.rds", col$siren))
  if (file.exists(fichier)) return(readRDS(fichier))
  if (absence_notee(fichier)) return(NULL)
  lignes <- ods_csv(PORTAIL_OFGL, "rei", select = "annee,var,sum(valeur) as valeur", where = where,
                    group_by = "annee,var")
  if (is.null(lignes) || nrow(lignes) == 0) {
    noter_absence(fichier)
    return(NULL)
  }
  lignes$valeur <- suppressWarnings(as.numeric(lignes$valeur))
  ex <- sort(unique(as.integer(lignes$annee)))
  val <- function(e, motif) sum(lignes$valeur[as.integer(lignes$annee) == e & grepl(motif, lignes$var)], na.rm = TRUE)
  res <- data.frame(exercice = ex,
                    base = vapply(ex, val, 0, motif = "^E[13]1$"),
                    industrie = vapply(ex, val, 0, motif = "^G9[13]_6G$"))
  res <- res[res$base > 0, ]
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Valeur d'un tableau « région × taille », avec repli sur la région entière,
#' puis la France entière
#' @keywords internal
valeur_region_taille <- function(t, colonne, region, population, taille = NULL) {
  if (is.null(t) || nrow(t) == 0) return(NULL)
  t$cle_region <- normaliser_region(t$region)
  # Classe de taille : d'après la population (bornes), ou d'après son libellé
  dans_taille <- function(x) {
    classe <- if (!is.null(taille)) taille
    else if (!is.null(population) && !is.na(population) && "pop_min" %in% names(t)) {
      x$taille[!is.na(x$pop_min) & population >= x$pop_min & population < x$pop_max]
    }
    garde <- x[x$taille %in% c(classe, "Ensemble"), ]
    garde[order(garde$taille == "Ensemble"), ]
  }
  essais <- list(
    list(r = normaliser_region(region), libelle = "même région et même taille"),
    list(r = normaliser_region("France entière"), libelle = "France entière, même taille")
  )
  for (e in essais) {
    x <- t[t$cle_region == e$r, ]
    if (nrow(x) == 0) next
    x <- dans_taille(x)
    if (nrow(x) == 0 || is.na(x[[colonne]][1])) next
    return(list(valeur = x[[colonne]][1], region = x$region[1], taille = x$taille[1]))
  }
  NULL
}

#' Répartition de la taxe foncière d'une collectivité entre types de locaux
#'
#' @param exercice année
#' @param col collectivité (famille, population, region)
#' @param industrie résultat de industrie_tf_collectivite()
#' @param reference données préparées (parts_locaux_tf_reference())
#' @return list(industrie, bureaux, habitation : parts de la base (somme 1) ;
#'   industrie_exacte : TRUE si la part industrielle est celle de la
#'   collectivité ; bureaux_teom : part des bureaux et commerces hors
#'   industrie, pour la TEOM ; source : texte) ou NULL (régions, données
#'   absentes)
repartition_locaux_tf <- function(exercice, col, industrie = NULL, reference = parts_locaux_tf_reference()) {
  niveau <- switch(col$famille %||% "", communes = "communes", gfp = "gfp", departements = "communes", NULL)
  if (is.null(niveau) || is.null(reference$parts)) return(NULL)
  population <- if (identical(col$famille, "departements")) NA else col$population
  parts <- reference$parts
  an_dgcl <- min(max(exercice, min(parts$annee)), max(parts$annee))
  dgcl <- valeur_region_taille(parts[parts$annee == an_dgcl & parts$niveau == niveau, ], "part_entreprises",
                               col$region %||% "", population)
  if (is.null(dgcl)) return(NULL)
  source_dgcl <- sprintf("DGCL, guide statistique %d (%s, %s)", an_dgcl, dgcl$region, tolower(dgcl$taille))
  # Part industrielle : exercice du REI le plus proche, 2024 pour 2025
  annees_ind <- if (!is.null(reference$industrie)) sort(unique(reference$industrie$annee))
  an_ind <- utils::tail(annees_ind[annees_ind <= exercice & annees_ind >= exercice - 1], 1)
  ind_moy <- if (length(an_ind)) {
    valeur_region_taille(reference$industrie[reference$industrie$annee == an_ind &
                                               reference$industrie$niveau == niveau, ],
                         "part_industrie", col$region %||% "", population, taille = dgcl$taille)
  }
  propre <- if (!is.null(industrie) && length(an_ind)) industrie[industrie$exercice == an_ind, ]
  if (!is.null(propre) && nrow(propre) == 1 && propre$base > 0 && !is.null(ind_moy)) {
    part_ind <- min(1, propre$industrie / propre$base)
    hors_ind <- max(0, dgcl$valeur - ind_moy$valeur) / (1 - ind_moy$valeur)
    bureaux <- (1 - part_ind) * hors_ind
    return(list(
      industrie = part_ind, bureaux = bureaux, habitation = 1 - part_ind - bureaux,
      industrie_exacte = TRUE, bureaux_teom = hors_ind,
      source_industrie = paste0("Part exacte de la base de taxe foncière (REI ", an_ind,
                                if (an_ind != exercice) sprintf(", reprise pour %d", exercice),
                                ", établissements industriels bénéficiant de l'abattement de 50 %)."),
      source = paste0("Part exacte des établissements industriels dans la base (REI ", an_ind,
                      if (an_ind != exercice) sprintf(", reprise pour %d", exercice),
                      ", abattement de 50 %). Part des bureaux, commerces et logements estimée d'après ", source_dgcl,
                      ", hors part industrielle moyenne.")
    ))
  }
  list(industrie = 0, bureaux = dgcl$valeur, habitation = 1 - dgcl$valeur, industrie_exacte = FALSE,
       bureaux_teom = dgcl$valeur,
       source = paste0("Part des locaux professionnels dans les bases, estimée d'après ", source_dgcl, "."))
}

#' Lignes de la tuile « Qui paie ses impôts ? » : la taxe foncière bâtie et
#' la TEOM réparties entre entreprises et ménages
#'
#' @param p palmarès d'un exercice (palmares_impots)
#' @param repartition résultat de repartition_locaux_tf(), ou NULL
#' @param estimer FALSE : seule la part exacte des établissements industriels
#'   est isolée de la taxe foncière (le reste demeure « ménages et
#'   entreprises ») ; TRUE : bureaux, commerces et logements estimés
#' @return data.frame(l libellé, b bloc, t type de contribuable, m montant,
#'   e 1 si estimé, s provenance)
lignes_contribuables <- function(p, repartition = NULL, estimer = FALSE) {
  base <- data.frame(l = p$libelle, b = p$bloc, t = contribuable_impot(p$id, p$bloc), m = p$montant,
                     e = 0L, s = "", stringsAsFactors = FALSE)
  if (is.null(repartition)) return(base)
  r <- repartition
  if (!estimer) {
    if (!isTRUE(r$industrie_exacte) || r$industrie <= 0) return(base)
    morceaux <- lapply(seq_len(nrow(p)), function(i) {
      x <- base[i, ]
      if (p$id[i] != "tfpb") return(x)
      d <- data.frame(l = c("Taxe foncière des établissements industriels", "Taxe foncière des autres locaux"),
                      b = x$b, t = c("entreprises", "mixte"), m = x$m * c(r$industrie, 1 - r$industrie),
                      e = 0L, s = r$source_industrie %||% "", stringsAsFactors = FALSE)
      d[abs(d$m) >= 0.5, ]
    })
    res <- do.call(rbind, morceaux)
    rownames(res) <- NULL
    return(res)
  }
  morceaux <- lapply(seq_len(nrow(p)), function(i) {
    x <- base[i, ]
    if (p$id[i] == "tfpb") {
      d <- data.frame(
        l = c("Taxe foncière des établissements industriels", "Taxe foncière des bureaux et commerces",
              "Taxe foncière des logements"),
        b = x$b, t = c("entreprises", "entreprises", "menages"),
        m = x$m * c(r$industrie, r$bureaux, r$habitation),
        e = c(if (r$industrie_exacte) 0L else 1L, 1L, 1L), s = r$source, stringsAsFactors = FALSE)
      return(d[abs(d$m) >= 0.5, ])
    }
    if (p$id[i] == "teom") {
      return(data.frame(
        l = c("Ordures ménagères des bureaux et commerces", "Ordures ménagères des logements"),
        b = x$b, t = c("entreprises", "menages"), m = x$m * c(r$bureaux_teom, 1 - r$bureaux_teom),
        e = 1L, s = paste(r$source, "Les usines étant exonérées de TEOM, seule la part des bureaux et commerces compte."),
        stringsAsFactors = FALSE))
    }
    x
  })
  res <- do.call(rbind, morceaux)
  rownames(res) <- NULL
  res
}
