# Scène de la rubrique « Recettes & dépenses » : à partir de l'arbre du
# budget et de l'état de navigation, calcule les cadres et tuiles à
# afficher (positions en % de leur conteneur). Fonctions pures, sans Shiny.
#
# État de navigation : list(section, sens, chemin)
#   section NULL, sens NULL  : vue d'ensemble, fonctionnement | investissement,
#                              chacun coupé en recettes | dépenses
#   section NULL, sens fixé  : les deux sections pour ce sens, en mondrian
#   section fixée, sens NULL : recettes | dépenses de la section, en mondrian
#   section et sens fixés    : mondrian du nœud désigné par chemin (n1, n2…)
#
# Cible d'un clic : chaîne « section|sens|id1/id2 » (champs vides permis).

ETAT_BUDGET_INITIAL <- list(section = NULL, sens = NULL, chemin = character())

# Mode citoyen : jusqu'à trois niveaux d'agrégats OFGL sous recettes /
# dépenses (voir R/budget_arbre.R) ; pas de compte. Le détail au compte est
# réservé au mode pro.
PROFONDEUR_CITOYEN <- 3

# Agrégats de niveau 1 (par nature) qui renvoient vers une rubrique dédiée
RUBRIQUES_LIEES <- list(
  list(section = "fonctionnement", sens = "recettes", poste = "impots", rubrique = "impots_locaux",
       titre = "Impôts locaux", detail = "impots_locaux",
       bulle = "Voir les taux, bases et produits des impôts dans la rubrique Impôts locaux →"),
  list(section = "fonctionnement", sens = "depenses", poste = "interets", rubrique = "dette",
       titre = "Dette",
       bulle = "Voir l'encours, les remboursements et la capacité de désendettement dans la rubrique Dette →"),
  list(section = "investissement", sens = "depenses", poste = "dette", rubrique = "dette",
       titre = "Dette",
       bulle = "Voir l'encours, les remboursements et la capacité de désendettement dans la rubrique Dette →"),
  list(section = "investissement", sens = "recettes", poste = "emprunts", rubrique = "dette",
       titre = "Dette",
       bulle = "Voir l'encours, les nouveaux emprunts et la capacité de désendettement dans la rubrique Dette →")
)

#' Rubrique liée à un agrégat (impôts, dette…), ou NULL
#' @param poste identifiant de l'agrégat de niveau 1 (axe nature)
#' @param id identifiant du nœud lui-même, sous le niveau 1 : le renvoi n'y
#'   figure que pour le sous-agrégat qui relève de la rubrique (« detail » :
#'   les impôts locaux, pas la TVA ni les droits de mutation)
rubrique_liee <- function(section, sens, poste, id = poste) {
  if (is.null(section) || is.null(sens) || length(poste) == 0 || is.na(poste)) return(NULL)
  for (r in RUBRIQUES_LIEES) {
    if (r$section == section && r$sens == sens && r$poste == poste) {
      if (!identical(id, poste) && !isTRUE(id %in% r$detail)) return(NULL)
      return(r)
    }
  }
  NULL
}

# Lisibilité : une tuile occupe au moins 1,5 % de son conteneur, une bande
# (section, recettes / dépenses) au moins 6 %. Les très petits postes sont
# donc agrandis à l'écran ; leur montant réel reste affiché et dans la bulle.
PLANCHER_TUILE <- 0.015
PLANCHER_BANDE <- 0.06

#' Aires d'affichage : montants relevés au plancher, puis recalés pour que
#' les autres gardent leurs proportions relatives
#' @param plancher part minimale de chaque élément dans le total affiché
aires_lisibles <- function(valeurs, plancher) {
  if (length(valeurs) <= 1 || sum(valeurs) <= 0) return(valeurs)
  part <- valeurs / sum(valeurs)
  petits <- part < plancher
  if (!any(petits) || sum(petits) * plancher >= 1) return(valeurs)
  # Les petits reçoivent exactement le plancher ; les autres se partagent le reste
  reste <- 1 - sum(petits) * plancher
  ifelse(petits, plancher, part / sum(part[!petits]) * reste)
}

COULEURS_SENS <- c(recettes = "#5a6e3a", depenses = "#b5542d")
ENCRE <- "#2b2420"

#' Chaîne de cible d'un état
cible_budget <- function(section = NULL, sens = NULL, chemin = character()) {
  paste(section %||% "", sens %||% "", paste(chemin, collapse = "/"), sep = "|")
}

#' État désigné par une chaîne de cible (NULL si mal formée)
lire_cible_budget <- function(cible) {
  morceaux <- strsplit(paste0(cible, "|"), "|", fixed = TRUE)[[1]]
  if (length(morceaux) < 2) return(NULL)
  section <- if (nzchar(morceaux[1])) morceaux[1]
  sens <- if (nzchar(morceaux[2])) morceaux[2]
  chemin <- if (length(morceaux) >= 3 && nzchar(morceaux[3])) strsplit(morceaux[3], "/", fixed = TRUE)[[1]] else character()
  if (!is.null(section) && !section %in% names(SECTIONS_BUDGET)) return(NULL)
  if (!is.null(sens) && !sens %in% names(SENS_BUDGET)) return(NULL)
  if (length(chemin) > 0 && (is.null(section) || is.null(sens))) return(NULL)
  list(section = section, sens = sens, chemin = chemin)
}

#' Teinte : mélange de la couleur de base et du blanc (f = part de la base)
teinte <- function(base, f) {
  rgb <- grDevices::col2rgb(base)[, 1]
  m <- round(rgb * f + 255 * (1 - f))
  grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
}

#' Fond et couleur de texte d'une tuile selon son sens et son rang
couleurs_tuile <- function(sens, rang, nombre) {
  f <- if (nombre <= 1) 0.85 else 0.88 - 0.5 * (rang - 1) / (nombre - 1)
  list(fond = teinte(COULEURS_SENS[[sens]], f), texte = if (f >= 0.6) "#ffffff" else ENCRE)
}

# Aperçu du niveau suivant, en filigrane dans les tuiles cliquables : au plus
# APERCU_MAX blocs (les plus petits regroupés), pour deviner la composition
# sans charger la scène
APERCU_MAX <- 7
PLANCHER_APERCU <- 0.04

# Libellé d'un bloc de l'aperçu affiché s'il mesure au moins cette part de
# la scène (largeur, hauteur)
TAILLE_LIBELLE_APERCU <- c(0.08, 0.07)

#' Aperçu du détail d'un nœud : rectangles (en % de la tuile) du mondrian
#' de ses enfants, ou NULL s'il n'y a rien à deviner
#' @param aspect rapport largeur / hauteur de la tuile
#' @param taille_abs taille de la tuile en fraction de la scène (l, h) :
#'   seuls les blocs assez grands gardent leur libellé
#' @return data.frame : x, y, l, h, libelle (NA si le bloc est trop petit)
apercu_noeud <- function(arbre, section, sens, chemin, aspect, taille_abs = c(1, 1)) {
  e <- enfants_budget(arbre, section, sens, chemin)
  if (nrow(e) < 2 || !is.finite(aspect) || aspect <= 0) return(NULL)
  m <- e$montant
  libelles <- e$libelle
  if (length(m) > APERCU_MAX) {
    m <- c(m[seq_len(APERCU_MAX - 1)], sum(m[APERCU_MAX:length(m)]))
    libelles <- c(libelles[seq_len(APERCU_MAX - 1)], "Autres")
  }
  pos <- mondrian(aires_lisibles(m, PLANCHER_APERCU), 0, 0, aspect, 1)
  res <- data.frame(x = 100 * pos$x / aspect, y = 100 * pos$y, l = 100 * pos$l / aspect, h = 100 * pos$h)
  lisible <- res$l / 100 * taille_abs[1] >= TAILLE_LIBELLE_APERCU[1] &
    res$h / 100 * taille_abs[2] >= TAILLE_LIBELLE_APERCU[2]
  res$libelle <- ifelse(lisible, libelles, NA_character_)
  res
}

# Postes de moins de 3 % de leur ensemble : regroupés en une tuile « Autres »
# (au moins deux), pour des tuiles lisibles ; la bulle les énumère.
SEUIL_REGROUPEMENT <- 0.03

#' Regroupe les petits postes d'un niveau en une tuile « Autres »
#' @param enfants data.frame d'enfants_budget(), trié par montant décroissant
regrouper_petits <- function(enfants, seuil = SEUIL_REGROUPEMENT) {
  total <- sum(enfants$montant)
  if (nrow(enfants) < 3 || total <= 0) return(enfants)
  petits <- enfants$montant / total < seuil
  if (sum(petits) < 2) return(enfants)
  p <- enfants[petits, , drop = FALSE]
  autres <- data.frame(
    id = NA_character_, libelle = sprintf("Autres (%d postes)", nrow(p)), montant = sum(p$montant),
    officiel = paste("Regroupe :", paste(p$libelle, collapse = ", ")), a_enfants = FALSE)
  rbind(enfants[!petits, names(autres), drop = FALSE], autres)
}

#' Tuiles d'un nœud de l'arbre, disposées en mondrian dans un conteneur
#'
#' @param aspect rapport largeur / hauteur du conteneur
#' @param taille_abs taille du conteneur en fraction de la scène (l, h),
#'   pour masquer les libellés des tuiles trop petites
#' @param profondeur nombre de niveaux de détail sous le sens (1 = grands
#'   postes seulement, 3 = jusqu'au compte) ; au-delà, plus de zoom
noeud_en_tuiles <- function(arbre, section, sens, chemin, aspect, taille_abs = c(1, 1),
                            profondeur = 3) {
  enfants <- enfants_budget(arbre, section, sens, chemin)
  if (nrow(enfants) == 0) {
    libelle <- libelle_noeud(arbre, section, sens, chemin)
    montant <- if (length(chemin) == 0) total_budget(arbre, section, sens) else {
      garde <- arbre$section == section & arbre$sens == sens
      for (k in seq_along(chemin)) garde <- garde & !is.na(arbre[[paste0("n", k)]]) & arbre[[paste0("n", k)]] == chemin[k]
      sum(arbre$montant[garde])
    }
    enfants <- data.frame(id = NA_character_, libelle = libelle, montant = montant, a_enfants = FALSE)
  }
  enfants <- regrouper_petits(enfants)
  pos <- mondrian(aires_lisibles(enfants$montant, PLANCHER_TUILE), 0, 0, aspect, 1)
  feuille <- length(chemin) + 1 >= profondeur
  lapply(seq_len(nrow(enfants)), function(i) {
    coul <- couleurs_tuile(sens, i, nrow(enfants))
    l_abs <- pos$l[i] / aspect * taille_abs[1]
    h_abs <- pos$h[i] * taille_abs[2]
    petite <- l_abs < 0.09 || h_abs < 0.1
    cible <- if (!feuille && !is.na(enfants$id[i]) && isTRUE(enfants$a_enfants[i])) {
      cible_budget(section, sens, c(chemin, enfants$id[i]))
    }
    list(
      type = "tuile", section = section, sens = sens,
      libelle = enfants$libelle[i], montant = enfants$montant[i],
      # Référence officielle (nomenclature, code, libellé de l'instruction)
      officiel = if (!is.null(enfants$officiel) && !is.na(enfants$officiel[i])) enfants$officiel[i],
      cible = cible,
      # Filigrane du niveau suivant (tuiles cliquables assez grandes)
      apercu = if (!is.null(cible) && !petite) {
        apercu_noeud(arbre, section, sens, c(chemin, enfants$id[i]), pos$l[i] / pos$h[i], c(l_abs, h_abs))
      },
      x = 100 * pos$x[i] / aspect, y = 100 * pos$y[i], l = 100 * pos$l[i] / aspect, h = 100 * pos$h[i],
      petite = petite, minuscule = l_abs < 0.035 || h_abs < 0.05,
      fond = coul$fond, texte = coul$texte,
      # Pictogramme des agrégats de niveau 1 et des fonctions
      icone = if (length(chemin) == 0) icone_poste(section, sens, enfants$id[i]),
      # Renvoi vers la rubrique dédiée (impôts, dette)
      lien = rubrique_liee(section, sens, if (length(chemin) == 0) enfants$id[i] else chemin[1], enfants$id[i])
    )
  })
}

#' Éléments de la scène pour un état de navigation
#'
#' @param aspect rapport largeur / hauteur de la scène
#' @param profondeur voir noeud_en_tuiles()
#' @param vertical TRUE sur écran étroit (smartphone) : les grands cadres
#'   s'empilent au lieu de se placer côte à côte
#' @return list(elements = cadres et tuiles de premier niveau, vide = TRUE
#'   s'il n'y a rien à montrer)
scene_budget <- function(arbre, etat, aspect = 2.2, profondeur = 3, vertical = FALSE) {
  section <- etat$section
  # Bandes côte à côte, ou empilées sur écran étroit
  bandes_scene <- function(valeurs) {
    b <- bandes(valeurs)
    if (vertical) data.frame(x = 0, y = b$x, l = 1, h = b$l) else b
  }
  sens <- etat$sens
  cadre <- function(titre, sec, sns, cible, pos, enfants) {
    list(type = "cadre", titre = titre, section = sec, sens = sns, cible = cible,
         montant = total_budget(arbre, sec, sns),
         x = 100 * pos$x, y = 100 * pos$y, l = 100 * pos$l, h = 100 * pos$h, enfants = enfants)
  }

  if (is.null(section) && is.null(sens)) {
    # Fonctionnement | investissement, chacun coupé en recettes | dépenses
    totaux <- vapply(names(SECTIONS_BUDGET), function(s) total_budget(arbre, s), 0)
    garde <- totaux > 0
    if (!any(garde)) return(list(elements = list(), vide = TRUE))
    secs <- names(SECTIONS_BUDGET)[garde]
    pos <- bandes_scene(aires_lisibles(totaux[garde], PLANCHER_BANDE))
    elements <- lapply(seq_along(secs), function(i) {
      s <- secs[i]
      montants <- vapply(names(SENS_BUDGET), function(x) total_budget(arbre, s, x), 0)
      sous <- bandes(aires_lisibles(pmax(montants, 0), PLANCHER_BANDE))
      enfants <- lapply(seq_along(montants), function(k) {
        x <- names(SENS_BUDGET)[k]
        coul <- couleurs_tuile(x, 1, 1)
        # Rapport largeur / hauteur de la tuile dans la scène (titre du cadre : 10 %)
        aspect_tuile <- aspect * pos$l[i] * sous$l[k] / (0.9 * pos$h[i])
        list(type = "tuile", section = s, sens = x, libelle = SENS_BUDGET[[x]], montant = montants[k],
             cible = cible_budget(s, x),
             apercu = apercu_noeud(arbre, s, x, character(), aspect_tuile,
                                   c(pos$l[i] * sous$l[k], 0.9 * pos$h[i])), x = 100 * sous$x[k], y = 0, l = 100 * sous$l[k], h = 100,
             petite = FALSE, minuscule = FALSE, fond = coul$fond, texte = coul$texte,
             icone = if (x == "recettes") "arrow-in" else "arrow-out")
      })
      cadre(SECTIONS_BUDGET[[s]], s, NULL, cible_budget(s), pos[i, ], enfants)
    })
    return(list(elements = elements, vide = FALSE))
  }

  if (length(etat$chemin) == 0 && (is.null(section) || is.null(sens))) {
    # Deux cadres côte à côte : les sections (sens fixé) ou les sens (section fixée)
    couples <- if (is.null(section)) {
      lapply(names(SECTIONS_BUDGET), function(s) c(s, sens))
    } else {
      lapply(names(SENS_BUDGET), function(x) c(section, x))
    }
    montants <- vapply(couples, function(cp) total_budget(arbre, cp[1], cp[2]), 0)
    garde <- montants > 0
    if (!any(garde)) return(list(elements = list(), vide = TRUE))
    couples <- couples[garde]
    pos <- bandes_scene(aires_lisibles(montants[garde], PLANCHER_BANDE))
    elements <- lapply(seq_along(couples), function(i) {
      cp <- couples[[i]]
      enfants <- noeud_en_tuiles(arbre, cp[1], cp[2], character(),
                                 aspect = aspect * pos$l[i] / pos$h[i],
                                 taille_abs = c(pos$l[i], 0.9 * pos$h[i]),
                                 profondeur = profondeur)
      cadre(libelle_section_sens(cp[1], cp[2]), cp[1], cp[2], cible_budget(cp[1], cp[2]), pos[i, ], enfants)
    })
    return(list(elements = elements, vide = FALSE))
  }

  # Section et sens fixés : mondrian du nœud, sur toute la scène
  if (total_budget(arbre, section, sens) <= 0) return(list(elements = list(), vide = TRUE))
  list(elements = noeud_en_tuiles(arbre, section, sens, etat$chemin, aspect, profondeur = profondeur),
       vide = FALSE)
}

#' Fil d'Ariane d'un état : list(libelle, cible) du plus large au plus précis
fil_budget <- function(arbre, etat, exercice) {
  fil <- list(list(libelle = paste("Budget", exercice), cible = cible_budget()))
  if (!is.null(etat$section)) {
    fil[[length(fil) + 1]] <- list(libelle = SECTIONS_BUDGET[[etat$section]], cible = cible_budget(etat$section))
  }
  if (!is.null(etat$sens)) {
    fil[[length(fil) + 1]] <- list(
      libelle = if (is.null(etat$section)) SENS_BUDGET[[etat$sens]] else libelle_section_sens(etat$section, etat$sens),
      cible = cible_budget(etat$section, etat$sens)
    )
  }
  for (k in seq_along(etat$chemin)) {
    chemin <- etat$chemin[seq_len(k)]
    fil[[length(fil) + 1]] <- list(libelle = libelle_noeud(arbre, etat$section, etat$sens, chemin),
                                   cible = cible_budget(etat$section, etat$sens, chemin))
  }
  fil
}

#' Montant mis en forme selon l'unité ; « pour1000 » : part de la base
formater_valeur <- function(montant, base, unite) {
  if (identical(unite, "pour1000")) {
    if (is.na(base) || base <= 0) return("–")
    return(paste0(format_nombre(1000 * montant / base), " € sur 1 000 €"))
  }
  if (identical(unite, "€")) return(format_euros(montant))
  format_montant(montant, unite)
}

UNITES_BUDGET <- c(`€` = "Euros", `k€` = "k€", `M€` = "M€", `Mds€` = "Mds€", pour1000 = "Pour 1 000 €")
