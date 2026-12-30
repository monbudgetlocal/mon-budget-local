# Graphique de la rubrique « Explorer les comptes » : jusqu'à deux
# variables, chacune en barres ou en courbe, avec sa moyenne de strate.
# Une échelle par unité (à gauche, puis à droite) ; quand il y en a deux,
# elles partagent les lignes de grille et le zéro.

#' Graduations communes à une ou deux échelles
#'
#' @param etendues liste de c(bas, haut) par échelle
#' @return liste de vecteurs de graduations, de même longueur, zéro aligné
#' @keywords internal
graduations_alignees <- function(etendues, k = 5) {
  etendues <- lapply(etendues, function(e) {
    e <- c(min(e[1], 0), max(e[2], 0)) * 1.05
    if (e[2] - e[1] <= 0) c(0, 1) else e
  })
  pas <- vapply(etendues, function(e) pas_rond(e[2] - e[1], k), 0)
  n_haut <- max(mapply(function(e, p) ceiling(round(e[2] / p, 6)), etendues, pas))
  n_bas <- max(mapply(function(e, p) ceiling(round(-e[1] / p, 6)), etendues, pas))
  lapply(etendues, function(e) {
    p <- max(if (e[2] > 0 && n_haut > 0) pas_rond(e[2], n_haut) else 0,
             if (e[1] < 0 && n_bas > 0) pas_rond(-e[1], n_bas) else 0)
    if (p == 0) p <- 1
    seq(-n_bas, n_haut) * p
  })
}

#' Libellé d'une graduation selon l'unité de l'échelle
#' @keywords internal
libelle_graduation <- function(g, unite, unite_montant) {
  switch(unite,
         "€" = axe_montant(g, unite_montant),
         "€/hab" = paste0(format_nombre(g, 0), " €"),
         "%" = paste0(format_nombre(g, if (g %% 1 != 0) 1 else 0), " %"),
         "ans" = paste0(format_nombre(g, if (g %% 1 != 0) 1 else 0), " ans"),
         "jours" = paste0(format_nombre(g, 0), " j"),
         format_nombre(g, if (g %% 1 != 0) 1 else 0))
}

#' Graphique à une ou deux variables
#'
#' @param exercices années, dans l'ordre
#' @param series liste de list(nom, valeurs, forme = "barres" | "courbe",
#'   echelle = 1 | 2, couleur, tirets, figure = "rond" | "carre", detail,
#'   classe = classe CSS du groupe de la série, pour la masquer, etiquettes
#'   = textes courts à écrire au-dessus des barres ou des points (facultatif),
#'   couleur_texte = couleur de ces étiquettes)
#' @param echelles liste de list(unite, unite_montant, couleur) ; la
#'   première à gauche, la seconde à droite
#' @param reperes années électorales (vecteur nommé année = libellé)
#' @param estimees années estimées (fonctions converties en M57) : fond grisé
#' @param largeur,hauteur dimensions du dessin (proportions du graphique)
#' @param empilees TRUE : barres empilées (une colonne par année, chaque série
#'   posée sur la précédente ; valeurs positives)
graphique_explorer <- function(exercices, series, echelles, titre = "", reperes = NULL, estimees = NULL,
                               largeur = 760, hauteur = 300, empilees = FALSE) {
  dims <- dimensions_dessin(largeur, hauteur); l <- dims[1]; h <- dims[2]
  n <- length(exercices)
  # Barres empilées : l'échelle doit contenir le total de chaque colonne
  totaux <- if (empilees) Reduce(`+`, lapply(Filter(function(s) s$forme == "barres", series),
                                             function(s) ifelse(is.finite(s$valeurs), s$valeurs, 0)))
  etendues <- lapply(seq_along(echelles), function(k) {
    v <- unlist(lapply(Filter(function(s) s$echelle == k, series), `[[`, "valeurs"))
    if (empilees && k == 1) v <- c(v, totaux)
    v <- v[is.finite(v)]
    if (length(v) == 0) c(0, 1) else range(v)
  })
  graduations <- graduations_alignees(etendues)
  libelles <- lapply(seq_along(echelles), function(k) {
    vapply(graduations[[k]], libelle_graduation, "", unite = echelles[[k]]$unite,
           unite_montant = echelles[[k]]$unite_montant %||% "M€")
  })
  avec_etiquettes <- any(vapply(series, function(s) !is.null(s$etiquettes), TRUE))
  marge <- c(haut = if (avec_etiquettes) 24 else 16, bas = 30, gauche = 16 + 7 * max(nchar(libelles[[1]])),
             droite = if (length(echelles) > 1) 16 + 7 * max(nchar(libelles[[2]])) else 16)
  largeur_groupe <- (l - marge[["gauche"]] - marge[["droite"]]) / n
  cx <- function(i) marge[["gauche"]] + (i - 0.5) * largeur_groupe
  y <- function(v, k) {
    g <- graduations[[k]]
    marge[["haut"]] + (max(g) - v) / (max(g) - min(g)) * (h - marge[["haut"]] - marge[["bas"]])
  }
  f <- function(x) sprintf("%.1f", x)

  grille <- lapply(seq_along(graduations[[1]]), function(j) {
    g <- graduations[[1]][j]
    shiny::tags$line(x1 = f(marge[["gauche"]]), x2 = f(l - marge[["droite"]]), y1 = f(y(g, 1)), y2 = f(y(g, 1)),
                     class = if (g == 0) "gt-zero" else "gt-grille")
  })
  axes <- lapply(seq_along(echelles), function(k) {
    gauche <- k == 1
    lapply(seq_along(graduations[[k]]), function(j) {
      shiny::tags$text(x = f(if (gauche) marge[["gauche"]] - 8 else l - marge[["droite"]] + 8),
                       y = f(y(graduations[[k]][j], k) + 4), class = "gt-axe",
                       `text-anchor` = if (gauche) "end" else "start",
                       style = if (length(echelles) > 1) sprintf("fill:%s", echelles[[k]]$couleur),
                       libelles[[k]][j])
    })
  })
  annees <- annees_axe(exercices, cx, h - 8)

  barres <- Filter(function(s) s$forme == "barres", series)
  largeur_barre <- if (empilees) min(26, largeur_groupe * 0.62) else min(16, largeur_groupe * 0.8 / max(length(barres), 1) - 2)
  decalage_barre <- function(j) if (empilees) 0 else (j - (length(barres) + 1) / 2) * (largeur_barre + 2)
  # Base de chaque barre : zéro, ou le haut des séries déjà empilées
  base_barre <- function(j) {
    if (!empilees || j == 1) return(rep(0, n))
    Reduce(`+`, lapply(barres[seq_len(j - 1)], function(b) ifelse(is.finite(b$valeurs), b$valeurs, 0)))
  }
  rects <- lapply(seq_along(barres), function(j) {
    s <- barres[[j]]
    decalage <- decalage_barre(j)
    base <- base_barre(j)
    shiny::tags$g(class = s$classe, lapply(seq_len(n), function(i) {
      v <- s$valeurs[i]
      if (!is.finite(v)) return(NULL)
      y0 <- y(base[i], s$echelle); yv <- y(base[i] + v, s$echelle)
      # Barre empilée : hauteur des séries posées dessous (--descente), pour
      # la faire redescendre à zéro quand on les masque (feuille de style)
      descente <- if (empilees && j > 1) sprintf("--descente:%spx", f(y(0, s$echelle) - y0))
      shiny::tags$rect(x = f(cx(i) + decalage - largeur_barre / 2), y = f(min(y0, yv)), width = f(largeur_barre),
                       height = f(max(abs(y0 - yv), 0.5)), rx = "2", fill = s$couleur, class = "gt-barre",
                       style = descente, `data-info` = s$detail[i])
    }))
  })
  courbes <- lapply(Filter(function(s) s$forme == "courbe", series), function(s) {
    ok <- which(is.finite(s$valeurs))
    shiny::tags$g(
      class = s$classe,
      shiny::tags$polyline(points = paste(sprintf("%s,%s", f(cx(ok)), f(y(s$valeurs[ok], s$echelle))), collapse = " "),
                           fill = "none", stroke = s$couleur, `stroke-width` = "2.4", `stroke-linejoin` = "round",
                           `stroke-linecap` = "round", `stroke-dasharray` = if (isTRUE(s$tirets)) "6 5"),
      lapply(ok, function(i) {
        yi <- y(s$valeurs[i], s$echelle)
        if (identical(s$figure, "carre")) {
          shiny::tags$rect(x = f(cx(i) - 4), y = f(yi - 4), width = "8", height = "8", fill = "#fff", stroke = s$couleur,
                           `stroke-width` = "2.2", class = "gt-point gt-point--carre", `data-info` = s$detail[i])
        } else {
          shiny::tags$circle(cx = f(cx(i)), cy = f(yi), r = "4.2", fill = "#fff", stroke = s$couleur,
                             `stroke-width` = "2.2", class = "gt-point", `data-info` = s$detail[i])
        }
      })
    )
  })
  shiny::tags$svg(
    class = "gt gt-explorer", viewBox = sprintf("0 0 %d %d", l, h), role = "img", `aria-label` = titre,
    preserveAspectRatio = "xMidYMid meet",
    `data-donnees` = donnees_graphique(exercices, series,
                                       vapply(series, function(s) echelles[[s$echelle]]$unite %||% "", "")),
    zone_estimee(estimees, exercices, cx, marge, l, h), grille, annees, axes, rects,
    reperes_annees(reperes, exercices, cx, marge[["haut"]], h - marge[["bas"]]),
    courbes,
    if (avec_etiquettes) {
      # Ancre de chaque étiquette : haut de la barre (ou zéro si négative), point de la courbe
      ancres <- lapply(seq_along(series), function(k) {
        s <- series[[k]]
        if (is.null(s$etiquettes)) return(NULL)
        j <- match(TRUE, vapply(barres, function(b) identical(b, s), TRUE))
        x <- if (s$forme == "barres") cx(seq_len(n)) + decalage_barre(j) else cx(seq_len(n))
        yv <- y(s$valeurs, s$echelle)
        haut <- if (s$forme == "barres") pmin(yv, y(0, s$echelle)) - 3 else yv - 7
        data.frame(i = seq_len(n), x = x, y = haut, texte = s$etiquettes, couleur = s$couleur_texte %||% s$couleur,
                   stringsAsFactors = FALSE)[is.finite(s$valeurs), ]
      })
      points <- do.call(rbind, lapply(Filter(function(s) s$forme == "courbe", series), function(s) {
        ok <- which(is.finite(s$valeurs))
        data.frame(i = ok, y = y(s$valeurs[ok], s$echelle))
      }))
      etiquettes_valeurs(do.call(rbind, ancres), n, largeur_groupe, haut_min = 11, obstacles = points)
    }
  )
}

#' Étiquettes de valeurs sans chevauchement
#'
#' Horizontalement, toutes les années sont étiquetées : police réduite, puis
#' quinconce si les étiquettes se touchent (disposition_valeurs()). Verticalement, pour chaque année, les étiquettes sont
#' placées de bas en haut : une étiquette qui touche un point de courbe ou
#' une étiquette déjà placée remonte juste au-dessus.
#' @param ancres data.frame i, x, y (position souhaitée, ligne de base du
#'   texte), texte, couleur
#' @param obstacles data.frame i, y : centres des points de courbe à éviter
#' @keywords internal
etiquettes_valeurs <- function(ancres, n, largeur_groupe, haut_min, obstacles = NULL) {
  if (is.null(ancres) || nrow(ancres) == 0) return(NULL)
  dessus <- 11; dessous <- 3      # boîte d'une étiquette autour de sa ligne de base
  rayon <- 6                      # demi-hauteur d'un point de courbe
  # Toutes les années : police réduite, puis quinconce si elles se touchent
  d <- disposition_valeurs(ancres$texte, largeur_groupe)
  if (d$quinconce) ancres$y <- ancres$y - ifelse((n - ancres$i) %% 2 == 1, d$taille + 2, 0)
  dessus <- dessus * d$taille / 10.5
  ancres <- do.call(rbind, lapply(split(ancres, ancres$i), function(a) {
    pts <- if (!is.null(obstacles)) obstacles$y[obstacles$i == a$i[1]] else numeric()
    occupe <- data.frame(haut = pts - rayon, bas = pts + rayon)
    a <- a[order(-a$y), ]
    for (k in seq_len(nrow(a))) {
      yb <- a$y[k]
      repeat {
        touche <- occupe$haut < yb + dessous & occupe$bas > yb - dessus
        if (!any(touche)) break
        yb <- min(occupe$haut[touche]) - dessous - 1
      }
      a$y[k] <- max(yb, haut_min)
      occupe <- rbind(occupe, data.frame(haut = a$y[k] - dessus, bas = a$y[k] + dessous))
    }
    a
  }))
  shiny::tags$g(
    class = "gt-etiquettes", style = if (d$taille < 10.5) sprintf("font-size:%spx", d$taille),
    lapply(seq_len(nrow(ancres)), function(k) {
      shiny::tags$text(x = sprintf("%.1f", ancres$x[k]), y = sprintf("%.1f", ancres$y[k]), class = "gt-etiquette",
                       `text-anchor` = "middle", fill = ancres$couleur[k], ancres$texte[k])
    })
  )
}
