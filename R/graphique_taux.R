# Graphique d'évolution en SVG (sans bibliothèque) : une ou plusieurs
# séries de taux (%) sur les exercices, avec les zones des seuils d'alerte
# en fond. Chaque point porte une info-bulle (attribut data-info, bulle
# noire de www/recettes_depenses.js).

#' Courbes d'évolution (taux, montants par habitant, années…)
#'
#' @param exercices années (axe horizontal)
#' @param series liste de list(nom, valeurs, couleur, tirets = FALSE,
#'   detail = textes d'info-bulle par exercice, facultatif, classe = classe
#'   CSS du groupe de la série, pour la masquer)
#' @param zones liste de list(de, a, couleur, libelle) : bandes de fond (en %)
#' @param titre texte alternatif (accessibilité)
#' @param suffixe unité des graduations (" %", " ans", " €")
#' @param haut_min valeur minimale du haut de l'axe
#' @param depuis_zero FALSE pour un axe resserré sur les valeurs (ratios
#'   proches de 100 %, par exemple)
#' @param reperes années à signaler (élections…) : voir reperes_annees()
#' @param estimees années dont les valeurs sont estimées (fonctions
#'   converties en M57) : fond grisé et étiquette « Estimation »
#' @param ecart zone colorée entre deux séries : list(series = c(i, j)
#'   (indices, i au-dessus), seuil, couleur, couleur_forte, detail = textes
#'   d'info-bulle par exercice, reference = écarts servant au test du seuil,
#'   facultatif, couleur_negative = couleur quand la série du bas passe
#'   au-dessus, facultatif) ; segment en couleur forte quand l'écart moyen du
#'   segment (ou de reference) dépasse le seuil, en couleur_negative quand il
#'   est négatif
#' @return balise SVG
# Proportions des graphiques des tuiles en pleine largeur (indicateur clé
# d'un chapitre) : plus allongées, pour ne pas doubler la hauteur
DIMENSIONS_GRAPHIQUE_LARGE <- c(largeur = 1100, hauteur = 320)

# Largeur de dessin d'un graphique de tuile : celle de la tuile à l'écran
# (entrée mbl_largeur_tuile, www/mode.js), bornée. Dessiné à sa taille
# d'affichage, le texte garde sa police de 12 unités (environ 12 px) au lieu
# d'être réduit avec le dessin (5 px sur un téléphone, 9 px sur un portable).
LARGEUR_DESSIN_MIN <- 340

#' Largeur des graphiques de tuile chez le visiteur, NULL si inconnue
#'
#' Lue dans le rendu en cours : le graphique est redessiné quand elle change
#' (par paliers de 40 px). NULL hors session (tests, export).
#' @keywords internal
largeur_tuile <- function() {
  d <- shiny::getDefaultReactiveDomain()
  if (is.null(d)) return(NULL)
  racine <- tryCatch(d$rootScope(), error = function(e) d)
  v <- tryCatch(racine$input$mbl_largeur_tuile, error = function(e) NULL)
  if (is.numeric(v) && length(v) == 1 && is.finite(v) && v > 0) v
}

#' Dimensions d'un dessin, ramenées à la largeur des tuiles du visiteur
#'
#' Jamais élargi au-delà de la largeur prévue ; le dessin allongé des tuiles
#' en pleine largeur (option mbl.dessin_large) garde ses dimensions.
#' @return c(l, h) en unités du viewBox
#' @keywords internal
dimensions_dessin <- function(largeur, hauteur) {
  cible <- if (!isTRUE(getOption("mbl.dessin_large"))) largeur_tuile()
  if (is.null(cible) || cible >= largeur) return(c(round(largeur), round(hauteur)))
  l <- max(LARGEUR_DESSIN_MIN, round(cible))
  # Hauteur : un peu moins réduite que la largeur, pour garder de la place
  # aux barres et aux courbes sur un écran étroit
  h <- hauteur * (0.85 + 0.15 * (l - LARGEUR_DESSIN_MIN) / max(1, largeur - LARGEUR_DESSIN_MIN))
  c(l, round(max(220, h)))
}

#' Graphique d'une tuile, en un ou deux formats
#'
#' Tuile en pleine largeur : le dessin allongé (écran large) et le dessin
#' habituel (écran étroit, où le dessin allongé serait illisible) ; la
#' feuille de style n'affiche que celui qui convient.
#' @param dessiner function(largeur, hauteur) renvoyant le graphique
#' @param normal dimensions habituelles du graphique
#' @keywords internal
graphique_deux_formats <- function(dessiner, large = FALSE, normal = c(760, 270)) {
  if (!large) return(dessiner(normal[1], normal[2]))
  shiny::tagList(
    # Dessin allongé : affiché seulement en pleine largeur, jamais resserré
    shiny::div(class = "gf-large", local({
      op <- options(mbl.dessin_large = TRUE)
      on.exit(options(op))
      dessiner(DIMENSIONS_GRAPHIQUE_LARGE[["largeur"]], DIMENSIONS_GRAPHIQUE_LARGE[["hauteur"]])
    })),
    shiny::div(class = "gf-etroit", dessiner(normal[1], normal[2]))
  )
}

#' Données d'un graphique, jointes à son dessin (attribut data-donnees) pour
#' l'export des données de la tuile (www/export_donnees.js)
#'
#' @param exercices années de l'axe
#' @param series liste de séries (nom, valeurs)
#' @param unites unité de chaque série (« € », « % », « ans »…), recyclée
#' @return texte JSON : annees, series (nom, unite, valeurs)
#' @keywords internal
donnees_graphique <- function(exercices, series, unites) {
  unites <- rep_len(unites, length(series))
  as.character(jsonlite::toJSON(list(
    annees = as.integer(exercices),
    series = lapply(seq_along(series), function(i) list(
      nom = series[[i]]$nom %||% "", unite = unites[i], valeurs = round(unname(as.numeric(series[[i]]$valeurs)), 2)))
  ), auto_unbox = TRUE, digits = NA, na = "null"))
}

#' Tableau de données d'une tuile sans graphique en courbes ou en barres
#' (classement, répartition…), joint à la tuile pour l'export des données
#'
#' @param d data.frame dont les noms de colonnes sont les en-têtes exportés
#' @return élément masqué portant l'attribut data-donnees (colonnes, lignes)
#' @keywords internal
donnees_tableau <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(NULL)
  lignes <- lapply(seq_len(nrow(d)), function(i) unname(lapply(d[i, , drop = FALSE], function(v) {
    if (is.factor(v)) v <- as.character(v)
    if (length(v) == 0 || is.na(v)) NULL else v
  })))
  json <- as.character(jsonlite::toJSON(list(colonnes = names(d), lignes = lignes),
                                        auto_unbox = TRUE, digits = NA, null = "null"))
  shiny::span(class = "ve-donnees", hidden = NA, `data-donnees` = json)
}

graphique_taux <- function(exercices, series, zones = list(), titre = "", suffixe = " %",
                           haut_min = 20, ecart = NULL, reperes = NULL, depuis_zero = TRUE, estimees = NULL,
                           largeur = 760, hauteur = 270, afficher_valeurs = FALSE, decimales_valeurs = NULL) {
  dims <- dimensions_dessin(largeur, hauteur); l <- dims[1]; h <- dims[2]
  valeurs <- unlist(lapply(series, `[[`, "valeurs"))
  valeurs <- valeurs[!is.na(valeurs)]
  bas_valeurs <- if (depuis_zero || length(valeurs) == 0) min(valeurs, 0) else min(valeurs) - 0.05 * abs(min(valeurs))
  graduations <- pretty(c(bas_valeurs, max(valeurs, haut_min) * 1.05), n = 5)
  bas <- min(graduations)
  haut <- max(graduations)
  # Marge gauche à la mesure de la plus longue graduation (≈ 7 px par caractère)
  # Graduations fractionnaires (petits taux) : une décimale, sans doublon
  decimales <- if (any(abs(graduations - round(graduations)) > 1e-9)) 1 else 0
  libelles <- paste0(format_nombre(graduations, decimales), suffixe)
  marge <- c(haut = if (afficher_valeurs) 26 else 14, droite = 18, bas = 30, gauche = 16 + 7 * max(nchar(libelles)))
  px <- function(i) {
    if (length(exercices) == 1) return(marge[["gauche"]] + (l - marge[["gauche"]] - marge[["droite"]]) / 2)
    marge[["gauche"]] + (i - 1) * (l - marge[["gauche"]] - marge[["droite"]]) / (length(exercices) - 1)
  }
  py <- function(v) marge[["haut"]] + (haut - v) / (haut - bas) * (h - marge[["haut"]] - marge[["bas"]])
  f <- function(x) sprintf("%.1f", x)

  # Zones de fond (seuils), grille et axes
  fond <- lapply(zones, function(z) {
    y1 <- py(min(z$a, haut)); y2 <- py(max(z$de, bas))
    if (y2 <= y1) return(NULL)
    shiny::tags$rect(x = f(marge[["gauche"]]), y = f(y1), width = f(l - marge[["gauche"]] - marge[["droite"]]),
                     height = f(y2 - y1), fill = z$couleur, `data-info` = z$libelle)
  })
  grille <- lapply(graduations, function(g) {
    shiny::tagList(
      shiny::tags$line(x1 = f(marge[["gauche"]]), x2 = f(l - marge[["droite"]]), y1 = f(py(g)), y2 = f(py(g)),
                       class = if (g == 0) "gt-zero" else "gt-grille"),
      shiny::tags$text(x = f(marge[["gauche"]] - 8), y = f(py(g) + 4), class = "gt-axe", `text-anchor` = "end",
                       paste0(format_nombre(g, decimales), suffixe))
    )
  })
  annees <- annees_axe(exercices, px, h - 8)

  # Zone entre deux courbes, segment par segment
  remplissage <- if (!is.null(ecart)) {
    haut_s <- series[[ecart$series[1]]]$valeurs
    bas_s <- series[[ecart$series[2]]]$valeurs
    reference <- ecart$reference %||% (haut_s - bas_s)
    couleur_de <- function(r) {
      if (isTRUE(r < 0) && !is.null(ecart$couleur_negative)) ecart$couleur_negative
      else if (isTRUE(r > ecart$seuil)) ecart$couleur_forte else ecart$couleur
    }
    polygone <- function(xs, ys, couleur, info) {
      shiny::tags$polygon(points = paste(sprintf("%s,%s", f(xs), f(ys)), collapse = " "),
                          fill = couleur, class = "gt-ecart", `data-info` = info)
    }
    lapply(seq_len(length(exercices) - 1), function(i) {
      j <- i + 1
      if (any(is.na(c(haut_s[i], haut_s[j], bas_s[i], bas_s[j])))) return(NULL)
      d_i <- haut_s[i] - bas_s[i]; d_j <- haut_s[j] - bas_s[j]
      info_i <- if (!is.null(ecart$detail)) ecart$detail[i]
      info_j <- if (!is.null(ecart$detail)) ecart$detail[j]
      if (d_i * d_j < 0) {
        # Les courbes se croisent : deux triangles, chacun à la couleur de son côté
        t <- d_i / (d_i - d_j)
        xm <- px(i) + t * (px(j) - px(i))
        ym <- py(haut_s[i] + t * (haut_s[j] - haut_s[i]))
        return(shiny::tagList(
          polygone(c(px(i), xm, px(i)), c(py(haut_s[i]), ym, py(bas_s[i])), couleur_de(reference[i]), info_i),
          polygone(c(xm, px(j), px(j)), c(ym, py(haut_s[j]), py(bas_s[j])), couleur_de(reference[j]), info_j)
        ))
      }
      polygone(c(px(i), px(j), px(j), px(i)), py(c(haut_s[i], haut_s[j], bas_s[j], bas_s[i])),
               couleur_de(mean(reference[c(i, j)])), info_j)
    })
  }

  # Courbes et points
  traces <- lapply(series, function(s) {
    ok <- !is.na(s$valeurs)
    points <- paste(sprintf("%s,%s", f(px(which(ok))), f(py(s$valeurs[ok]))), collapse = " ")
    shiny::tags$g(
      class = s$classe,
      shiny::tags$polyline(points = points, fill = "none", stroke = s$couleur, `stroke-width` = "2.4",
                           `stroke-linejoin` = "round", `stroke-linecap` = "round",
                           `stroke-dasharray` = if (isTRUE(s$tirets)) "6 5"),
      lapply(which(ok), function(i) {
        shiny::tags$circle(
          cx = f(px(i)), cy = f(py(s$valeurs[i])), r = "4.2", fill = "#fff", stroke = s$couleur,
          `stroke-width` = "2.2", class = "gt-point",
          `data-info` = if (!is.null(s$detail)) s$detail[i] else
            sprintf("%s %s\n%s", s$nom, exercices[i], format_pct(s$valeurs[i]))
        )
      }),
      # Pictogramme en bout de courbe, pour la reconnaître sans la couleur
      if (!is.null(s$picto) && any(ok)) picto_courbe(s$picto, px(max(which(ok))), py(s$valeurs[max(which(ok))]),
                                                     s$couleur, s$nom)
    )
  })

  # Valeurs de la première série au-dessus de ses points (masquables)
  etiquettes <- if (afficher_valeurs && length(series) > 0) {
    v <- series[[1]]$valeurs
    dec <- decimales_valeurs %||% if (all(abs(v - round(v)) < 1e-9, na.rm = TRUE)) 0 else 1
    valeurs_ecrites(v, px, function(x) py(x) - 9, format_nombre(v, dec), series[[1]]$couleur, length(exercices))
  }
  shiny::tags$svg(
    class = "gt", viewBox = sprintf("0 0 %d %d", l, h), role = "img", `aria-label` = titre,
    preserveAspectRatio = "xMidYMid meet",
    `data-donnees` = donnees_graphique(exercices, series, gsub("[[:space:]\u00a0]", "", suffixe)),
    fond, zone_estimee(estimees, exercices, px, marge, l, h), grille, annees, remplissage,
    reperes_annees(reperes, exercices, px, marge[["haut"]], h - marge[["bas"]]),
    traces, etiquettes
  )
}

#' Années de l'axe horizontal : toutes, en entier (« 2025 ») quand la place
#' le permet, sinon abrégées (« ’25 ») ; une sur deux (ou trois…) seulement
#' si même l'abréviation ne tient pas (très longues séries), la dernière
#' toujours
#' @param x position de l'année i ; y : ligne de base des libellés
#' @keywords internal
annees_axe <- function(exercices, x, y) {
  n <- length(exercices)
  ecart <- if (n > 1) abs(x(2) - x(1)) else Inf
  entieres <- ecart >= LARGEUR_ANNEE
  pas <- if (entieres) 1 else max(1, ceiling(LARGEUR_ANNEE_COURTE / ecart))
  lapply(seq_len(n), function(i) {
    if ((n - i) %% pas != 0) return(NULL)
    libelle <- if (entieres) exercices[i] else paste0("\u2019", substr(exercices[i], 3, 4))
    shiny::tags$text(x = sprintf("%.1f", x(i)), y = sprintf("%.1f", y), class = "gt-axe", `text-anchor` = "middle",
                     libelle)
  })
}
# Largeur d'une année sur l'axe (police de 12 unités), entière ou abrégée
LARGEUR_ANNEE <- 32
LARGEUR_ANNEE_COURTE <- 24

#' Disposition des valeurs écrites sur un graphique : toutes les années,
#' police réduite si elles se touchent (jusqu'à 8 unités), puis en
#' quinconce (une sur deux remontée d'une ligne) si cela ne suffit pas
#' @param textes valeurs formatées ; ecart : distance entre deux années
#' @return list(taille, quinconce)
#' @keywords internal
disposition_valeurs <- function(textes, ecart, taille = 10.5, taille_min = 8) {
  car <- max(nchar(textes[!is.na(textes)]), 1)
  largeur <- function(t) car * t * 0.58 + 4
  if (largeur(taille) > ecart) taille <- max(taille_min, (ecart - 4) / (car * 0.58))
  list(taille = round(taille, 1), quinconce = largeur(taille) > ecart)
}

#' Valeurs écrites sur un graphique (groupe g.gt-valeurs, masquable par la
#' case « Valeurs » de la tuile) : une par année, alignées sur l'axe
#' @param v valeurs ; x(i), y(v) : position ; textes : valeurs formatées
#' @keywords internal
valeurs_ecrites <- function(v, x, y, textes, couleur, n) {
  ecart <- if (n > 1) abs(x(2) - x(1)) else Inf
  d <- disposition_valeurs(textes[!is.na(v)], ecart)
  shiny::tags$g(
    class = "gt-valeurs", `aria-hidden` = "true",
    style = if (d$taille < 10.5) sprintf("font-size:%spx", d$taille),
    lapply(seq_len(n), function(i) {
      if (is.na(v[i])) return(NULL)
      remonte <- if (d$quinconce && (n - i) %% 2 == 1) d$taille + 2 else 0
      shiny::tags$text(x = sprintf("%.1f", x(i)), y = sprintf("%.1f", y(v[i]) - remonte), class = "gt-valeur",
                       `text-anchor` = "middle", fill = couleur_texte(couleur), textes[i])
    })
  )
}

#' Pastille ronde portant un pictogramme (mbl_icon), centrée en (x, y)
#' @keywords internal
picto_courbe <- function(nom, x, y, couleur, titre = NULL) {
  icone <- sub("<svg ", sprintf('<svg x="%.1f" y="%.1f" width="14" height="14" style="color:%s" ', x - 7, y - 7, couleur),
               as.character(mbl_icon(nom)), fixed = TRUE)
  shiny::tags$g(
    class = "gt-picto", `data-info` = titre,
    shiny::tags$circle(cx = sprintf("%.1f", x), cy = sprintf("%.1f", y), r = "11", fill = "#fff", stroke = couleur,
                       `stroke-width` = "2"),
    shiny::HTML(icone)
  )
}

#' Barres groupées par exercice (montants en euros), avec une série de
#' points facultative (par exemple le solde)
#'
#' @param series liste de list(nom, valeurs, couleur, detail)
#' @param points list(nom, valeurs, couleur, detail) ou NULL
#' @param unite unité des graduations (format_montant : "M€", "k€"…)
#' @param superposees TRUE : toutes les séries à la même abscisse (une série
#'   positive au-dessus de zéro, une négative en dessous, symétriques)
#' @param empilees TRUE : séries empilées à la même abscisse, les valeurs
#'   positives au-dessus de zéro, les négatives en dessous (dans l'ordre des
#'   séries, en partant de zéro)
graphique_barres <- function(exercices, series, points = NULL, titre = "", unite = "M€",
                             superposees = FALSE, reperes = NULL, empilees = FALSE, largeur = 760, hauteur = 270,
                             afficher_valeurs = FALSE) {
  dims <- dimensions_dessin(largeur, hauteur); l <- dims[1]; h <- dims[2]
  if (empilees) superposees <- TRUE
  matrice <- vapply(series, function(s) s$valeurs, numeric(length(exercices)))
  if (is.null(dim(matrice))) matrice <- matrix(matrice, nrow = length(exercices))
  valeurs <- if (empilees) {
    c(rowSums(pmax(matrice, 0), na.rm = TRUE), rowSums(pmin(matrice, 0), na.rm = TRUE), points$valeurs)
  } else c(unlist(lapply(series, `[[`, "valeurs")), points$valeurs)
  valeurs <- valeurs[!is.na(valeurs)]
  graduations <- pretty(c(min(valeurs, 0), max(valeurs, 0) * 1.05), n = 5)
  bas <- min(graduations); haut <- max(graduations)
  libelles <- vapply(graduations, axe_montant, "", unite = unite)
  marge <- c(haut = if (afficher_valeurs) 26 else 14, droite = 18, bas = 30, gauche = 16 + 7 * max(nchar(libelles)))
  n <- length(exercices)
  largeur_groupe <- (l - marge[["gauche"]] - marge[["droite"]]) / n
  largeur_barre <- if (superposees) min(26, largeur_groupe * 0.62) else min(18, largeur_groupe * 0.8 / length(series))
  cx <- function(i) marge[["gauche"]] + (i - 0.5) * largeur_groupe
  py <- function(v) marge[["haut"]] + (haut - v) / (haut - bas) * (h - marge[["haut"]] - marge[["bas"]])
  f <- function(x) sprintf("%.1f", x)

  grille <- lapply(graduations, function(g) {
    shiny::tagList(
      shiny::tags$line(x1 = f(marge[["gauche"]]), x2 = f(l - marge[["droite"]]), y1 = f(py(g)), y2 = f(py(g)),
                       class = if (g == 0) "gt-zero" else "gt-grille"),
      shiny::tags$text(x = f(marge[["gauche"]] - 8), y = f(py(g) + 4), class = "gt-axe", `text-anchor` = "end",
                       axe_montant(g, unite))
    )
  })
  annees <- annees_axe(exercices, cx, h - 8)
  # Empilement : base courante au-dessus et au-dessous de zéro, par exercice
  base_haut <- numeric(n); base_bas <- numeric(n)
  barres <- lapply(seq_along(series), function(k) {
    s <- series[[k]]
    decalage <- if (superposees) 0 else (k - (length(series) + 1) / 2) * (largeur_barre + 2)
    lapply(seq_len(n), function(i) {
      v <- s$valeurs[i]
      if (is.na(v)) return(NULL)
      if (empilees) {
        if (v == 0) return(NULL)
        depart <- if (v > 0) base_haut[i] else base_bas[i]
        fin <- depart + v
        if (v > 0) base_haut[i] <<- fin else base_bas[i] <<- fin
        y1 <- py(max(depart, fin)); y2 <- py(min(depart, fin))
      } else {
        y1 <- py(max(v, 0)); y2 <- py(min(v, 0))
      }
      shiny::tags$rect(x = f(cx(i) + decalage - largeur_barre / 2), y = f(y1), width = f(largeur_barre),
                       height = f(max(y2 - y1, 0.5)), rx = if (empilees) "1" else "2", fill = s$couleur,
                       class = if (v < 0) "gt-barre gt-negatif" else "gt-barre", stroke = if (empilees) "#fff", `stroke-width` = if (empilees) "0.8",
                       `data-info` = if (!is.null(s$detail)) s$detail[i] else
                         sprintf("%s %s\n%s", s$nom, exercices[i], format_montant(v, unite)))
    })
  })
  marques <- if (!is.null(points)) lapply(seq_len(n), function(i) {
    v <- points$valeurs[i]
    if (is.na(v)) return(NULL)
    x <- cx(i); y <- py(v)
    shiny::tags$path(
      d = sprintf("M%s %sL%s %sL%s %sL%s %sZ", f(x), f(y - 6), f(x + 6), f(y), f(x), f(y + 6), f(x - 6), f(y)),
      fill = points$couleur, stroke = "#fff", `stroke-width` = "1.5", class = "gt-point",
      `data-info` = if (!is.null(points$detail)) points$detail[i] else
        sprintf("%s %s\n%s", points$nom, exercices[i], format_montant(v, unite))
    )
  })
  # Valeurs de la première série au-dessus de ses barres (dans l'unité de l'axe)
  etiquettes <- if (afficher_valeurs && length(series) > 0) {
    v <- series[[1]]$valeurs
    u <- (UNITES_MONTANT[[unite]] %||% UNITES_MONTANT[["M€"]])[1]
    dec <- if (max(abs(v), na.rm = TRUE) / u >= 100) 0 else 1
    valeurs_ecrites(v, cx, function(x) if (x >= 0) py(x) - 5 else py(x) + 12, format_nombre(v / u, dec),
                       series[[1]]$couleur, n)
  }
  shiny::tags$svg(class = "gt", viewBox = sprintf("0 0 %d %d", l, h), role = "img", `aria-label` = titre,
                  preserveAspectRatio = "xMidYMid meet",
                  `data-donnees` = donnees_graphique(exercices, c(series, if (!is.null(points)) list(points)), "€"),
                  grille, annees, barres,
                  reperes_annees(reperes, exercices, cx, marge[["haut"]], h - marge[["bas"]]), marques, etiquettes)
}

#' Graduation d'axe en montant, sans décimale superflue (« 150 M€ »)
#' @keywords internal
axe_montant <- function(valeur, unite) {
  u <- UNITES_MONTANT[[unite]] %||% UNITES_MONTANT[["M€"]]
  paste0(format_nombre(valeur / u[1], if (valeur %% u[1] == 0) 0 else 1), "\u00a0", unite)
}

#' Unité adaptée à l'ordre de grandeur des montants (k€, M€, Mds€)
unite_adaptee <- function(montants) {
  m <- max(abs(montants), na.rm = TRUE)
  if (!is.finite(m) || m < 1e6) "k€" else if (m < 1e10) "M€" else "Mds€"
}

#' Plus petit pas « rond » (1, 1,5, 2, 2,5, 3, 4, 5, 6, 8 × 10^n) couvrant
#' max en k intervalles
#' @keywords internal
pas_rond <- function(maximum, k) {
  if (!is.finite(maximum) || maximum <= 0) return(1)
  brut <- maximum / k
  puissance <- 10^floor(log10(brut))
  for (m in c(1, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10)) if (m * puissance >= brut) return(m * puissance)
  10 * puissance
}

#' Barres (montants, échelle de gauche) et courbes (échelle de droite)
#'
#' Les deux échelles partent de zéro et partagent les mêmes lignes de
#' grille. Les éléments sont regroupés (g.gt-barres, g.gt-courbes) pour
#' qu'une case à cocher puisse masquer l'une ou l'autre famille.
#' @param barres liste de list(nom, valeurs, couleur, detail) : barres
#'   côte à côte pour chaque exercice
#' @param courbes liste de list(nom, valeurs, couleur, tirets, detail) ;
#'   figure = "carre" pour des marqueurs carrés (ronds par défaut) ; classe :
#'   classe CSS du groupe de la série (barres comme courbes), pour la masquer
#' @param unite unité des barres (« M€ »…) ; suffixe unité des courbes
graphique_mixte <- function(exercices, barres, courbes, titre = "", unite = "M€", suffixe = " %",
                            reperes = NULL) {
  dims <- dimensions_dessin(760, 270); l <- dims[1]; h <- dims[2]
  vb <- unlist(lapply(barres, `[[`, "valeurs")); vb <- vb[!is.na(vb)]
  vc <- unlist(lapply(courbes, `[[`, "valeurs")); vc <- vc[!is.na(vc)]
  graduations_b <- pretty(c(0, max(vb, 0) * 1.05), n = 5)
  k <- length(graduations_b) - 1
  graduations_c <- seq(0, by = pas_rond(max(vc, 0) * 1.05, k), length.out = k + 1)
  haut_b <- max(graduations_b); haut_c <- max(graduations_c)
  lib_b <- vapply(graduations_b, axe_montant, "", unite = unite)
  lib_c <- paste0(vapply(graduations_c, function(g) format_nombre(g, if (g %% 1 != 0) 1 else 0), ""), suffixe)
  marge <- c(haut = 14, droite = 16 + 7 * max(nchar(lib_c)), bas = 30, gauche = 16 + 7 * max(nchar(lib_b)))
  n <- length(exercices)
  largeur_groupe <- (l - marge[["gauche"]] - marge[["droite"]]) / n
  largeur_barre <- min(16, largeur_groupe * 0.78 / length(barres))
  cx <- function(i) marge[["gauche"]] + (i - 0.5) * largeur_groupe
  y_b <- function(v) marge[["haut"]] + (haut_b - v) / haut_b * (h - marge[["haut"]] - marge[["bas"]])
  y_c <- function(v) marge[["haut"]] + (haut_c - v) / haut_c * (h - marge[["haut"]] - marge[["bas"]])
  f <- function(x) sprintf("%.1f", x)

  grille <- lapply(seq_along(graduations_b), function(j) {
    shiny::tags$line(x1 = f(marge[["gauche"]]), x2 = f(l - marge[["droite"]]),
                     y1 = f(y_b(graduations_b[j])), y2 = f(y_b(graduations_b[j])),
                     class = if (j == 1) "gt-zero" else "gt-grille")
  })
  axe_gauche <- lapply(seq_along(graduations_b), function(j) {
    shiny::tags$text(x = f(marge[["gauche"]] - 8), y = f(y_b(graduations_b[j]) + 4), class = "gt-axe",
                     `text-anchor` = "end", lib_b[j])
  })
  axe_droit <- lapply(seq_along(graduations_c), function(j) {
    shiny::tags$text(x = f(l - marge[["droite"]] + 8), y = f(y_c(graduations_c[j]) + 4), class = "gt-axe",
                     `text-anchor` = "start", lib_c[j])
  })
  annees <- annees_axe(exercices, cx, h - 8)
  masquables <- length(barres) > 1 && sum(!vapply(barres, function(b) is.null(b$classe), TRUE)) == length(barres) - 1
  rects <- lapply(seq_along(barres), function(k) {
    s <- barres[[k]]
    decalage <- (k - (length(barres) + 1) / 2) * (largeur_barre + 2)
    # Série fixe à côté de séries masquables : recentrée sur l'année quand
    # celles-ci sont masquées (www/sante_financiere.css)
    recentrage <- if (is.null(s$classe) && masquables) sprintf("--recentrage:%spx", f(-decalage))
    shiny::tags$g(class = c(s$classe, if (!is.null(recentrage)) "gt-recentrable"), style = recentrage,
                  lapply(seq_len(n), function(i) {
      v <- s$valeurs[i]
      if (is.na(v)) return(NULL)
      shiny::tags$rect(x = f(cx(i) + decalage - largeur_barre / 2), y = f(y_b(v)), width = f(largeur_barre),
                       height = f(max(y_b(0) - y_b(v), 0.5)), rx = "2", fill = s$couleur, class = "gt-barre",
                       `data-info` = s$detail[i])
    }))
  })
  traces <- lapply(courbes, function(s) {
    ok <- !is.na(s$valeurs)
    shiny::tags$g(
      class = s$classe,
      shiny::tags$polyline(points = paste(sprintf("%s,%s", f(cx(which(ok))), f(y_c(s$valeurs[ok]))), collapse = " "),
                           fill = "none", stroke = s$couleur, `stroke-width` = "2.4", `stroke-linejoin` = "round",
                           `stroke-linecap` = "round", `stroke-dasharray` = if (isTRUE(s$tirets)) "6 5"),
      lapply(which(ok), function(i) {
        if (identical(s$figure, "carre")) {
          shiny::tags$rect(x = f(cx(i) - 4), y = f(y_c(s$valeurs[i]) - 4), width = "8", height = "8", fill = "#fff",
                           stroke = s$couleur, `stroke-width` = "2.2", class = "gt-point gt-point--carre",
                           `data-info` = s$detail[i])
        } else {
          shiny::tags$circle(cx = f(cx(i)), cy = f(y_c(s$valeurs[i])), r = "4.2", fill = "#fff", stroke = s$couleur,
                             `stroke-width` = "2.2", class = "gt-point", `data-info` = s$detail[i])
        }
      })
    )
  })
  shiny::tags$svg(
    class = "gt gt-mixte", viewBox = sprintf("0 0 %d %d", l, h), role = "img", `aria-label` = titre,
    preserveAspectRatio = "xMidYMid meet",
    `data-donnees` = donnees_graphique(exercices, c(barres, courbes),
                                       c(rep("€", length(barres)), rep(gsub("[[:space:]\u00a0]", "", suffixe), length(courbes)))),
    grille, annees,
    shiny::tags$g(class = "gt-barres", axe_gauche, rects),
    reperes_annees(reperes, exercices, cx, marge[["haut"]], h - marge[["bas"]]),
    shiny::tags$g(class = "gt-courbes", shiny::tags$g(class = "gt-axe-droit", axe_droit), traces)
  )
}

#' Repères verticaux sur certaines années (élections…), regroupés dans
#' g.gt-reperes pour être affichés ou masqués côté navigateur
#' @param reperes vecteur nommé : année (nom) = libellé
#' @param x fonction position horizontale d'un indice d'exercice
#' @keywords internal
reperes_annees <- function(reperes, exercices, x, haut, bas) {
  if (length(reperes) == 0) return(NULL)
  annees <- as.integer(names(reperes))
  garde <- annees %in% exercices
  if (!any(garde)) return(NULL)
  shiny::tags$g(
    class = "gt-reperes",
    lapply(which(garde), function(k) {
      i <- match(annees[k], exercices)
      xi <- sprintf("%.1f", x(i))
      shiny::tagList(
        shiny::tags$line(x1 = xi, x2 = xi, y1 = sprintf("%.1f", haut), y2 = sprintf("%.1f", bas), class = "gt-repere",
                         `data-info` = reperes[[k]]),
        # Aux extrémités, l'étiquette part vers l'intérieur pour ne pas mordre sur les axes
        shiny::tags$text(x = xi, y = sprintf("%.1f", haut + 9), class = "gt-repere-texte",
                         `text-anchor` = if (i == 1) "start" else if (i == length(exercices)) "end" else "middle",
                         dx = if (i == 1) "3" else if (i == length(exercices)) "-3",
                         sub(" .*", "", reperes[[k]]))
      )
    })
  )
}

#' Fond grisé des années estimées (conversion en M57), avec son étiquette
#' @param x position horizontale de l'exercice d'indice i
#' @keywords internal
zone_estimee <- function(estimees, exercices, x, marge, l, h) {
  i <- which(exercices %in% estimees)
  if (length(i) == 0) return(NULL)
  demi <- if (length(exercices) > 1) (x(2) - x(1)) / 2 else 0
  x1 <- max(marge[["gauche"]], x(min(i)) - demi)
  x2 <- min(l - marge[["droite"]], x(max(i)) + demi)
  f <- function(v) sprintf("%.1f", v)
  shiny::tags$g(
    class = "gt-estimee",
    shiny::tags$rect(x = f(x1), y = f(marge[["haut"]]), width = f(x2 - x1), height = f(h - marge[["haut"]] - marge[["bas"]]),
                     class = "gt-estimee-fond",
                     `data-info` = "Années converties en M57 à partir de l'ancienne nomenclature, par estimation"),
    shiny::tags$text(x = f(x1 + 6), y = f(h - marge[["bas"]] - 6), class = "gt-estimee-texte", "Estimation (converti en M57)")
  )
}
