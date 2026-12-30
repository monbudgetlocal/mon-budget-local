# Graphique du cadran (R/cadran.R) : SVG construit en R, comme les autres
# graphiques de l'application. Bulles = postes ; abscisse = part dans le
# total de l'année de départ ; ordonnée = taux d'évolution (cumulé ou annuel
# moyen) ; taille = montant d'arrivée. Ligne de référence = évolution du
# total ; en taux cumulé, courbes d'iso-contribution (part × taux constant).

# Ordonnée bornée : au-delà, la bulle est épinglée au bord (valeur exacte dans
# l'infobulle et le tableau)
BORNES_CADRAN <- c(taux = 1, tcam = 0.25)

# Couleurs des niveaux de pilotabilité (du plus sombre, subi, au plus clair)
COULEURS_PILOTABILITE <- c(subi = "#3d3648", inertie = "#8a74b8", court = "#c3aeea")

QUADRANTS_CADRAN <- list(
  depenses = c(hd = "Poids lourds en dérive", bd = "Poids lourds maîtrisés",
               hg = "Petits postes en hausse", bg = "Petits postes en repli"),
  investissement = c(hd = "Gros postes en hausse", bd = "Gros postes en repli",
                     hg = "Petits postes en hausse", bg = "Petits postes en repli"),
  recettes = c(hd = "Piliers dynamiques", bd = "Piliers en perte de vitesse",
               hg = "Recettes montantes", bg = "Recettes en repli")
)

#' Pourcentage signé (fraction → « +5,4 % »)
#' @keywords internal
pct_signe <- function(x, chiffres = 1) {
  ifelse(is.na(x), "n.d.", paste0(ifelse(x > 0, "+", ""), format_nombre(100 * x, chiffres), " %"))
}

#' Points d'évolution signés (fraction → « +4,4 pts »)
#' @keywords internal
points_signe <- function(x) {
  ifelse(is.na(x), "n.d.", paste0(ifelse(x > 0, "+", ""), format_nombre(100 * x, 1), " pt", ifelse(abs(100 * x) >= 2, "s", "")))
}

#' SVG d'un cadran
#'
#' @param d résultat de donnees_cadran()
#' @param sens "depenses" ou "recettes"
#' @param taux "taux" (cumulé) ou "tcam"
#' @param onclick function(code) → JavaScript du clic sur une bulle (NULL :
#'   bulles non cliquables, au plus fin)
#' @param libelle_total « DRF » ou « RRF »
#' @param etiquettes "code" ou "libelle" (code et libellé court)
#' @param libelle_ligne texte de la ligne de référence (défaut : le total)
#' @param quadrants libellés des quadrants (défaut : QUADRANTS_CADRAN[[sens]])
#' @param max_etiquettes au-delà, seules les plus grosses bulles sont étiquetées
#' @details Si d porte la répartition par niveau de pilotabilité (colonnes
#'   r_subi, r_inertie, r_court), chaque bulle reçoit un anneau découpé au
#'   prorata ; le remplissage reste celui de la dynamique. Si d porte la
#'   diffusion (part_hausse, mediane : échantillon de collectivités), elle
#'   figure dans l'infobulle et une marque signale une hausse ou une baisse
#'   générale. Une colonne etiquette remplace le texte des étiquettes.
graphique_cadran <- function(d, sens, taux = "taux", onclick = NULL, libelle_total = "DRF", etiquettes = "code",
                             libelle_ligne = NULL, quadrants = NULL, max_etiquettes = Inf) {
  pilote <- "r_subi" %in% names(d)
  diffusion <- "part_hausse" %in% names(d)
  L <- 960; H <- 470  # format large : cadrans l'un sous l'autre
  mg <- c(haut = 26, droite = 24, bas = 46, gauche = 60)
  x0 <- mg[["gauche"]]; x1 <- L - mg[["droite"]]; y0 <- mg[["haut"]]; y1 <- H - mg[["bas"]]
  esc <- function(t) htmltools::htmlEscape(t)
  esc_a <- function(t) htmltools::htmlEscape(t, attribute = TRUE)   # valeurs d'attributs (guillemets)

  y_val <- d[[taux]]
  g_total <- if (taux == "tcam") attr(d, "tcam_total") else attr(d, "taux_total")
  borne <- BORNES_CADRAN[[taux]]

  # Domaines
  xs <- d$part0
  xmin <- min(0, xs, na.rm = TRUE); xmax <- max(xs, 0.01, na.rm = TRUE)
  etendue <- xmax - xmin
  xmin <- if (xmin < 0) xmin - 0.06 * etendue else 0
  xmax <- xmax + 0.08 * etendue
  yv <- y_val[!is.na(y_val)]
  ymin <- max(min(c(yv, 0, g_total), na.rm = TRUE), -borne)
  ymax <- min(max(c(yv, 0, g_total), na.rm = TRUE), borne)
  if (ymax - ymin < 0.02) { ymin <- ymin - 0.01; ymax <- ymax + 0.01 }
  pad <- 0.1 * (ymax - ymin)
  ymin <- ymin - pad; ymax <- ymax + pad
  sx <- function(v) x0 + (v - xmin) / (xmax - xmin) * (x1 - x0)
  sy <- function(v) y1 - (v - ymin) / (ymax - ymin) * (y1 - y0)

  el <- character()
  ajouter <- function(...) el <<- c(el, paste0(...))

  # Quadrants : coupure verticale à la part moyenne des postes affichés,
  # horizontale à l'évolution du total
  postes_hors_autres <- d[!d$autres & d$part0 > 0, ]
  x_coupe <- if (nrow(postes_hors_autres) > 0) mean(postes_hors_autres$part0) else (xmin + xmax) / 2
  y_coupe <- if (is.na(g_total)) 0 else g_total
  q <- quadrants %||% QUADRANTS_CADRAN[[sens]]
  ajouter('<g class="cad-quadrants">')
  # (un peu en retrait des bords, où se placent les étiquettes d'iso-contribution)
  ajouter(sprintf('<text x="%.1f" y="%.1f" text-anchor="end">%s</text>', x1 - 6, y0 + 30, esc(q[["hd"]])))
  ajouter(sprintf('<text x="%.1f" y="%.1f" text-anchor="end">%s</text>', x1 - 6, y1 - 22, esc(q[["bd"]])))
  ajouter(sprintf('<text x="%.1f" y="%.1f">%s</text>', x0 + 6, y0 + 30, esc(q[["hg"]])))
  ajouter(sprintf('<text x="%.1f" y="%.1f">%s</text>', x0 + 6, y1 - 22, esc(q[["bg"]])))
  ajouter('</g>')

  # Grille et axes
  ticks_x <- pretty(c(xmin, xmax), 6); ticks_x <- ticks_x[ticks_x >= xmin & ticks_x <= xmax]
  ticks_y <- pretty(c(ymin, ymax), 6); ticks_y <- ticks_y[ticks_y >= ymin & ticks_y <= ymax]
  ajouter('<g class="cad-grille">')
  for (t in ticks_y) ajouter(sprintf('<line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/><text class="cad-tick" x="%.1f" y="%.1f" text-anchor="end">%s</text>',
                                     x0, x1, sy(t), sy(t), x0 - 6, sy(t) + 4, esc(pct_signe(t, 0))))
  for (t in ticks_x) ajouter(sprintf('<line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/><text class="cad-tick" x="%.1f" y="%.1f" text-anchor="middle">%s</text>',
                                     sx(t), sx(t), y0, y1, sx(t), y1 + 16, esc(paste0(format_nombre(100 * t, 0), " %"))))
  ajouter('</g>')
  if (ymin < 0 && ymax > 0) ajouter(sprintf('<line class="cad-zero" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', x0, x1, sy(0), sy(0)))
  if (xmin < 0) ajouter(sprintf('<line class="cad-zero" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', sx(0), sx(0), y0, y1))
  ajouter(sprintf('<line class="cad-coupe" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', sx(x_coupe), sx(x_coupe), y0, y1))
  ajouter(sprintf('<text class="cad-coupe-texte" x="%.1f" y="%.1f" text-anchor="middle">part moyenne</text>', sx(x_coupe), y0 - 8))
  ajouter(sprintf('<text class="cad-axe" x="%.1f" y="%.1f" text-anchor="middle">Part dans les %s de %s</text>',
                  (x0 + x1) / 2, H - 6, libelle_total, esc(paste(attr(d, "annees")$depart, collapse = "-"))))
  ajouter(sprintf('<text class="cad-axe" transform="translate(14 %.1f) rotate(-90)" text-anchor="middle">%s</text>',
                  (y0 + y1) / 2, if (taux == "tcam") "Évolution annuelle moyenne" else "Évolution sur la période"))

  # Iso-contributions (taux cumulé seulement) : part × taux = c
  if (taux == "taux" && xmax > 0) {
    niveaux <- c(0.0025, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2)
    # Garder les niveaux dont la courbe traverse visiblement le graphique
    visibles <- niveaux[niveaux / xmax < max(abs(ymin), abs(ymax)) * 0.9]
    visibles <- utils::tail(visibles, 3)
    ajouter('<g class="cad-iso">')
    for (cst in visibles) for (signe in c(1, -1)) {
      c_s <- signe * cst
      bord <- if (signe > 0) ymax else ymin
      xa <- max(c_s / bord, 1e-6)
      if (xa >= xmax) next
      xsq <- exp(seq(log(xa), log(xmax), length.out = 40))
      ysq <- c_s / xsq
      ysq <- pmin(pmax(ysq, ymin), ymax)
      ajouter(sprintf('<path d="M%s"/>', paste(sprintf("%.1f,%.1f", sx(xsq), sy(ysq)), collapse = " L")))
      # Étiquette à l'entrée de la courbe dans le graphique (bord haut ou
      # bas) : les niveaux s'y étalent au lieu de s'empiler à droite
      ajouter(sprintf('<text x="%.1f" y="%.1f">%s</text>', sx(xsq[1]) + 4, sy(ysq[1]) + if (signe > 0) 11 else -4,
                      esc(points_signe(c_s))))
    }
    ajouter('</g>')
  }

  # Évolution du total
  if (!is.na(g_total) && g_total >= ymin && g_total <= ymax) {
    ajouter(sprintf('<line class="cad-total" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', x0, x1, sy(g_total), sy(g_total)))
    ajouter(sprintf('<text class="cad-total-texte" x="%.1f" y="%.1f">%s %s</text>',
                    x0 + 6, sy(g_total) - 5, esc(libelle_ligne %||% libelle_total), esc(pct_signe(g_total))))
  }

  # Bulles : positions, puis étiquettes placées sans chevauchement
  vmax <- max(abs(d$v1), abs(d$v0), 1)
  pts <- data.frame(i = seq_len(nrow(d)), y = y_val)
  pts <- pts[!is.na(pts$y), ]
  pts$r <- 5 + 21 * sqrt(abs(d$v1[pts$i]) / vmax)
  pts$hors <- pts$y > ymax | pts$y < ymin
  pts$cx <- sx(d$part0[pts$i])
  pts$cy <- sy(pmin(pmax(pts$y, ymin), ymax))
  if ("etiquette" %in% names(d)) {
    pts$texte <- d$etiquette[pts$i]
    pts$court <- ifelse(nchar(pts$texte) > 12, paste0(substr(pts$texte, 1, 11), "…"), pts$texte)
  } else {
    pts$texte <- texte_etiquette(d$code[pts$i], d$libelle[pts$i], d$autres[pts$i], etiquettes)
    pts$court <- ifelse(d$autres[pts$i], "Autres", d$code[pts$i])
  }
  # Étiquettes des plus grosses bulles seulement, si elles sont nombreuses
  avec_etiquette <- rank(-pts$r, ties.method = "first") <= max_etiquettes
  etiq <- placer_etiquettes(pts[avec_etiquette, , drop = FALSE], c(x0, x1, y0, y1))

  ordre <- order(-pts$r)   # les plus grosses dessous
  ajouter('<g class="cad-points">')
  for (k in ordre) {
    i <- pts$i[k]; p <- d[i, ]; yi <- pts$y[k]
    cx <- pts$cx[k]; cy <- pts$cy[k]; r <- pts$r[k]
    classe <- paste("cad-point",
                    if (p$autres) "cad-point--autres"
                    else if (p$v0 < 0) "cad-point--negatif"
                    else if (yi > y_coupe) "cad-point--haut" else "cad-point--bas",
                    if (pts$hors[k]) "cad-point--hors")
    cliquable <- !is.null(onclick) && !p$autres && p$n_comptes > 1
    titre <- if (p$autres) p$libelle else paste(p$code, "·", p$libelle)
    lignes <- list(
      c("Part de départ", paste0(format_nombre(100 * p$part0, 2), " %")),
      c("Part d'arrivée", paste0(format_nombre(100 * p$part1, 2), " %")),
      c("Évolution", pct_signe(p$taux)),
      c("Par an", pct_signe(p$tcam)),
      c(paste("Contribution aux", libelle_total), points_signe(p$contribution)),
      c("Montants", paste(format_montant(p$v0, "M€"), "→", format_montant(p$v1, "M€")))
    )
    if (pilote) lignes <- c(lignes, list(c("Pilotabilité", texte_repartition(p))))
    if (diffusion && !is.na(p$part_hausse)) lignes <- c(lignes, list(
      c("En hausse chez", sprintf("%s %% des collectivités (%d sur %d)", format_nombre(100 * p$part_hausse, 0), p$n_hausse, p$n_ct)),
      c("Évolution médiane", pct_signe(p$mediane))))
    note <- c(if (p$autres) paste("Regroupe :", p$detail),
              if (pts$hors[k]) "Épinglé au bord du graphique (valeur hors échelle)",
              if (cliquable) "Cliquer pour détailler")
    ajouter(sprintf('<g class="%s" data-code="%s" data-titre="%s" data-lignes="%s" data-note="%s" aria-label="%s" tabindex="0"%s>',
                    classe, esc_a(p$code), esc_a(titre),
                    esc_a(as.character(jsonlite::toJSON(lignes))), esc_a(paste(note, collapse = " · ")),
                    esc_a(sprintf("%s : évolution %s, contribution %s", titre, pct_signe(p$taux), points_signe(p$contribution))),
                    if (cliquable) sprintf(' role="button" onclick="%s"', esc_a(onclick(p$code))) else ""))
    ajouter(sprintf('<circle cx="%.1f" cy="%.1f" r="%.1f"/>', cx, cy, r))
    if (pilote) ajouter(anneau_pilotabilite(p, cx, cy, r + 3.2))
    if (diffusion && !is.na(p$part_hausse) && p$n_ct >= 3) {
      # Hausse ou baisse générale : plus des deux tiers des collectivités
      generale <- if (p$part_hausse > 2 / 3) "hausse" else if (p$part_hausse < 1 / 3) "baisse"
      if (!is.null(generale)) {
        mx <- cx + r * 0.72; my <- cy - r * 0.72
        ajouter(sprintf('<path class="cad-generale cad-generale--%s" d="%s"/>', generale,
                        if (generale == "hausse") sprintf("M%.1f,%.1f l-4.5,7 h9 z", mx, my - 4)
                        else sprintf("M%.1f,%.1f l-4.5,-7 h9 z", mx, my + 4)))
      }
    }
    if (pts$hors[k]) {
      fl <- if (yi > ymax) sprintf("M%.1f,%.1f l-5,8 h10 z", cx, cy - r - 10) else sprintf("M%.1f,%.1f l-5,-8 h10 z", cx, cy + r + 10)
      ajouter(sprintf('<path class="cad-fleche" d="%s"/>', fl))
    }
    ajouter('</g>')
  }
  ajouter('</g>')
  # Étiquettes au-dessus de toutes les bulles (trait de rappel si éloignées)
  ajouter('<g class="cad-etiquettes" aria-hidden="true">')
  for (k in seq_len(nrow(etiq))) {
    e <- etiq[k, ]
    ajouter(sprintf('<g class="cad-etiquette-g" data-code="%s">', esc_a(d$code[pts$i[avec_etiquette][k]])))
    if (e$rappel) ajouter(sprintf('<line class="cad-rappel" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', e$lx1, e$ly1, e$lx2, e$ly2))
    ajouter(sprintf('<text class="cad-etiquette" x="%.1f" y="%.1f">%s</text>', e$x, e$y + e$h - 2.5, esc(e$texte)))
    ajouter('</g>')
  }
  ajouter('</g>')

  shiny::HTML(sprintf(
    '<svg class="cad-svg" viewBox="0 0 %d %d" role="img" aria-label="%s">%s</svg>',
    L, H, esc(sprintf("Cadran des %s : part de départ et évolution de chaque poste", libelle_total)),
    paste(el, collapse = "")))
}

#' Répartition d'un poste par niveau de pilotabilité, en texte
#' @keywords internal
texte_repartition <- function(p) {
  r <- vapply(names(NIVEAUX_PILOTABILITE), function(k) p[[paste0("r_", k)]], 0)
  r[is.na(r)] <- 0
  garde <- r >= 0.005
  if (!any(garde)) return("n.d.")
  paste(sprintf("%s %s %%", NIVEAUX_COURTS[garde], format_nombre(100 * r[garde], 0)), collapse = " · ")
}

#' Anneau de répartition par niveau de pilotabilité autour d'une bulle
#'
#' Un arc par niveau (subi, inertie, court terme), dans le sens horaire depuis
#' midi ; longueurs en pourcentage du tour (pathLength = 100).
#' @keywords internal
anneau_pilotabilite <- function(p, cx, cy, r) {
  parts <- vapply(names(NIVEAUX_PILOTABILITE), function(k) p[[paste0("r_", k)]], 0)
  parts[is.na(parts)] <- 0
  if (sum(parts) <= 0) return("")
  parts <- 100 * parts / sum(parts)
  debut <- 0
  arcs <- character()
  for (k in names(parts)) {
    l <- parts[[k]]
    if (l < 0.3) next
    # Petit blanc entre deux arcs, sauf pour un arc qui fait le tour complet
    trait <- if (l > 99.7) "100 0" else sprintf("%.2f %.2f", max(l - 0.8, 0.2), 100 - max(l - 0.8, 0.2))
    arcs <- c(arcs, sprintf(
      # Style en ligne : l'emporte sur les règles des bulles (survol, surbrillance)
      '<circle class="cad-anneau cad-anneau--%s" cx="%.1f" cy="%.1f" r="%.1f" pathLength="100" transform="rotate(-90 %.1f %.1f)" style="stroke:%s;stroke-width:3.6;stroke-dasharray:%s;stroke-dashoffset:%.2f"/>',
      k, cx, cy, r, cx, cy, COULEURS_PILOTABILITE[[k]], trait, -debut))
    debut <- debut + l
  }
  paste0('<g class="cad-anneaux">', paste(arcs, collapse = ""), '</g>')
}

#' Texte d'étiquette : code seul, ou code et libellé court
#' @keywords internal
texte_etiquette <- function(code, libelle, autres, etiquettes = "code", n = 26) {
  court <- ifelse(nchar(libelle) > n, paste0(trimws(substr(libelle, 1, n - 1)), "…"), libelle)
  ifelse(autres, "Autres", if (identical(etiquettes, "libelle")) paste(code, court) else code)
}

#' Place les étiquettes des bulles sans chevauchement
#'
#' Glouton, des plus grosses bulles aux plus petites : huit positions autour
#' de la bulle, puis plus loin avec un trait de rappel ; une position est
#' valable si elle reste dans le graphique et ne recouvre ni une étiquette
#' déjà placée ni une autre bulle. À défaut, le texte long (code + libellé)
#' est remplacé par le code ; en dernier recours, position à droite.
#' @param pts data.frame(cx, cy, r, texte, court)
#' @param cadre c(x0, x1, y0, y1)
#' @return data.frame(texte, x, y, w, h, rappel, lx1, ly1, lx2, ly2), dans
#'   l'ordre de pts
#' @keywords internal
placer_etiquettes <- function(pts, cadre, taille = 11) {
  n <- nrow(pts)
  res <- data.frame(texte = character(n), x = 0, y = 0, w = 0, h = taille + 1, rappel = FALSE,
                    lx1 = 0, ly1 = 0, lx2 = 0, ly2 = 0, stringsAsFactors = FALSE)
  if (n == 0) return(res)
  largeur <- function(t) nchar(t) * taille * 0.6 + 2
  places <- matrix(numeric(), ncol = 4)   # x, y, w, h
  libre <- function(x, y, w, h, k) {
    if (x < cadre[1] - 30 || x + w > cadre[2] + 20 || y < cadre[3] - 18 || y + h > cadre[4] + 4) return(FALSE)
    if (nrow(places) > 0 && any(x < places[, 1] + places[, 3] + 2 & x + w + 2 > places[, 1] &
                                y < places[, 2] + places[, 4] + 1 & y + h + 1 > places[, 2])) return(FALSE)
    autres <- setdiff(seq_len(n), k)
    if (length(autres) > 0) {
      px <- pmin(pmax(pts$cx[autres], x), x + w)
      py <- pmin(pmax(pts$cy[autres], y), y + h)
      if (any((px - pts$cx[autres])^2 + (py - pts$cy[autres])^2 < (pts$r[autres] + 1)^2)) return(FALSE)
    }
    TRUE
  }
  directions <- list(c(1, 0), c(-1, 0), c(0, -1), c(0, 1), c(0.75, -0.75), c(0.75, 0.75), c(-0.75, -0.75), c(-0.75, 0.75))
  candidat <- function(k, t, ecart) {
    w <- largeur(t); h <- taille + 1
    cx <- pts$cx[k]; cy <- pts$cy[k]; dd <- pts$r[k] + ecart
    for (dir in directions) {
      ax <- cx + dir[1] * dd; ay <- cy + dir[2] * dd
      x <- if (dir[1] > 0.1) ax else if (dir[1] < -0.1) ax - w else ax - w / 2
      y <- if (dir[2] > 0.1) ay else if (dir[2] < -0.1) ay - h else ay - h / 2
      if (libre(x, y, w, h, k)) return(c(x, y, w, h, ax, ay))
    }
    NULL
  }
  for (k in order(-pts$r)) {
    trouve <- NULL; texte <- pts$texte[k]; rappel <- FALSE
    for (t in unique(c(pts$texte[k], pts$court[k]))) {
      for (ecart in c(3, 14, 28)) {
        trouve <- candidat(k, t, ecart)
        if (!is.null(trouve)) { texte <- t; rappel <- ecart > 3; break }
      }
      if (!is.null(trouve)) break
    }
    if (is.null(trouve)) {
      texte <- pts$court[k]
      w <- largeur(texte)
      trouve <- c(pts$cx[k] + pts$r[k] + 3, pts$cy[k] - (taille + 1) / 2, w, taille + 1, NA, NA)
    }
    res$texte[k] <- texte
    res$x[k] <- trouve[1]; res$y[k] <- trouve[2]; res$w[k] <- trouve[3]
    res$rappel[k] <- rappel
    if (rappel) {
      # Du bord de la bulle au point du rectangle le plus proche
      bx <- min(max(pts$cx[k], trouve[1]), trouve[1] + trouve[3])
      by <- min(max(pts$cy[k], trouve[2]), trouve[2] + trouve[4])
      ang <- atan2(by - pts$cy[k], bx - pts$cx[k])
      res$lx1[k] <- pts$cx[k] + cos(ang) * pts$r[k]; res$ly1[k] <- pts$cy[k] + sin(ang) * pts$r[k]
      res$lx2[k] <- bx; res$ly2[k] <- by
    }
    places <- rbind(places, trouve[1:4])
  }
  res
}

#' Légende d'un cadran (couleurs, symboles, lignes)
#' @keywords internal
legende_cadran <- function(sens, libelle_total, taux = "taux", pilote = FALSE, diffusion = FALSE) {
  item <- function(classe, texte) shiny::span(class = "cad-legende-item", shiny::span(class = paste("cad-legende-symbole", classe)), texte)
  shiny::div(
    class = paste0("cad-legende cad-legende--", sens),
    item("cad-sym--haut", paste("Évolution plus rapide que les", libelle_total)),
    item("cad-sym--bas", paste("Évolution plus lente que les", libelle_total)),
    item("cad-sym--negatif", switch(sens, depenses = "Solde négatif (atténuations de charges)",
                                    investissement = "Solde négatif (avances remboursées)",
                                    "Solde négatif (atténuations de produits)")),
    item("cad-sym--autres", "Autres (petits postes regroupés)"),
    item("cad-sym--hors", "Épinglé au bord (hors échelle)"),
    item("cad-sym--total", paste("Évolution des", libelle_total)),
    if (taux == "taux") item("cad-sym--iso", "Même contribution (part × évolution)"),
    shiny::span(class = "cad-legende-item cad-legende-taille", "Taille selon le montant d'arrivée"),
    if (diffusion) item("cad-sym--generale", "Hausse (ou baisse) générale, chez plus des deux tiers des collectivités"),
    if (pilote) shiny::span(
      class = "cad-legende-item cad-legende-anneau", "Anneau :",
      lapply(names(NIVEAUX_PILOTABILITE), function(k) shiny::span(
        class = "cad-legende-item", shiny::span(class = paste0("cad-pil-pastille cad-pil--", k)), NIVEAUX_COURTS[[k]])))
  )
}

#' Barre de décomposition de l'évolution par niveau de pilotabilité
#'
#' Barre divergente : contributions positives à droite du zéro, négatives à
#' gauche, un segment par niveau ; les niveaux non retenus sont estompés.
#' Sous la barre, l'égalité « total = subi + inertie + court terme » et, si
#' une partie des niveaux seulement est retenue, le poids de la sélection.
#' @param d résultat de donnees_cadran() avec montants pilotés
#' @param libelle_total « DRF » ou « RRF »
#' @param perimetre libellé du poste où l'on est descendu (NULL : total)
#' @keywords internal
barre_pilotabilite <- function(d, libelle_total, perimetre = NULL) {
  dec <- attr(d, "pilotabilite")
  if (is.null(dec)) return(NULL)
  retenus <- attr(d, "niveaux")
  c_k <- dec$contribution; c_k[is.na(c_k)] <- 0
  pos <- sum(c_k[c_k > 0]); neg <- sum(-c_k[c_k < 0])
  echelle <- pos + neg
  zero <- if (echelle > 0) 100 * neg / echelle else 50
  gauche <- zero; droite <- zero
  segments <- lapply(seq_len(nrow(dec)), function(i) {
    k <- dec$niveau[i]; v <- c_k[i]
    if (echelle <= 0 || abs(v) / echelle < 0.002) return(NULL)
    w <- 100 * abs(v) / echelle
    x <- if (v >= 0) { droite <<- droite + w; droite - w } else { gauche <<- gauche - w; gauche }
    shiny::span(class = paste0("cad-pil-segment cad-pil--", k, if (!k %in% retenus) " cad-pil--estompe"),
                style = sprintf("left:%.2f%%;width:%.2f%%", x, w),
                title = sprintf("%s : %s", NIVEAUX_PILOTABILITE[[k]], points_signe(v)))
  })
  total <- sum(c_k)
  egalite <- shiny::tagList(
    shiny::strong(sprintf("%s %s", if (is.null(perimetre)) paste("Évolution des", libelle_total) else perimetre,
                          if (is.null(perimetre)) pct_signe(total) else points_signe(total))),
    " = ",
    lapply(seq_len(nrow(dec)), function(i) {
      k <- dec$niveau[i]
      shiny::tagList(if (i > 1) " · ",
                     shiny::span(class = paste0("cad-pil-terme", if (!k %in% retenus) " cad-pil--estompe"),
                                 shiny::span(class = paste0("cad-pil-pastille cad-pil--", k)),
                                 sprintf("%s %s", NIVEAUX_COURTS[[k]], points_signe(c_k[i]))))
    })
  )
  bandeau <- NULL
  if (length(retenus) < nrow(dec)) {
    sel <- dec[dec$niveau %in% retenus, ]
    bandeau <- shiny::p(class = "cad-pil-bandeau", sprintf(
      "Postes affichés (%s) : %s des %s de départ, %s de l'évolution%s.",
      paste(NIVEAUX_COURTS[retenus], collapse = " + "),
      paste0(format_nombre(100 * sum(sel$part0, na.rm = TRUE), 1), " %"), libelle_total,
      points_signe(sum(sel$contribution, na.rm = TRUE)),
      if (is.null(perimetre)) sprintf(" (sur %s)", pct_signe(total)) else ""))
  }
  shiny::div(
    class = "cad-pil",
    shiny::div(class = "cad-pil-piste", role = "img",
               `aria-label` = "Décomposition de l'évolution par niveau de pilotabilité",
               segments, shiny::span(class = "cad-pil-zero", style = sprintf("left:%.2f%%", zero))),
    shiny::p(class = "cad-pil-egalite", egalite),
    bandeau
  )
}
