# Mise en page « mondrian » (treemap) : découpe un rectangle en tuiles dont
# l'aire est proportionnelle aux montants, avec l'algorithme « squarified »
# (Bruls, Huizing, van Wijk, 2000) qui garde les tuiles proches du carré.

#' Découpe un rectangle en tuiles proportionnelles aux valeurs
#'
#' @param valeurs montants positifs (l'ordre de sortie suit l'ordre d'entrée)
#' @param x,y,l,h position et taille du rectangle (unités libres)
#' @return data.frame : x, y, l, h, une ligne par valeur
mondrian <- function(valeurs, x = 0, y = 0, l = 1, h = 1) {
  n <- length(valeurs)
  res <- data.frame(x = numeric(n), y = numeric(n), l = numeric(n), h = numeric(n))
  if (n == 0) return(res)
  if (n == 1) {
    res[1, ] <- c(x, y, l, h)
    return(res)
  }
  ordre <- order(valeurs, decreasing = TRUE)
  aires <- valeurs[ordre] / sum(valeurs) * l * h

  # Pire rapport d'aspect d'une rangée posée le long d'un côté de longueur `cote`
  pire <- function(rangee, cote) {
    s <- sum(rangee)
    max(cote^2 * max(rangee) / s^2, s^2 / (cote^2 * min(rangee)))
  }

  rangee <- integer()
  i <- 1
  while (i <= n) {
    cote <- min(l, h)
    if (length(rangee) == 0 || pire(aires[c(rangee, i)], cote) <= pire(aires[rangee], cote)) {
      rangee <- c(rangee, i)
      i <- i + 1
      if (i <= n) next
    }
    # Pose la rangée le long du petit côté, puis réduit le rectangle libre
    s <- sum(aires[rangee])
    if (l >= h) {
      largeur <- s / h
      ys <- y + c(0, cumsum(aires[rangee] / largeur))
      for (k in seq_along(rangee)) {
        res[ordre[rangee[k]], ] <- c(x, ys[k], largeur, aires[rangee[k]] / largeur)
      }
      x <- x + largeur
      l <- l - largeur
    } else {
      hauteur <- s / l
      xs <- x + c(0, cumsum(aires[rangee] / hauteur))
      for (k in seq_along(rangee)) {
        res[ordre[rangee[k]], ] <- c(xs[k], y, aires[rangee[k]] / hauteur, hauteur)
      }
      y <- y + hauteur
      h <- h - hauteur
    }
    rangee <- integer()
  }
  res
}

#' Découpe un rectangle en bandes verticales proportionnelles (gauche à droite)
bandes <- function(valeurs, x = 0, y = 0, l = 1, h = 1) {
  parts <- valeurs / sum(valeurs)
  xs <- x + c(0, cumsum(parts * l))
  data.frame(x = xs[-length(xs)], y = y, l = parts * l, h = h)
}
