# Santé financière comparée d'un échantillon (mode Explorateur·ice) : le
# graphe de Klopfer croise, pour chaque collectivité, la capacité de
# désendettement (abscisse) et le taux d'épargne brute (ordonnée), sur fond
# des zones de vigilance et d'alerte (repères ANAFI, R/vue_ensemble.R).
#
# Données : bases consolidées de l'OFGL (budgets principaux), définitions
# OFGL comme dans le mode citoyen. Une requête nationale par type de
# collectivité et par exercice (environ 7 s pour les 35 000 communes), mise
# en cache sur disque ; l'échantillon est ensuite pris dans ce tableau.

# Noms des collectivités affichés d'office jusqu'à ce nombre de points
SEUIL_NOMS_SANTE <- 25
# Choix d'affichage des noms
NOMS_SANTE <- c(auto = "Auto", tous = "Tous", aucun = "Aucun")
# Plafond du graphique statique : au-delà, les points se recouvrent
PLAFOND_SANTE <- 1000
# Plafond de l'animation, des trajectoires et de leur classification
PLAFOND_SANTE_ANIMATION <- 200
# Abscisse bornée : au-delà, la collectivité est épinglée au bord
BORNE_DESENDETTEMENT <- 30

# Agrégats OFGL nécessaires
# (mêmes libellés que AGREGATS_STRATE, R/strates_ofgl.R, chargé après ce fichier)
AGREGATS_SANTE <- c(rrf = "Recettes de fonctionnement", epargne_brute = "Epargne brute", encours_dette = "Encours de dette")

# Strate des seuils de capacité de désendettement, par type
STRATE_FAMILLE <- c(communes = "Commune", gfp = "Intercommunalité", departements = "Département", regions = "Région")

#' Référentiel de la rubrique
#'
#' Les régions comprennent les collectivités territoriales uniques (Corse,
#' Guyane, Martinique, Mayotte), rangées avec les départements pour les
#' balances DGFiP ; les intercommunalités reçoivent leur nature juridique
#' (BANATIC : CC, CA, CU, METRO, EPT).
#' @param ref référentiel complet
#' @param banatic données BANATIC (banatic_donnees()), ou NULL
#' @keywords internal
referentiel_sante <- function(ref, banatic = banatic_donnees()) {
  ref$famille_dgfip[ref$strate == "Région"] <- "regions"
  ref$nature <- NA_character_
  if (!is.null(banatic)) {
    g <- banatic$groupements
    n <- g$nature[match(ref$siren, g$siren)]
    n[n == "MET69"] <- "METRO"
    gfp <- ref$famille_dgfip == "gfp"
    ref$nature[gfp] <- n[gfp]
  }
  ref
}

#' Agrégats OFGL d'un type de collectivité pour un exercice, France entière,
#' avec cache disque
#'
#' @return data.frame(siren, rrf, epargne_brute, encours_dette) ; NULL si
#'   l'exercice n'est pas publié
#' @keywords internal
agregats_sante_annee <- function(famille, exercice, dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def) || !exercice %in% ANNEES_OFGL[[famille]]) return(NULL)
  fichier <- file.path(dossier_cache, sprintf("sante_%s_%d.rds", famille, exercice))
  if (file.exists(fichier)) return(readRDS(fichier))
  ancien <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(ancien))
  lignes <- ods_csv(PORTAIL_OFGL, def$jeu, select = "siren,agregat,montant", where = paste(
    ofgl_filtre_exercice(exercice),
    sprintf("and agregat in (%s)", paste(sprintf("\"%s\"", AGREGATS_SANTE), collapse = ","))))
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  sirens <- sort(unique(as.character(lignes$siren)))
  res <- data.frame(siren = sirens, stringsAsFactors = FALSE)
  for (k in names(AGREGATS_SANTE)) {
    x <- lignes[lignes$agregat == AGREGATS_SANTE[[k]], ]
    res[[k]] <- round(as.numeric(x$montant)[match(sirens, as.character(x$siren))], 2)
  }
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Ratios de santé financière des collectivités d'un échantillon
#'
#' @param e échantillon (lignes du référentiel : siren, nom, population)
#' @param famille type de collectivité
#' @param exercice exercice
#' @param charger function(famille, exercice) → agregats_sante_annee()
#' @return data.frame siren, nom, population, rrf, epargne_brute,
#'   encours_dette, taux_epargne (en %), desendettement (en années, NA si
#'   l'épargne brute est nulle ou négative), statut ("normal",
#'   "epargne_negative", "sans_donnees"), famille, seuil_vigilance et
#'   seuil_alerte (capacité de désendettement, selon la strate)
#' @keywords internal
ratios_sante <- function(e, famille, exercice, charger = agregats_sante_annee) {
  a <- charger(famille, exercice)
  # Collectivités publiées dans une autre famille (Mayotte, avec les départements)
  repli <- FAMILLE_REPLI[famille]
  if (!is.na(repli) && any(!e$siren %in% a$siren)) {
    b <- charger(repli, exercice)
    if (!is.null(b)) a <- rbind(a, b[b$siren %in% setdiff(e$siren, a$siren), , drop = FALSE])
  }
  res <- e[, c("siren", "nom", "population")]
  for (k in names(AGREGATS_SANTE)) res[[k]] <- if (is.null(a)) NA_real_ else a[[k]][match(e$siren, a$siren)]
  res$taux_epargne <- ifelse(!is.na(res$rrf) & res$rrf > 0, 100 * res$epargne_brute / res$rrf, NA_real_)
  res$desendettement <- ifelse(!is.na(res$epargne_brute) & res$epargne_brute > 0,
                               res$encours_dette / res$epargne_brute, NA_real_)
  res$statut <- ifelse(is.na(res$taux_epargne) | is.na(res$encours_dette), "sans_donnees",
                       ifelse(res$epargne_brute <= 0, "epargne_negative", "normal"))
  seuils <- SEUILS_DESENDETTEMENT[[STRATE_FAMILLE[[famille]]]]
  res$famille <- rep(famille, nrow(res))
  res$seuil_vigilance <- rep(seuils[1], nrow(res))
  res$seuil_alerte <- rep(seuils[2], nrow(res))
  rownames(res) <- NULL
  res
}

#' Ratios d'un échantillon de plusieurs strates (une requête par strate)
#' @param e échantillon (colonne famille_dgfip)
#' @keywords internal
ratios_sante_strates <- function(e, exercice, charger = agregats_sante_annee) {
  familles <- intersect(names(STRATES_SANTE), unique(e$famille_dgfip))
  r <- do.call(rbind, lapply(familles, function(f) ratios_sante(e[e$famille_dgfip == f, , drop = FALSE], f, exercice, charger)))
  r[order(-r$population), , drop = FALSE]
}

#' Exercices publiés pour toutes les strates retenues
#' @keywords internal
annees_strates <- function(familles) Reduce(intersect, ANNEES_OFGL[familles])

#' Niveau d'un ratio au regard de ses seuils : 0 (bon), 1 (vigilance), 2 (alerte)
#' @keywords internal
#' @param vigilance,alerte seuils de capacité de désendettement (un par
#'   collectivité, ou communs)
niveau_sante <- function(taux, desendettement, vigilance, alerte) {
  n_eb <- ifelse(taux < SEUILS_TAUX_EPARGNE[["alerte"]], 2L, ifelse(taux < SEUILS_TAUX_EPARGNE[["vigilance"]], 1L, 0L))
  n_dd <- ifelse(is.na(desendettement), 2L, ifelse(desendettement > alerte, 2L, ifelse(desendettement > vigilance, 1L, 0L)))
  list(epargne = n_eb, dette = n_dd)
}

#' Bilan de l'échantillon par zone, chaque collectivité étant jugée selon
#' les seuils de sa strate (colonnes seuil_vigilance, seuil_alerte)
#'
#' @return list(n, sans_donnees, bonne (aucun seuil franchi), vigilance (au
#'   moins un seuil de vigilance, aucun d'alerte), alerte (au moins un seuil
#'   d'alerte, épargne négative comprise), epargne_negative, mediane_taux,
#'   mediane_dd)
#' @keywords internal
bilan_sante <- function(r) {
  ok <- r[r$statut != "sans_donnees", ]
  niv <- niveau_sante(ok$taux_epargne, ok$desendettement, ok$seuil_vigilance, ok$seuil_alerte)
  pire <- pmax(niv$epargne, niv$dette)
  list(n = nrow(ok), sans_donnees = sum(r$statut == "sans_donnees"),
       bonne = sum(pire == 0), vigilance = sum(pire == 1), alerte = sum(pire == 2),
       epargne_negative = sum(ok$statut == "epargne_negative"),
       mediane_taux = if (nrow(ok)) stats::median(ok$taux_epargne) else NA_real_,
       mediane_dd = if (nrow(ok)) stats::median(ifelse(ok$statut == "epargne_negative", Inf, ok$desendettement)) else NA_real_)
}

# Forme des points par strate (lecture agrégée)
FORMES_STRATES <- c(communes = "rond", gfp = "carre", departements = "losange", regions = "triangle")

#' Forme SVG d'un point, centrée en (cx, cy), de rayon r
#' @keywords internal
forme_point <- function(forme, cx, cy, r, classe = NULL) {
  attr_classe <- if (is.null(classe)) "" else sprintf(' class="%s"', classe)
  switch(forme,
         carre = sprintf('<rect%s x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>', attr_classe, cx - r * 0.88, cy - r * 0.88, r * 1.76, r * 1.76),
         losange = sprintf('<path%s d="M%.1f,%.1f l%.1f,%.1f l%.1f,%.1f l%.1f,%.1f z"/>', attr_classe,
                           cx, cy - r * 1.25, r * 1.25, r * 1.25, -r * 1.25, r * 1.25, -r * 1.25, -r * 1.25),
         triangle = sprintf('<path%s d="M%.1f,%.1f l%.1f,%.1f h%.1f z"/>', attr_classe,
                            cx, cy - r * 1.3, r * 1.2, r * 2.1, -r * 2.4),
         sprintf('<circle%s cx="%.1f" cy="%.1f" r="%.1f"/>', attr_classe, cx, cy, r))
}

#' Jeux de seuils de capacité de désendettement présents dans l'échantillon
#'
#' @return liste de list(seuils = c(vigilance, alerte), familles), un jeu par
#'   couple de seuils distinct (9 et 12 ans ; 8 et 10 ans pour les
#'   départements)
#' @keywords internal
jeux_seuils <- function(r) {
  cle <- paste(r$seuil_vigilance, r$seuil_alerte)
  lapply(unique(cle), function(k) {
    i <- which(cle == k)
    list(seuils = c(r$seuil_vigilance[i[1]], r$seuil_alerte[i[1]]),
         familles = intersect(names(STRATES_SANTE), unique(r$famille[i])))
  })
}

#' Ratios d'un échantillon sur plusieurs exercices (lecture animée)
#'
#' Ne garde que les exercices où au moins `couverture` de l'échantillon a
#' des comptes publiés.
#' @param annees exercices candidats, dans l'ordre chronologique
#' @param progres function(k, n) appelée après chaque exercice, ou NULL
#' @return liste nommée par exercice (ordre chronologique) de tables
#'   ratios_sante_strates()
#' @keywords internal
ratios_sante_series <- function(e, annees, charger = agregats_sante_annee, couverture = 0.8, progres = NULL) {
  res <- list()
  for (k in seq_along(annees)) {
    a <- annees[k]
    r <- tryCatch(ratios_sante_strates(e, a, charger), error = function(err) NULL)
    if (!is.null(r) && nrow(r) > 0 && mean(r$statut != "sans_donnees") >= couverture) res[[as.character(a)]] <- r
    if (is.function(progres)) progres(k, length(annees))
  }
  res[order(as.integer(names(res)))]
}

#' Infobulle d'un point (titre, lignes, note) et niveau
#' @keywords internal
kl_infos_point <- function(p, exercice, agrege, hors, avant = NULL, annee_avant = NULL) {
  negative <- p$statut == "epargne_negative"
  niv <- niveau_sante(p$taux_epargne, p$desendettement, p$seuil_vigilance, p$seuil_alerte)
  dd <- function(x) if (x$statut == "epargne_negative") "non calculable" else paste(format_nombre(x$desendettement, 1), "ans")
  taux <- function(x) paste0(format_nombre(x$taux_epargne, 1), " %")
  # Valeur de l'exercice affiché, suivie de celle de l'exercice de départ
  rappel <- function(f) if (is.null(avant)) f(p) else sprintf("%s (%s en %d)", f(p), f(avant), annee_avant)
  ligne_taux <- rappel(taux)
  ligne_dd <- if (negative && is.null(avant)) "non calculable (épargne négative)" else rappel(dd)
  lignes <- c(
    if (agrege) list(c("Strate", sub("s$", "", STRATES_SANTE[[p$famille]]))),
    list(
      c("Taux d'épargne brute", ligne_taux),
      c("Capacité de désendettement", ligne_dd),
      c("Seuils de dette", sprintf("%s et %s ans", p$seuil_vigilance, p$seuil_alerte)),
      c("Épargne brute", format_montant(p$epargne_brute, "M€")),
      c("Encours de dette", format_montant(p$encours_dette, "M€")),
      c("Population", format_nombre(p$population))))
  titre <- if (is.null(avant)) paste(p$nom, exercice) else sprintf("%s, de %d à %d", p$nom, annee_avant, exercice)
  list(niveau = max(niv$epargne, niv$dette), titre = titre, lignes = lignes,
       note = if (hors) "Épinglée au bord du graphique (valeur hors échelle)" else "",
       aria = sprintf("%s, épargne brute %s %%, désendettement %s", p$nom, format_nombre(p$taux_epargne, 1),
                      if (negative) "non calculable" else paste(format_nombre(p$desendettement, 1), "ans")))
}

#' Graphe de Klopfer d'un échantillon (SVG)
#'
#' Abscisse : taux d'épargne brute. Ordonnée : capacité de désendettement
#' (années), bornée à BORNE_DESENDETTEMENT ; une bande en haut reçoit les
#' collectivités dont l'épargne brute est nulle ou négative (capacité non
#' calculable). Une seule strate : neuf zones, de la plus saine (épargne
#' au-dessus de 15 %, dette sous le seuil de vigilance, en bas à droite) à
#' la plus tendue, et les médianes de l'échantillon. Plusieurs strates
#' (lecture agrégée) : les seuils de dette diffèrent (départements), le fond
#' ne suit que l'épargne, chaque jeu de seuils de dette a son trait, chaque
#' strate sa forme de point et son point médian ; la couleur d'un point
#' suit son niveau au regard des seuils de sa strate.
#'
#' Lecture animée (`series`) : l'échelle couvre tous les exercices ; chaque
#' élément mobile (.kl-anime) porte ses positions par exercice (data-pos,
#' [x, y, niveau] ou null), les points leurs infobulles (data-infos), et
#' www/sante_comparee.js les déplace d'un exercice à l'autre.
#' Points : classe .cad-point (infobulle de www/analyse_dynamique.js).
#' @param r résultat de ratios_sante() ou ratios_sante_strates()
#' @param exercice exercice affiché
#' @param series NULL, ou ratios_sante_series() (lecture animée)
#' @param depart,annee_depart NULL, ou ratios d'un exercice antérieur et cet
#'   exercice (trajectoires) : une flèche relie la position de départ à celle
#'   de l'exercice affiché, verte si la collectivité passe à un niveau plus
#'   sain, rouge à un niveau plus tendu, grise sinon ; la médiane de chaque
#'   strate a sa propre flèche
#' @param classes NULL, ou classer_trajectoires() (trajectoires) : flèches et
#'   points prennent la couleur de leur groupe, la trajectoire moyenne de
#'   chaque groupe remplace la flèche de la médiane
#' @param noms noms des collectivités : "auto" (jusqu'à 25 points), "tous"
#'   ou "aucun"
#' @keywords internal
graphique_klopfer <- function(r, exercice, series = NULL, depart = NULL, annee_depart = NULL, classes = NULL,
                              noms = "auto") {
  L <- 960; H <- 540
  mg <- c(haut = 14, droite = 22, bas = 48, gauche = 62)
  bande <- 52   # bande « épargne négative »
  x0 <- mg[["gauche"]]; x1 <- L - mg[["droite"]]
  yb0 <- mg[["haut"]]; yb1 <- yb0 + bande
  y0 <- yb1 + 10; y1 <- H - mg[["bas"]]
  esc <- function(t) htmltools::htmlEscape(t)
  esc_a <- function(t) htmltools::htmlEscape(t, attribute = TRUE)
  json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA))
  anime <- length(series) > 1
  trajectoire <- !anime && !is.null(depart)
  annees <- if (anime) as.integer(names(series)) else exercice
  ok <- r[r$statut != "sans_donnees", ]
  tous <- if (anime) do.call(rbind, unname(series)) else if (trajectoire) rbind(r, depart[, names(r)]) else r
  tous <- tous[tous$statut != "sans_donnees", ]
  familles <- intersect(names(STRATES_SANTE), unique(r$famille))
  agrege <- length(familles) > 1
  jeux <- jeux_seuils(r)
  # Abscisse : de quoi voir les seuils, bornée pour les valeurs extrêmes
  tmin <- max(-30, min(c(0, floor(tous$taux_epargne / 5) * 5), na.rm = TRUE))
  tmax <- min(60, max(c(25, ceiling(tous$taux_epargne / 5) * 5), na.rm = TRUE))
  dmax <- BORNE_DESENDETTEMENT
  sx <- function(v) x0 + (x1 - x0) * (pmin(pmax(v, tmin), tmax) - tmin) / (tmax - tmin)
  sy <- function(v) y1 - (y1 - y0) * pmin(pmax(v, 0), dmax) / dmax
  el <- character()
  ajouter <- function(...) el <<- c(el, ...)
  classes <- if (trajectoire) classes
  if (trajectoire) {
    pointes <- c("mieux", "pire", "stable", "mediane", if (!is.null(classes)) paste0("g", seq_len(classes$k)))
    ajouter('<defs>', vapply(pointes, function(k) sprintf(
      '<marker id="kl-pointe-%s" class="kl-pointe kl-pointe--%s" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="%s" markerHeight="%s" orient="auto-start-reverse"><path d="M0,1 L9,5 L0,9 z"/></marker>',
      k, k, if (k == "mediane" || startsWith(k, "g")) 4 else 5, if (k == "mediane" || startsWith(k, "g")) 4 else 5), ""), '</defs>')
  }

  # Zones : somme des niveaux (0 à 4) de l'épargne et de la dette ; en lecture
  # agrégée, l'épargne seule (niveaux 0, 2, 4)
  bt <- c(tmin, SEUILS_TAUX_EPARGNE[["alerte"]], SEUILS_TAUX_EPARGNE[["vigilance"]], tmax)
  bd <- if (agrege) c(0, dmax) else c(0, jeux[[1]]$seuils, dmax)
  ajouter('<g class="kl-zones">')
  for (i in 1:3) for (j in seq_len(length(bd) - 1)) {
    if (bt[i + 1] <= tmin || bt[i] >= tmax) next
    score <- if (agrege) 2L * (3L - i) else (3L - i) + (j - 1L)
    xa <- sx(max(bt[i], tmin)); xb <- sx(min(bt[i + 1], tmax))
    ajouter(sprintf('<rect class="kl-zone kl-zone--%d" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>', score,
                    xa, sy(bd[j + 1]), xb - xa, sy(bd[j]) - sy(bd[j + 1])))
  }
  ajouter(sprintf('<rect class="kl-zone kl-zone--bande" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>', x0, yb0, x1 - x0, yb1 - yb0))
  ajouter('</g>')

  # Axes, graduations, seuils
  ajouter('<g class="kl-axes">')
  for (v in seq(ceiling(tmin / 5) * 5, tmax, by = 5)) {
    ajouter(sprintf('<line class="kl-grille%s" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', if (v == 0) " kl-zero" else "",
                    sx(v), y0, sx(v), y1),
            sprintf('<text class="kl-graduation" x="%.1f" y="%.1f" text-anchor="middle">%s %%</text>', sx(v), y1 + 16, v))
  }
  for (v in seq(0, dmax, by = 5)) {
    ajouter(sprintf('<line class="kl-grille" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', x0, sy(v), x1, sy(v)),
            sprintf('<text class="kl-graduation" x="%.1f" y="%.1f" text-anchor="end">%s</text>', x0 - 6, sy(v) + 4,
                    if (v == dmax) paste0(v, " et +") else v))
  }
  for (s in SEUILS_TAUX_EPARGNE) ajouter(sprintf('<line class="kl-seuil" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', sx(s), y0, sx(s), y1))
  for (k in seq_along(jeux)) for (s in jeux[[k]]$seuils) {
    ajouter(sprintf('<line class="kl-seuil kl-seuil--jeu%d" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', k, x0, sy(s), x1, sy(s)))
    if (agrege) ajouter(sprintf('<text class="kl-seuil-texte kl-seuil-texte--jeu%d" x="%.1f" y="%.1f" text-anchor="end">%s ans</text>',
                                k, x1 - 4, sy(s) - 3, s))
  }
  ajouter(sprintf('<text class="kl-titre-axe" x="%.1f" y="%.1f" text-anchor="middle">Taux d\'épargne brute</text>',
                  (x0 + x1) / 2, H - 8),
          sprintf('<text class="kl-titre-axe" transform="translate(14 %.1f) rotate(-90)" text-anchor="middle">Capacité de désendettement (années)</text>',
                  (y0 + y1) / 2),
          sprintf('<text class="kl-bande-texte" x="%.1f" y="%.1f" text-anchor="end">Épargne négative, désendettement non calculable</text>',
                  x1 - 8, (yb0 + yb1) / 2 + 4))
  # Exercice en filigrane (lecture animée)
  if (anime) ajouter(sprintf('<text class="kl-annee-fond" x="%.1f" y="%.1f" text-anchor="end">%d</text>', x1 - 14, y1 - 16, exercice))
  ajouter('</g>')

  # Positions d'une table de ratios : abscisse, ordonnée (bande répartie
  # verticalement pour limiter les recouvrements), hors échelle
  position <- function(x, jit) {
    negative <- x$statut == "epargne_negative"
    list(cx = sx(x$taux_epargne), cy = ifelse(negative, jit, sy(x$desendettement)),
         hors = (!negative & x$desendettement > dmax) | x$taux_epargne > tmax | x$taux_epargne < tmin)
  }
  jitter_rang <- function(i) (yb0 + 10) + ((i * 0.618) %% 1) * (yb1 - yb0 - 20)
  # Médiane d'un groupe : NULL si moins de 3 collectivités ou médiane infinie
  mediane <- function(x) {
    x <- x[x$statut != "sans_donnees", ]
    if (nrow(x) < 3) return(NULL)
    md <- stats::median(ifelse(x$statut == "epargne_negative", Inf, x$desendettement))
    if (!is.finite(md)) return(NULL)
    c(taux = stats::median(x$taux_epargne), dd = md)
  }
  # Élément mobile : positions par exercice, placé à l'exercice affiché
  ia <- match(exercice, annees)
  mobile <- function(classe, pos, contenu, extra = "") {
    pos <- unname(pos)
    p <- pos[[ia]]
    sprintf('<g class="kl-anime %s%s" data-pos="%s" transform="translate(%.1f %.1f)"%s>%s</g>', classe,
            if (is.null(p)) " kl-absent" else "", esc_a(json(pos)),
            if (is.null(p)) 0 else p[1], if (is.null(p)) 0 else p[2], extra, contenu)
  }

  # Médianes : lignes pour une strate, point médian de chaque strate sinon
  # Flèche d'un point à un autre, raccourcie pour ne pas couvrir les points
  fleche <- function(xa, ya, xb, yb, classe, pointe, marge = rayon_fleche, extra = "") {
    lg <- sqrt((xb - xa)^2 + (yb - ya)^2)
    if (lg < marge + 3) return("")
    xb2 <- xb - (xb - xa) * marge / lg; yb2 <- yb - (yb - ya) * marge / lg
    sprintf('<line class="kl-fleche %s" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" marker-end="url(#kl-pointe-%s)"%s/>',
            classe, xa, ya, xb2, yb2, pointe, extra)
  }
  rayon_fleche <- 6
  if (trajectoire && is.null(classes)) {
    ajouter('<g class="kl-medianes-trajet">')
    for (f in familles) {
      va <- mediane(depart[depart$famille == f, ]); vb <- mediane(r[r$famille == f, ])
      if (is.null(va) || is.null(vb)) next
      ajouter(sprintf('<circle class="kl-depart-mediane" cx="%.1f" cy="%.1f" r="3.5"/>', sx(va[["taux"]]), sy(va[["dd"]])),
              fleche(sx(va[["taux"]]), sy(va[["dd"]]), sx(vb[["taux"]]), sy(vb[["dd"]]), "kl-fleche-mediane", "mediane", 10))
      if (!agrege) ajouter(sprintf('<g class="kl-median"><title>%s</title>%s</g>',
                                   esc(sprintf("Médiane de l'échantillon, épargne brute de %s %% à %s %%, désendettement de %s à %s ans",
                                               format_nombre(va[["taux"]], 1), format_nombre(vb[["taux"]], 1),
                                               format_nombre(va[["dd"]], 1), format_nombre(vb[["dd"]], 1))),
                                   forme_point("rond", sx(vb[["taux"]]), sy(vb[["dd"]]), 8.5, "kl-point-median")))
    }
    ajouter('</g>')
  }
  if (!agrege && !trajectoire) {
    if (!anime) {
      b <- bilan_sante(r)
      if (b$n >= 3 && is.finite(b$mediane_dd)) {
        ajouter(sprintf('<line class="kl-mediane" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', sx(b$mediane_taux), y0, sx(b$mediane_taux), y1),
                sprintf('<line class="kl-mediane" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', x0, sy(b$mediane_dd), x1, sy(b$mediane_dd)),
                sprintf('<text class="kl-mediane-texte" x="%.1f" y="%.1f">médianes</text>', sx(b$mediane_taux) + 4, y0 + 12))
      }
    } else {
      m <- lapply(series, mediane)
      ajouter(mobile("kl-mediane-v", lapply(m, function(v) if (is.null(v)) NULL else round(c(sx(v[["taux"]]), 0), 1)),
                     sprintf('<line class="kl-mediane" x1="0" y1="%.1f" x2="0" y2="%.1f"/><text class="kl-mediane-texte" x="4" y="%.1f">médianes</text>',
                             y0, y1, y0 + 12)),
              mobile("kl-mediane-h", lapply(m, function(v) if (is.null(v)) NULL else round(c(0, sy(v[["dd"]])), 1)),
                     sprintf('<line class="kl-mediane" x1="%.1f" y1="0" x2="%.1f" y2="0"/>', x0, x1)))
    }
  }

  # Points : les plus peuplées dessous
  n <- nrow(ok)
  n_max <- if (anime) max(vapply(series, function(x) sum(x$statut != "sans_donnees"), 0L)) else n
  rayon <- if (n_max > 300) 3.2 else if (n_max > 80) 4.2 else 5.5
  etiquetter <- n_max > 0 && switch(noms, tous = TRUE, aucun = FALSE, n_max <= SEUIL_NOMS_SANTE)
  court <- function(nom) ifelse(nchar(nom) > 14, paste0(substr(nom, 1, 13), "…"), nom)
  ajouter('<g class="cad-points kl-points">')
  if (!anime) {
    pop <- ifelse(is.na(ok$population), 0, ok$population)
    neg <- which(ok$statut == "epargne_negative")
    jitter <- numeric(n)
    if (trajectoire) jitter <- jitter_rang(match(ok$siren, r$siren))
    else if (length(neg)) jitter[neg] <- jitter_rang(seq_along(neg))
    pos <- position(ok, jitter)
    if (trajectoire) {
      # Départ de chaque collectivité présente aux deux exercices
      d <- depart[match(ok$siren, depart$siren), ]
      present <- !is.na(d$statut) & d$statut != "sans_donnees"
      pd <- position(d, jitter_rang(match(ok$siren, r$siren)))
      niv_a <- niveau_sante(d$taux_epargne, d$desendettement, d$seuil_vigilance, d$seuil_alerte)
      niv_b <- niveau_sante(ok$taux_epargne, ok$desendettement, ok$seuil_vigilance, ok$seuil_alerte)
      sens <- sign(pmax(niv_b$epargne, niv_b$dette) - pmax(niv_a$epargne, niv_a$dette))
      groupe <- if (is.null(classes)) rep(NA_integer_, n) else classes$groupes$groupe[match(ok$siren, classes$groupes$siren)]
      ajouter('<g class="kl-fleches" aria-hidden="true">')
      for (k in order(-pop)) {
        if (!present[k]) next
        cl <- if (!is.null(classes)) { if (is.na(groupe[k])) "stable" else paste0("g", groupe[k]) }
              else c("-1" = "mieux", "1" = "pire", "0" = "stable")[[as.character(sens[k])]]
        ajouter(sprintf('<circle class="kl-depart" data-code="%s" cx="%.1f" cy="%.1f" r="2"/>', esc_a(ok$siren[k]), pd$cx[k], pd$cy[k]),
                fleche(pd$cx[k], pd$cy[k], pos$cx[k], pos$cy[k], paste0("kl-fleche--", cl), cl, rayon + 1.5,
                       sprintf(' data-code="%s"', esc_a(ok$siren[k]))))
      }
      ajouter('</g>')
    }
    for (k in order(-pop)) {
      p <- ok[k, ]
      inf <- if (trajectoire && present[k]) kl_infos_point(p, exercice, agrege, pos$hors[k], d[k, ], annee_depart)
             else kl_infos_point(p, exercice, agrege, pos$hors[k])
      couleur <- inf$niveau
      if (!is.null(classes)) {
        couleur <- if (is.na(groupe[k])) "nc" else paste0("g", groupe[k])
        inf$lignes <- c(inf$lignes, list(c("Groupe", if (is.na(groupe[k])) "non classée (comptes manquants)" else paste("Groupe", groupe[k]))))
      }
      ajouter(sprintf('<g class="cad-point kl-point kl-point--%s" data-code="%s" data-titre="%s" data-lignes="%s" data-note="%s" aria-label="%s" tabindex="0">',
                      couleur, esc_a(p$siren), esc_a(inf$titre), esc_a(json(inf$lignes)), esc_a(inf$note), esc_a(inf$aria)),
              forme_point(if (agrege) FORMES_STRATES[[p$famille]] else "rond", pos$cx[k], pos$cy[k], rayon), '</g>')
    }
  } else {
    # Toutes les collectivités de l'échantillon, présentes ou non à chaque
    # exercice ; rang fixe dans la bande d'épargne négative
    pop <- ifelse(is.na(r$population), 0, r$population)
    rang <- seq_len(nrow(r))
    pos_series <- lapply(series, function(x) {
      x <- x[match(r$siren, x$siren), ]
      c(position(x, jitter_rang(rang)), list(x = x))
    })
    etiquettes <- character()
    for (k in order(-pop)) {
      pos <- list(); infos <- list()
      for (a in names(series)) {
        ps <- pos_series[[a]]
        p <- ps$x[k, ]
        if (is.na(p$statut) || p$statut == "sans_donnees") { pos[a] <- list(NULL); infos[a] <- list(NULL); next }
        inf <- kl_infos_point(p, as.integer(a), agrege, ps$hors[k])
        pos[[a]] <- c(round(ps$cx[k], 1), round(ps$cy[k], 1), inf$niveau)
        infos[[a]] <- list(t = inf$titre, l = inf$lignes, n = inf$note, a = inf$aria)
      }
      pos <- unname(pos); infos <- unname(infos)
      inf <- infos[[ia]] %||% list(t = paste(r$nom[k], exercice), l = list(), n = "", a = r$nom[k])
      niveau <- if (is.null(pos[[ia]])) 0 else pos[[ia]][3]
      ajouter(mobile(sprintf("cad-point kl-point kl-point--%d", niveau), pos,
                     forme_point(if (agrege) FORMES_STRATES[[r$famille[k]]] else "rond", 0, 0, rayon),
                     sprintf(' data-code="%s" data-titre="%s" data-lignes="%s" data-note="%s" data-infos="%s" aria-label="%s" tabindex="0"',
                             esc_a(r$siren[k]), esc_a(inf$t), esc_a(json(inf$l)), esc_a(inf$n), esc_a(json(infos)), esc_a(inf$a))))
      if (etiquetter) etiquettes <- c(etiquettes, mobile(
        "kl-etiquette-anime", lapply(pos, function(v) if (is.null(v)) NULL else v[1:2]),
        sprintf('<text class="cad-etiquette" x="%.1f" y="3.5">%s</text>', rayon + 3, esc(court(r$nom[k])))))
    }
  }
  ajouter('</g>')
  # Trajectoire moyenne de chaque groupe, au-dessus des points
  if (!is.null(classes)) {
    ajouter('<g class="kl-centres">')
    for (g in seq_len(classes$k)) {
      cg <- classes$centres[[g]]
      xs <- sx(cg$taux); ys <- sy(cg$dd)
      m <- length(xs)
      titre <- sprintf("Groupe %d, trajectoire moyenne de %d collectivités, épargne brute de %s %% à %s %%, désendettement de %s à %s ans",
                       g, classes$effectifs[g], format_nombre(cg$taux[1], 1), format_nombre(cg$taux[m], 1),
                       format_nombre(cg$dd[1], 1), format_nombre(cg$dd[m], 1))
      # Dernier segment raccourci pour la pointe
      lg <- sqrt((xs[m] - xs[m - 1])^2 + (ys[m] - ys[m - 1])^2)
      if (m > 1 && lg > 6) { xs[m] <- xs[m] - (xs[m] - xs[m - 1]) * 4 / lg; ys[m] <- ys[m] - (ys[m] - ys[m - 1]) * 4 / lg }
      ajouter(sprintf('<g class="kl-centre kl-centre--g%d"><title>%s</title><polyline class="kl-centre-fond" points="%s"/><polyline class="kl-centre-trait" points="%s" marker-end="url(#kl-pointe-g%d)"/><circle class="kl-centre-depart" cx="%.1f" cy="%.1f" r="4"/><text class="kl-centre-numero" x="%.1f" y="%.1f">%d</text></g>',
                      g, esc(titre), paste(sprintf("%.1f,%.1f", xs, ys), collapse = " "),
                      paste(sprintf("%.1f,%.1f", xs, ys), collapse = " "), g, xs[1], ys[1], xs[1] - 4, ys[1] - 8, g))
    }
    ajouter('</g>')
  }
  # Point médian de chaque strate (lecture agrégée)
  if (agrege && is.null(classes)) {
    ajouter('<g class="kl-medianes">')
    for (f in familles) {
      titre <- function(v) sprintf("Médiane des %s, épargne brute %s %%, désendettement %s ans", tolower(STRATES_SANTE[[f]]),
                                   format_nombre(v[["taux"]], 1), format_nombre(v[["dd"]], 1))
      aria <- esc_a(paste("Médiane des", tolower(STRATES_SANTE[[f]])))
      if (!anime) {
        v <- mediane(ok[ok$famille == f, ])
        if (is.null(v)) next
        if (trajectoire) {
          va <- mediane(depart[depart$famille == f, ])
          if (!is.null(va)) titre <- function(v) sprintf(
            "Médiane des %s, épargne brute de %s %% à %s %%, désendettement de %s à %s ans", tolower(STRATES_SANTE[[f]]),
            format_nombre(va[["taux"]], 1), format_nombre(v[["taux"]], 1), format_nombre(va[["dd"]], 1), format_nombre(v[["dd"]], 1))
        }
        # Repérée par sa forme (légende), le nom au survol
        ajouter(sprintf('<g class="kl-median" aria-label="%s"><title>%s</title>%s</g>', aria, esc(titre(v)),
                        forme_point(FORMES_STRATES[[f]], sx(v[["taux"]]), sy(v[["dd"]]), 8.5, "kl-point-median")))
      } else {
        m <- lapply(series, function(x) mediane(x[x$famille == f, ]))
        if (all(vapply(m, is.null, TRUE))) next
        v <- m[[ia]]
        ajouter(mobile("kl-median", unname(lapply(m, function(v) if (is.null(v)) NULL else round(c(sx(v[["taux"]]), sy(v[["dd"]])), 1))),
                       sprintf('<title>%s</title>%s', if (is.null(v)) "" else esc(titre(v)),
                               forme_point(FORMES_STRATES[[f]], 0, 0, 8.5, "kl-point-median")),
                       sprintf(' aria-label="%s"', aria)))
      }
    }
    ajouter('</g>')
  }
  # Noms des collectivités quand elles sont peu nombreuses
  if (!anime && etiquetter) {
    pts <- data.frame(cx = pos$cx, cy = pos$cy, r = rayon, texte = ok$nom, court = court(ok$nom))
    etiq <- placer_etiquettes(pts, c(x0, x1, yb0, y1), taille = 10.5)
    ajouter('<g class="cad-etiquettes kl-etiquettes" aria-hidden="true">')
    for (k in seq_len(nrow(etiq))) {
      e <- etiq[k, ]
      if (e$rappel) ajouter(sprintf('<line class="cad-rappel" x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>', e$lx1, e$ly1, e$lx2, e$ly2))
      ajouter(sprintf('<text class="cad-etiquette" x="%.1f" y="%.1f">%s</text>', e$x, e$y + e$h - 2.5, esc(e$texte)))
    }
    ajouter('</g>')
  }
  if (anime && etiquetter) ajouter('<g class="cad-etiquettes kl-etiquettes" aria-hidden="true">', etiquettes, '</g>')
  shiny::HTML(sprintf(
    '<svg class="cad-svg kl-svg%s" viewBox="0 0 %d %d" role="img" aria-label="%s"%s>%s</svg>',
    if (anime) " kl-svg--anime" else "", L, H,
    esc(if (anime) sprintf("Taux d'épargne brute et capacité de désendettement de %d collectivités, de %d à %d", nrow(r), min(annees), max(annees))
        else if (trajectoire) sprintf("Évolution du taux d'épargne brute et de la capacité de désendettement de %d collectivités, de %d à %d", n, annee_depart, exercice)
        else sprintf("Taux d'épargne brute et capacité de désendettement de %d collectivités en %d", n, exercice)),
    if (anime) sprintf(' data-annees="%s"', esc_a(json(annees))) else "",
    paste(el, collapse = "")))
}

# ---- Classification des trajectoires ----

# Nombre de groupes proposés
GROUPES_SANTE <- 2:6

#' Classe les collectivités selon leur trajectoire (k-means)
#'
#' Chaque collectivité est décrite par son taux d'épargne brute et sa
#' capacité de désendettement à chaque exercice de la période (bornée à
#' BORNE_DESENDETTEMENT ; une épargne nulle ou négative compte pour la
#' borne). Les deux ratios sont centrés et réduits sur l'ensemble des
#' valeurs, ce qui garde l'écart entre exercices : deux collectivités sont
#' proches si elles ont eu des niveaux voisins chaque année. Les k-means
#' (25 départs, graine fixe : même résultat à chaque calcul) forment k
#' groupes, numérotés du plus sain au plus tendu (épargne moyenne de la
#' période, décroissante). Les collectivités sans comptes publiés à l'un des
#' exercices ne sont pas classées.
#'
#' @param series ratios_sante_series() de la période, ordre chronologique
#' @param k nombre de groupes (réduit si l'échantillon est trop petit ou
#'   compte moins de trajectoires distinctes)
#' @return NULL si moins de trois collectivités classables, sinon
#'   list(groupes = data.frame(siren, groupe), centres = liste par groupe de
#'   data.frame(annee, taux, dd), effectifs, k, annees, non_classees)
#' @keywords internal
classer_trajectoires <- function(series, k = 4) {
  annees <- as.integer(names(series))
  ref <- series[[1]]
  lire <- function(x, champ) x[[champ]][match(ref$siren, x$siren)]
  statut <- sapply(series, lire, champ = "statut")
  taux <- sapply(series, lire, champ = "taux_epargne")
  dd <- sapply(series, lire, champ = "desendettement")
  if (is.null(dim(taux))) return(NULL)
  dd <- ifelse(statut == "epargne_negative", BORNE_DESENDETTEMENT, pmin(dd, BORNE_DESENDETTEMENT))
  # Taux d'épargne borné comme l'abscisse du graphique
  taux <- pmin(pmax(taux, -30), 60)
  complet <- rowSums(is.na(statut) | statut == "sans_donnees" | is.na(taux) | is.na(dd)) == 0
  n <- sum(complet)
  if (n < 3) return(NULL)
  k <- max(2L, min(as.integer(k), n - 1L))
  tx <- taux[complet, , drop = FALSE]; dx <- dd[complet, , drop = FALSE]
  reduire <- function(m) { s <- stats::sd(as.vector(m)); (m - mean(m)) / if (is.na(s) || s == 0) 1 else s }
  x <- cbind(reduire(tx), reduire(dx))
  # Pas plus de groupes que de trajectoires distinctes
  distinctes <- nrow(unique(round(x, 8)))
  if (distinctes < 2) return(NULL)
  k <- min(k, distinctes)
  # Graine fixe sans toucher au générateur de la session
  if (exists(".Random.seed", envir = globalenv())) {
    ancienne <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", ancienne, envir = globalenv()))
  } else on.exit(rm(".Random.seed", envir = globalenv()))
  set.seed(20261119)
  km <- stats::kmeans(x, centers = k, nstart = 25, iter.max = 50)
  # Numérotation du plus sain au plus tendu
  ordre <- order(-tapply(rowMeans(tx), km$cluster, mean))
  groupe <- match(km$cluster, ordre)
  centres <- lapply(seq_len(k), function(g) data.frame(
    annee = annees, taux = colMeans(tx[groupe == g, , drop = FALSE]), dd = colMeans(dx[groupe == g, , drop = FALSE])))
  list(groupes = data.frame(siren = ref$siren[complet], groupe = groupe, stringsAsFactors = FALSE),
       centres = centres, effectifs = tabulate(groupe, k), k = k, annees = annees,
       non_classees = sum(!complet))
}

# ---- Échantillon de plusieurs strates (lecture agrégée) ----

# Libellés des strates, dans l'ordre d'affichage
STRATES_SANTE <- c(communes = "Communes", gfp = "Intercommunalités", departements = "Départements", regions = "Régions")
# Territoires, dans l'ordre d'affichage ; chacun proposé si une strate cochée le propose
ORDRE_TERRITOIRES_SANTE <- c("france", "hexagone", "hexagone_corse", "outremer_seul", "gfp", "departement", "region", "choix")

#' Territoires proposés pour un ensemble de strates
#' @keywords internal
territoires_strates <- function(familles) {
  t <- unlist(unname(TERRITOIRES_SANTE[familles]))
  t <- t[!duplicated(names(t))]
  t[intersect(ORDRE_TERRITOIRES_SANTE, names(t))]
}

#' Collectivité de rattachement selon le territoire choisi
#'
#' Pour « même région », le SIREN de la région de chaque collectivité (la
#' région elle-même pour une région) ; idem pour « même département » (aucun
#' pour une région) et « même interco » (l'interco elle-même, ou celle d'une
#' commune).
#' @keywords internal
rattachement_territoire <- function(x, mode) {
  f <- x$famille_dgfip
  switch(mode,
         region = ifelse(f == "regions", x$siren, x$siren_reg),
         departement = ifelse(f == "regions", NA_character_, ifelse(f == "departements", x$siren, x$siren_dep)),
         gfp = ifelse(f == "gfp", x$siren, ifelse(f == "communes", x$siren_gfp, NA_character_)),
         rep(NA_character_, nrow(x)))
}

#' Compose un échantillon d'une ou plusieurs strates
#'
#' @param familles strates retenues (communes, gfp, departements, regions)
#' @param tranches tranches de population, en clés "famille:code" (une
#'   strate sans tranche cochée les garde toutes)
#' @param natures natures juridiques des intercommunalités
#' @param mode,valeur territoire (clé de territoires_strates()) et SIREN
#' @param ajouts,retraits SIREN ajoutés ou retirés à la main
#' @return lignes du référentiel (colonne origine), population décroissante
#' @keywords internal
composer_echantillon_strates <- function(ref, familles, tranches = character(), mode = "france", valeur = NULL,
                                         ajouts = character(), retraits = character(), natures = character()) {
  morceaux <- lapply(familles, function(f) {
    tr <- sub(paste0("^", f, ":"), "", tranches[startsWith(tranches, paste0(f, ":"))])
    m <- if (mode %in% c("france", "hexagone", "hexagone_corse", "outremer_seul", "choix")) mode else "france"
    composer_echantillon(ref, f, tr, m, natures = if (f == "gfp") natures else character())
  })
  e <- do.call(rbind, morceaux)
  if (mode %in% c("region", "departement", "gfp")) {
    r <- rattachement_territoire(e, mode)
    choisi <- !is.null(valeur) && nzchar(valeur)
    e <- e[choisi & !is.na(r) & r %in% valeur, , drop = FALSE]
  }
  plus <- ref[ref$siren %in% setdiff(ajouts, e$siren) & ref$famille_dgfip %in% familles, , drop = FALSE]
  if (nrow(plus) > 0) {
    plus$origine <- "ajout"
    e <- rbind(e, plus[, names(e)])
  }
  e$origine[e$siren %in% ajouts] <- "ajout"
  e <- e[!e$siren %in% retraits, , drop = FALSE]
  e[order(-e$population), , drop = FALSE]
}
