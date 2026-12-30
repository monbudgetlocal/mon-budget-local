# Cadrans des dépenses et des recettes réelles de fonctionnement, et des
# dépenses réelles d'investissement : commandes,
# cartes et textes, utilisés par les analyses d'échantillon du mode
# exploration (R/mod_echantillon_dynamique.R). Calculs : R/cadran.R ;
# graphique : R/graphique_cadran.R.

SENS_CADRAN <- list(
  depenses = list(titre = "Dépenses réelles de fonctionnement", total = "DRF",
                  question = "Quels postes pèsent le plus et lesquels font dériver les dépenses ?"),
  recettes = list(titre = "Recettes réelles de fonctionnement", total = "RRF",
                  question = "Quels postes pèsent le plus et lesquels portent ou freinent les recettes ?"),
  investissement = list(titre = "Dépenses réelles d'investissement", total = "DRI",
                        question = "Quels postes pèsent le plus et lesquels font varier l'investissement ?")
)
# Cadrans de chaque section
SENS_SECTION <- list(fonctionnement = c("depenses", "recettes"), investissement = "investissement")
SEUILS_CADRAN <- c(`0` = "Aucun", `0.005` = "0,5 %", `0.01` = "1 %", `0.02` = "2 %", `0.05` = "5 %")

#' État initial d'un cadran (exercices M57 disponibles `ex`)
#' @keywords internal
cad_etat_initial <- function(ex, debut = if (length(ex) > 0) min(ex), axe = "nature", section = "fonctionnement") {
  invest <- identical(section, "investissement")
  # Investissement : bornes lissées par défaut (dépenses très irrégulières
  # d'une année à l'autre)
  list(debut = debut, fin = if (length(ex) > 0) max(ex), section = section,
       hypothese = if (invest) PERIMETRE_INVESTISSEMENT_DEFAUT else "H2", taux = "taux", lisser = invest, seuil = 0.01, etiquettes = "code",
       maille = "chapitre", filtre = list(), axe = axe, nature = "",
       pilote = FALSE, niveaux = names(NIVEAUX_PILOTABILITE))
}

#' Observateurs des commandes de chaque cadran (période, retraitements, taux,
#' lissage, étiquettes, seuil, maille, descente, pilotabilité)
#' @param etat reactiveValues, un état par sens (voir etat_initial)
#' @param montants_de function(sens) → montants agrégés du cadran (pour
#'   sauter les mailles qui ne détaillent rien)
#' @keywords internal
cad_observer_commandes <- function(input, etat, montants_de, sens_vus = names(SENS_CADRAN)) {
  lapply(sens_vus, function(sens) {
    entree <- function(champ) input[[paste0(champ, "_", sens)]]
    # Remplace des champs de l'état du cadran (sans fusion récursive des listes)
    modifier <- function(...) {
      p <- etat[[sens]]
      v <- list(...)
      for (n in names(v)) p[n] <- list(v[[n]])
      etat[[sens]] <- p
    }
    shiny::observeEvent(entree("debut"), {
      v <- as.integer(entree("debut")); p <- etat[[sens]]
      if (!is.na(v) && !is.null(p$fin) && v < p$fin) modifier(debut = v)
    })
    shiny::observeEvent(entree("fin"), {
      v <- as.integer(entree("fin")); p <- etat[[sens]]
      if (!is.na(v) && !is.null(p$debut) && v > p$debut) modifier(fin = v)
    })
    possibles <- if (sens == "investissement") names(PERIMETRES_INVESTISSEMENT) else names(KLOPFER_M57)
    shiny::observeEvent(entree("hypothese"), if (entree("hypothese") %in% possibles) modifier(hypothese = entree("hypothese")))
    shiny::observeEvent(entree("taux"), if (entree("taux") %in% c("taux", "tcam")) modifier(taux = entree("taux")))
    shiny::observeEvent(entree("lisser"), modifier(lisser = !isTRUE(etat[[sens]]$lisser)))
    shiny::observeEvent(entree("etiquettes"), if (entree("etiquettes") %in% c("code", "libelle")) modifier(etiquettes = entree("etiquettes")))
    shiny::observeEvent(entree("seuil"), {
      v <- suppressWarnings(as.numeric(entree("seuil")))
      if (!is.na(v) && v >= 0 && v < 1) modifier(seuil = v)
    })
    shiny::observeEvent(entree("maille"), {
      m <- entree("maille")
      mailles <- names(mailles_axe(etat[[sens]]$axe))
      shiny::req(m %in% mailles)
      rang <- match(m, mailles)
      # On ne garde que les descentes faites à une maille plus large
      garde <- Filter(function(f) match(f$maille, mailles) < rang, etat[[sens]]$filtre)
      modifier(maille = m, filtre = garde)
    })
    shiny::observeEvent(entree("creuser"), {
      code <- as.character(entree("creuser"))
      p <- etat[[sens]]
      suivante <- maille_suivante(p$maille, p$axe)
      shiny::req(suivante, nzchar(code), code != "Autres")
      filtre <- c(p$filtre, list(list(maille = p$maille, code = code, libelle = libelle_poste(code, p$maille, axe = p$axe))))
      # Sauter les mailles qui ne détaillent rien (chapitre 65 → « 65 » seul)
      suivante <- maille_utile(montants_de(sens), filtre, suivante, p$axe)
      modifier(maille = suivante, filtre = filtre)
    })
    # Croisement (axe fonction) : chapitre de nature retenu, "" pour tous
    shiny::observeEvent(entree("nature"), modifier(nature = as.character(entree("nature"))))
    shiny::observeEvent(entree("pilote"), modifier(pilote = !isTRUE(etat[[sens]]$pilote)))
    shiny::observeEvent(entree("niveau"), {
      k <- entree("niveau")
      shiny::req(k %in% names(NIVEAUX_PILOTABILITE))
      n <- etat[[sens]]$niveaux
      n <- if (k %in% n) setdiff(n, k) else c(n, k)
      # Au moins un niveau retenu ; ordre canonique
      if (length(n) > 0) modifier(niveaux = intersect(names(NIVEAUX_PILOTABILITE), n))
    })
    shiny::observeEvent(entree("remonter"), {
      k <- as.integer(entree("remonter"))
      f <- etat[[sens]]$filtre
      shiny::req(!is.na(k), k >= 0, k < length(f))
      modifier(maille = f[[k + 1]]$maille, filtre = utils::head(f, k))
    })
  })
}

#' Sélecteurs d'un cadran (période, retraitements, taux, seuil, lissage)
#' @param p état du cadran ; @param exercices exercices M57 disponibles
#' @param natures axe fonction : chapitres de nature proposés au croisement
#'   (natures_presentes()), NULL sinon
#' @keywords internal
cad_commandes <- function(p, sens, ns, exercices, natures = NULL) {
  champ <- function(nom) paste0(nom, "_", sens)
  choix_annee <- function(nom, valeur, possibles) {
    shiny::tags$select(
      class = "cad-select", `aria-label` = if (nom == "debut") "Année de départ" else "Année d'arrivée",
      onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns(champ(nom))),
      lapply(possibles, function(a) shiny::tags$option(value = a, selected = if (a == valeur) NA, a))
    )
  }
  lissage_possible <- (p$fin - p$debut) >= 3
  shiny::div(
    class = "cad-commandes",
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Période (M57)"),
               choix_annee("debut", p$debut, exercices[exercices < p$fin]),
               shiny::span("→"),
               choix_annee("fin", p$fin, exercices[exercices > p$debut])),
    if (sens == "investissement") shiny::div(
      class = "cad-commande", title = paste(
        "Équipement : dépenses d'équipement et subventions d'équipement versées.",
        "Hors dette : toutes les dépenses d'investissement hors remboursement d'emprunts (définition OFGL).",
        "Avec la dette : plus le capital remboursé, hors gestion active de la dette."),
      shiny::span(class = "cad-commande-libelle", "Périmètre"),
      rd_interrupteur(ns, champ("hypothese"), PERIMETRES_INVESTISSEMENT, p$hypothese,
                      "Périmètre des dépenses d'investissement", classe = "mbl-segments cad-segments"))
    else shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Retraitements Klopfer"),
               rd_interrupteur(ns, champ("hypothese"), stats::setNames(names(KLOPFER_M57), names(KLOPFER_M57)), p$hypothese,
                               "Hypothèse de retraitement", classe = "mbl-segments cad-segments")),
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Évolution"),
               rd_interrupteur(ns, champ("taux"), c(taux = "Cumulée", tcam = "Annuelle moyenne"), p$taux,
                               "Taux d'évolution", classe = "mbl-segments cad-segments")),
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Regrouper sous"),
               shiny::tags$select(
                 class = "cad-select", `aria-label` = "Seuil de regroupement en « Autres »",
                 onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns(champ("seuil"))),
                 lapply(names(SEUILS_CADRAN), function(v) shiny::tags$option(
                   value = v, selected = if (isTRUE(all.equal(as.numeric(v), p$seuil))) NA, SEUILS_CADRAN[[v]])))),
    shiny::tags$button(
      type = "button", class = paste("cad-bascule", if (isTRUE(p$lisser) && lissage_possible) "actif"),
      `aria-pressed` = if (isTRUE(p$lisser) && lissage_possible) "true" else "false",
      disabled = if (!lissage_possible) NA,
      title = if (lissage_possible) "Moyenne des deux premières années contre moyenne des deux dernières"
              else "Lissage possible sur une période d'au moins quatre exercices",
      onclick = ve_js(ns, champ("lisser"), "Math.random()"),
      "Lisser les bornes"),
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Étiquettes"),
               rd_interrupteur(ns, champ("etiquettes"), c(code = "Code", libelle = "Code + libellé"), p$etiquettes %||% "code",
                               "Texte des étiquettes", classe = "mbl-segments cad-segments")),
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Maille"),
               rd_interrupteur(ns, champ("maille"), mailles_axe(p$axe %||% "nature"), p$maille, "Maille d'agrégation",
                               classe = "mbl-segments cad-segments cad-segments--maille")),
    if (!is.null(natures)) shiny::div(
      class = "cad-commande cad-commande--nature",
      shiny::span(class = "cad-commande-libelle", "Nature"),
      shiny::tags$select(
        class = paste("cad-select cad-select--nature", if (nzchar(p$nature %||% "")) "actif"),
        `aria-label` = "Croisement : restreindre à un chapitre de nature",
        title = "Croisement nature × fonction : ne garder qu'un chapitre de nature",
        onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns(champ("nature"))),
        shiny::tags$option(value = "", selected = if (!nzchar(p$nature %||% "")) NA, "Tous les chapitres"),
        lapply(names(natures), function(k) shiny::tags$option(
          value = k, selected = if (identical(k, p$nature)) NA, natures[[k]]))))
  )
}

#' Commandes de pilotabilité d'un cadran : activation, niveaux affichés,
#' accès à la table
#' @param n_choix nombre de choix de l'utilisateur dans la table
#' @keywords internal
cad_pilotage <- function(p, sens, ns, n_choix = 0, table = TRUE) {
  actif <- isTRUE(p$pilote)
  champ <- function(nom) paste0(nom, "_", sens)
  bouton_table <- if (table) shiny::tags$button(
    type = "button", class = "cad-pil-ouvrir", `data-pil-ouvrir` = ns("pil_zoom"),
    onclick = sprintf("Shiny.setInputValue('%s', '%s')", ns("pil_sens"), sens),
    mbl_icon("list"), "Table de pilotabilité",
    if (n_choix > 0) shiny::span(class = "cad-pil-compte", title = "Choix modifiés par rapport à la table par défaut", n_choix))
  shiny::div(
    class = paste("cad-pilotage", if (actif) "cad-pilotage--actif"),
    shiny::tags$button(
      type = "button", class = paste("cad-bascule", if (actif) "actif"), `aria-pressed` = if (actif) "true" else "false",
      title = "Distinguer les postes subis, pilotables avec inertie et pilotables à court terme",
      onclick = ve_js(ns, champ("pilote"), "Math.random()"), "Pilotabilité"),
    if (actif) shiny::div(
      class = "cad-pil-niveaux", role = "group", `aria-label` = "Niveaux de pilotabilité affichés",
      lapply(names(NIVEAUX_PILOTABILITE), function(k) {
        coche <- k %in% p$niveaux
        shiny::tags$button(
          type = "button", class = paste0("cad-pil-niveau cad-pil--", k, if (coche) " actif"),
          `aria-pressed` = if (coche) "true" else "false",
          disabled = if (coche && length(p$niveaux) == 1) NA,
          title = if (coche && length(p$niveaux) == 1) "Au moins un niveau reste affiché",
          onclick = ve_js(ns, champ("niveau"), sprintf("'%s'", k)),
          shiny::span(class = paste0("cad-pil-pastille cad-pil--", k)), NIVEAUX_PILOTABILITE[[k]])
      })),
    bouton_table
  )
}

#' Une carte de cadran (dépenses ou recettes)
#' @keywords internal
#' @param options réglages du mode Explorateur·ice : table_pil (bouton de
#'   la table de pilotabilité, TRUE), source (texte de la ligne source),
#'   par_ct (function(code) → JavaScript de la vue par collectivité),
#'   resume (complément du résumé), precautions (précautions de la Dirfi en
#'   plus)
cad_carte <- function(d, sens, p, ns, exercices, n_choix = 0, options = list()) {
  def <- SENS_CADRAN[[sens]]
  maille <- p$maille
  filtre <- p$filtre
  axe <- p$axe %||% "nature"
  par_fonction <- identical(axe, "fonction")
  nature <- if (par_fonction) p$nature %||% "" else ""
  racine <- if (nzchar(nature)) sprintf("Toutes les %s du chapitre %s", def$total, nature) else paste("Toutes les", def$total)
  # Total de référence des parts (restreint au chapitre en cas de croisement)
  total_vu <- total_affiche(def$total, nature)
  au_plus_fin <- is.null(maille_suivante(maille, axe))
  onclick <- if (!au_plus_fin) function(code) ve_js(ns, paste0("creuser_", sens), sprintf("'%s'", code))
  annees <- attr(d, "annees")
  periode <- sprintf("%s → %s", paste(annees$depart, collapse = "-"), paste(annees$arrivee, collapse = "-"))

  fil <- shiny::tags$nav(
    class = "cad-fil", `aria-label` = "Niveau affiché",
    if (length(filtre) == 0) shiny::span(class = "cad-fil-actuel", racine)
    else shiny::tags$button(type = "button", class = "cad-fil-lien", `data-retour` = filtre[[1]]$code,
                            onclick = ve_js(ns, paste0("remonter_", sens), "0"), racine),
    lapply(seq_along(filtre), function(i) {
      f <- filtre[[i]]
      texte <- paste(f$code, f$libelle)
      shiny::tagList(
        shiny::span(class = "cad-fil-sep", "›"),
        if (i == length(filtre)) shiny::span(class = "cad-fil-actuel", texte)
        else shiny::tags$button(type = "button", class = "cad-fil-lien", `data-retour` = filtre[[i + 1]]$code,
                                onclick = ve_js(ns, paste0("remonter_", sens), i), texte)
      )
    })
  )

  shiny::div(
    class = paste0("ve-carte sf-carte cad-carte cad-carte--", sens), `data-sens` = sens,
    shiny::div(class = "ve-carte-actions", comprendre(cad_aide(def$total), cad_dirfi(d, sens, p, options$precautions, options$a_voir))),
    shiny::tags$h3(class = "ve-titre", def$titre),
    shiny::tags$p(class = "ve-question", def$question),
    cad_commandes(p, sens, ns, exercices, natures = if (par_fonction) options$natures %||% character()),
    if (!par_fonction && sens != "investissement") cad_pilotage(p, sens, ns, n_choix, table = !identical(options$table_pil, FALSE)),
    fil,
    shiny::p(class = "cad-resume", shiny::HTML(sprintf(
      "%s%s %s : %s → %s, soit <strong>%s</strong>%s",
      def$total, if (nzchar(nature)) paste0(" du chapitre ", htmltools::htmlEscape(nature)) else "", periode, format_montant(attr(d, "total0"), "M€"), format_montant(attr(d, "total1"), "M€"),
      pct_signe(if (p$taux == "tcam") attr(d, "tcam_total") else attr(d, "taux_total")),
      if (p$taux == "tcam") " par an" else "")), options$resume),
    if (isTRUE(p$pilote)) barre_pilotabilite(
      d, def$total,
      perimetre = if (length(filtre) > 0) sprintf("« %s %s »", filtre[[length(filtre)]]$code, filtre[[length(filtre)]]$libelle)),
    legende_cadran(sens, total_vu, p$taux, pilote = isTRUE(p$pilote), diffusion = "part_hausse" %in% names(d)),
    shiny::div(class = "cad-graphique", graphique_cadran(d, sens, p$taux, onclick, total_vu, p$etiquettes %||% "code")),
    shiny::tags$details(
      class = "sf-plus-loin cad-detail",
      shiny::tags$summary(sprintf("Tableau des postes (%d)", nrow(d))),
      cad_tableau(d, onclick, total_vu, par_ct = options$par_ct)
    ),
    shiny::p(class = "cad-source", options$source %||% sprintf(
      "Source : balances comptables DGFiP%s · budget principal · opérations réelles nettes (OBNET − OOB) · M57 · %s%s.",
      if (par_fonction) " en présentation croisée nature × fonction" else "",
      if (sens == "investissement") sprintf("périmètre « %s » (définitions OFGL)", PERIMETRES_INVESTISSEMENT[[p$hypothese]])
      else paste("retraitements", p$hypothese),
      if (par_fonction) " · nomenclature fonctionnelle M57 (odm-budgetaire.org)" else ""))
  )
}

#' Libellé du total de référence : « DRF », ou « DRF (chap. 65) » quand le
#' cadran par fonction est restreint à un chapitre de nature
#' @keywords internal
total_affiche <- function(total, nature = "") {
  if (is.null(nature) || !nzchar(nature)) total else sprintf("%s (chap. %s)", total, nature)
}

#' Tableau des postes affichés (traçabilité, et accès clavier à la descente)
#' @keywords internal
cad_tableau <- function(d, onclick, libelle_total, par_ct = NULL) {
  diffusion <- "part_hausse" %in% names(d)
  # Chaque cellule porte sa valeur brute (data-tri) : tri au clic sur l'en-tête (www/analyse_dynamique.js)
  entete <- function(texte, type = "nombre") shiny::tags$th(
    shiny::tags$button(type = "button", class = "cad-tri", `data-type` = type, texte))
  cellule <- function(texte, valeur, classe = NULL) shiny::tags$td(class = classe, `data-tri` = if (is.na(valeur)) "" else valeur, texte)
  shiny::tags$table(
    class = "cad-tableau",
    shiny::tags$thead(shiny::tags$tr(
      entete("Poste", "texte"), entete("Départ"), entete("Arrivée"), entete(paste("Part", libelle_total)),
      entete("Évolution"), entete("Par an"), entete("Contribution"),
      if (diffusion) entete("En hausse chez"), if (diffusion) entete("Médiane"),
      if (!is.null(par_ct)) shiny::tags$th(`aria-label` = "Vue par collectivité")
    )),
    shiny::tags$tbody(lapply(order(-abs(d$contribution)), function(i) {
      p <- d[i, ]
      cliquable <- !is.null(onclick) && !p$autres && p$n_comptes > 1
      nom <- if (p$autres) shiny::span(title = p$detail, p$libelle) else paste(p$code, p$libelle)
      shiny::tags$tr(
        class = if (p$v0 < 0) "cad-ligne--negatif", `data-code` = p$code,
        shiny::tags$td(`data-tri` = if (p$autres) "zzz" else p$code,
                       if (cliquable) shiny::tags$button(type = "button", class = "cad-lien", onclick = onclick(p$code), nom) else nom),
        cellule(format_montant(p$v0, "M€"), p$v0), cellule(format_montant(p$v1, "M€"), p$v1),
        cellule(paste0(format_nombre(100 * p$part0, 2), "\u00a0%"), p$part0),
        cellule(pct_signe(p$taux), p$taux), cellule(pct_signe(p$tcam), p$tcam),
        cellule(points_signe(p$contribution), p$contribution, "cad-contribution"),
        if (diffusion) cellule(if (is.na(p$part_hausse)) "n.d." else sprintf("%s %% (%d/%d)", format_nombre(100 * p$part_hausse, 0), p$n_hausse, p$n_ct),
                               p$part_hausse),
        if (diffusion) cellule(pct_signe(p$mediane), p$mediane),
        if (!is.null(par_ct)) shiny::tags$td(if (!p$autres) shiny::tags$button(
          type = "button", class = "cad-par-ct", title = "Voir ce poste collectivité par collectivité",
          onclick = par_ct(p$code), "Par collectivité"))
      )
    }))
  )
}

#' Définition (bulle « ? »)
#' @keywords internal
cad_aide <- function(total) {
  shiny::tagList(
    sprintf("Chaque bulle est un poste des %s. En abscisse, sa part dans les %s de l'année de départ ;", total, total),
    " en ordonnée, son évolution sur la période (cumulée ou annuelle moyenne). Sa taille donne le montant d'arrivée.",
    shiny::tags$br(), shiny::tags$br(),
    sprintf("La ligne horizontale donne l'évolution des %s. Un poste situé au-dessus voit sa part augmenter.", total),
    " Les courbes en pointillé relient les postes de même contribution (part × évolution) :",
    sprintf(" tous ont fait bouger les %s d'autant de points.", total),
    shiny::tags$br(), shiny::tags$br(),
    "Cliquez sur une bulle (ou une ligne du tableau) pour descendre d'une maille ; le fil au-dessus du graphique permet de remonter."
  )
}

#' L'avis de la Dirfi sur un cadran
#' @keywords internal
#' @param a_voir liens voir() (NULL : aucun lien)
cad_dirfi <- function(d, sens, p, precautions_en_plus = NULL, a_voir = NULL) {
  def <- SENS_CADRAN[[sens]]
  annees <- attr(d, "annees")
  filtre <- p$filtre
  # Contributions sensibles seulement (au moins 0,05 point)
  reels <- d[!d$autres & !is.na(d$contribution) & abs(d$contribution) >= 5e-4, ]
  moteurs <- utils::head(reels[reels$contribution > 0, ][order(-reels$contribution[reels$contribution > 0]), ], 3)
  freins <- utils::head(reels[reels$contribution < 0, ][order(reels$contribution[reels$contribution < 0]), ], 2)
  liste <- function(x) paste(sprintf("%s %s (%s)", x$code, x$libelle, points_signe(x$contribution)), collapse = " ; ")
  par_fonction <- identical(p$axe, "fonction")
  nature <- if (par_fonction) p$nature %||% "" else ""
  perimetre <- if (length(filtre) == 0) sprintf("les %s%s", def$total, if (nzchar(nature)) paste(" du chapitre", nature) else "")
               else sprintf("« %s %s »", filtre[[length(filtre)]]$code, filtre[[length(filtre)]]$libelle)
  invest <- sens == "investissement"
  analyse <- c(
    sprintf("Entre %s et %s, les %s %s%s passent de %s à %s (%s).",
            paste(annees$depart, collapse = "-"), paste(annees$arrivee, collapse = "-"), def$total,
            if (invest) sprintf("(périmètre « %s »)", tolower(PERIMETRES_INVESTISSEMENT[[p$hypothese]]))
            else sprintf("retraitées (%s)", p$hypothese),
            if (nzchar(nature)) sprintf(", restreintes au chapitre %s,", nature) else "",
            format_montant(attr(d, "total0"), "M€"), format_montant(attr(d, "total1"), "M€"), pct_signe(attr(d, "taux_total"))),
    if (nrow(moteurs) > 0) sprintf("Dans %s, les postes qui ont le plus poussé sont %s.", perimetre, liste(moteurs)),
    if (nrow(freins) > 0) sprintf("Ceux qui ont le plus freiné sont %s.", liste(freins)),
    if (length(filtre) > 0) sprintf("Contributions en points d'évolution de l'ensemble des %s.", def$total),
    if (isTRUE(p$pilote) && !is.null(attr(d, "pilotabilite"))) {
      dec <- attr(d, "pilotabilite")
      sprintf("Par pilotabilité, %s.", paste(sprintf("%s %s", NIVEAUX_COURTS[dec$niveau], points_signe(dec$contribution)), collapse = ", "))
    }
  )
  retires <- if (invest) character() else comptes_klopfer(p$hypothese, sens)
  dirfi(
    analyse = analyse,
    precautions = c(
      sprintf("L'abscisse donne la part de l'année de départ, et non de la dernière, car la part finale découle directement de l'évolution portée en ordonnée (s1 = s0 × (1 + g) / (1 + G)). Avec la part de départ, part × évolution cumulée donne exactement la contribution du poste à l'évolution des %s.", def$total),
      sprintf("Points à gauche de 0 : comptes à solde négatif (%s), comptés en net ; leur hausse réduit les %s.",
              switch(sens, depenses = "atténuations de charges, 6419…", investissement = "avances remboursées, 238…",
                     "atténuations de produits, 739…"), def$total),
      if (invest) c(
        "L'investissement varie fortement d'une année à l'autre (cycle électoral, gros chantiers, report des paiements). Une comparaison de deux années isolées peut induire en erreur. Les bornes sont donc lissées par défaut. Une période longue reste préférable.",
        "Les dépenses sont lues au compte, et non par opération d'équipement ou autorisation de programme, que les balances ne donnent pas."),
      sprintf("« Autres » regroupe les postes sous %s du périmètre affiché ainsi que ceux qui naissent ou disparaissent sur la période (taux non défini).",
              SEUILS_CADRAN[[as.character(p$seuil)]] %||% paste0(100 * p$seuil, " %")),
      sprintf("Ordonnée bornée à ±%s. Une flèche signale un poste épinglé au bord, valeur exacte au survol et dans le tableau.",
              if (p$taux == "tcam") "25 % par an" else "100 %"),
      "Les montants sont exprimés en euros courants, inflation comprise.",
      if (par_fonction) c(
        if (invest) "« 01 Opérations non ventilables » regroupe ce qui n'est rattaché à aucune politique publique, comme le remboursement de la dette, les reversements de dotations ou les opérations pour compte de tiers."
        else "« 01 Opérations non ventilables » regroupe ce qui n'est rattaché à aucune politique publique, comme les impôts et dotations côté recettes, intérêts de la dette, reversements et atténuations côté dépenses.",
        "La finesse de ventilation dépend de la collectivité, certaines s'arrêtent à la sous-fonction (2 chiffres). Un code non détaillé reste tel quel aux mailles plus fines.",
        "Une réaffectation de crédits entre fonctions (réorganisation des services, changement d'imputation) peut créer une évolution sans changement de la dépense."),
      precautions_en_plus
    ),
    hypotheses = c(
      "Exercices en nomenclature M57 seulement, sans rapprochement des comptes M14.",
      if (invest) switch(p$hypothese,
        equipement = "Périmètre « Équipement » (OFGL) : débits réels des comptes 20, 21 et 23, subventions d'équipement versées comprises, moins les avances remboursées (crédits 236, 237 et 238).",
        hors_dette = "Périmètre « Hors dette » (OFGL, dépenses d'investissement hors remboursements) : équipement, plus les débits réels des comptes 102 (hors 1027 et 10229), 13 (hors 139), 26 (hors 269), 27 (hors 279 et 2768), 454, 455, 458 et 481.",
        avec_dette = "Périmètre « Avec la dette » : hors dette, plus le capital remboursé (débits réels des comptes 16 hors 1688, et hors gestion active de la dette 166, 16449 et 1645).")
      else sprintf("Retraitements Klopfer %s : comptes retirés %s.", p$hypothese,
              if (length(retires) == 0) "aucun" else paste(retires, collapse = ", ")),
      if (isTRUE(attr(d, "lissage"))) "Bornes lissées, la moyenne des deux premières années étant comparée à celle des deux dernières.",
      if (invest) "Budget principal, opérations réelles (débits, avances remboursées en déduction)."
      else "Budget principal, opérations réelles nettes par compte (définition OFGL : débits − crédits de la classe 6, crédits − débits de la classe 7).",
      if (par_fonction) "Fonctions : présentation croisée nature × fonction des balances DGFiP, nomenclature fonctionnelle M57 (odm-budgetaire.org) ; exercices en M57 seulement, sans conversion des fonctions M14, M52 ou M71."
      else if (invest) "Chapitre de chaque compte : plan de comptes M57 (attribut DR, odm-budgetaire.org : 20 hors 204, 204 avec 2324, 21, 23…)."
      else "Chapitre de chaque compte : plan de comptes M57 (attributs DR et RR, odm-budgetaire.org).",
      if (nzchar(nature)) sprintf("Seuls les comptes du chapitre de nature %s sont retenus. Le total comme les parts portent sur ce chapitre.", nature),
      if (isTRUE(p$pilote)) "Pilotabilité : table par défaut de l'application (règles par compte, motif dans la table), modifiable compte par compte ; échelle à trois niveaux (subi ; pilotable avec inertie, sur un mandat ; pilotable à court terme, au budget suivant)."
    ),
    a_voir = a_voir
  )
}
