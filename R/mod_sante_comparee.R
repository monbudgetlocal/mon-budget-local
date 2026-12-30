# Rubrique « Comparer la santé financière des collectivités » du mode
# Explorateur·ice : on compose un échantillon d'une ou plusieurs strates
# (communes, intercommunalités, départements, régions ; plusieurs strates =
# lecture agrégée), filtré par nature, population et territoire, avec des
# ajouts et retraits à la main ; puis le graphe de Klopfer situe chaque
# collectivité selon son taux d'épargne brute et sa capacité de
# désendettement, au regard des seuils de sa strate. Calculs et graphique :
# R/sante_comparee.R.

TITRE_SANTE_COMPAREE <- "Comparer la santé financière des collectivités"
# Mélange de strates (lecture agrégée) : retiré de l'interface pour le
# moment ; le calcul et le graphique le gèrent toujours (TRUE pour le rétablir)
MELANGE_STRATES_SANTE <- FALSE
# Vues du graphe
VUES_SANTE <- c(annee = "Une année", trajectoire = "Trajectoires", animation = "Animation")

#' Interface de la rubrique
#' @param id identifiant du module
mod_sante_comparee_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "sf cad ech kl",
    shiny::div(
      class = "cad-entete",
      shiny::tags$h2(TITRE_SANTE_COMPAREE),
      shiny::tags$p(class = "cad-sous-titre",
                    "Composez un échantillon, puis situez chaque collectivité selon son épargne et le poids de sa dette, au regard des seuils de vigilance et d'alerte.")
    ),
    shiny::div(
      class = "ve-carte sf-carte ech-composition",
      shiny::tags$h3(class = "ve-titre", "Échantillon"),
      shiny::uiOutput(ns("composition")),
      shiny::div(
        class = "ech-ajout",
        shiny::span(class = "cad-commande-libelle", "Ajouter à la main"),
        shiny::tags$input(id = ns("recherche"), type = "search", class = "ech-recherche",
                          placeholder = "Nom d'une collectivité des strates choisies…", autocomplete = "off",
                          oninput = sprintf("Shiny.setInputValue('%s', this.value)", ns("recherche_texte"))),
        shiny::uiOutput(ns("suggestions"), inline = TRUE)
      ),
      shiny::uiOutput(ns("resume"))
    ),
    shiny::uiOutput(ns("contenu"))
  )
}

#' Logique de la rubrique
#'
#' @param id identifiant du module
#' @param collectivite_rv non utilisé (mode sans collectivité sélectionnée)
#' @param reference,charger chargeurs du référentiel et des agrégats OFGL
#'   (remplaçables en test)
mod_sante_comparee_server <- function(id, collectivite_rv = NULL, reference = collectivites_reference,
                                      charger = agregats_sante_annee) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ref <- shiny::reactive(referentiel_sante(reference()))

    # ---- Composition ----
    ech <- shiny::reactiveValues(familles = "departements", tranches = character(), natures = character(),
                                 mode = "france", valeur = NULL, ajouts = character(), retraits = character())
    basculer <- function(x, k) if (k %in% x) setdiff(x, k) else c(x, k)
    shiny::observeEvent(input$ech_strate, {
      k <- as.character(input$ech_strate)
      f <- if (!MELANGE_STRATES_SANTE) { if (k %in% names(STRATES_SANTE)) k else ech$familles }
           else if (k == "toutes") names(STRATES_SANTE)
           else if (k %in% names(STRATES_SANTE)) intersect(names(STRATES_SANTE), basculer(ech$familles, k))
           else ech$familles
      if (length(f) == 0) return()
      ech$familles <- f
      ech$tranches <- ech$tranches[sub(":.*$", "", ech$tranches) %in% f]
      if (!"gfp" %in% f) ech$natures <- character()
      if (!ech$mode %in% names(territoires_strates(f))) { ech$mode <- "france"; ech$valeur <- NULL }
      r <- ref()
      garder <- function(x) x[r$famille_dgfip[match(x, r$siren)] %in% f]
      ech$ajouts <- garder(ech$ajouts); ech$retraits <- garder(ech$retraits)
    })
    shiny::observeEvent(input$ech_tranche, ech$tranches <- basculer(ech$tranches, as.character(input$ech_tranche)))
    shiny::observeEvent(input$ech_nature, ech$natures <- basculer(ech$natures, as.character(input$ech_nature)))
    shiny::observeEvent(input$ech_mode, {
      shiny::req(input$ech_mode %in% names(territoires_strates(ech$familles)))
      ech$mode <- input$ech_mode
      ech$valeur <- NULL
    })
    shiny::observeEvent(input$ech_valeur, ech$valeur <- input$ech_valeur)
    shiny::observeEvent(input$ech_ajout, {
      s <- as.character(input$ech_ajout)
      ech$ajouts <- union(ech$ajouts, s); ech$retraits <- setdiff(ech$retraits, s)
    })
    shiny::observeEvent(input$ech_retrait, {
      s <- as.character(input$ech_retrait)
      ech$retraits <- union(ech$retraits, s); ech$ajouts <- setdiff(ech$ajouts, s)
    })
    shiny::observeEvent(input$ech_annuler, {
      s <- as.character(input$ech_annuler)
      ech$retraits <- setdiff(ech$retraits, s); ech$ajouts <- setdiff(ech$ajouts, s)
    })
    echantillon <- shiny::reactive(composer_echantillon_strates(ref(), ech$familles, ech$tranches, ech$mode, ech$valeur,
                                                                ech$ajouts, ech$retraits, ech$natures))
    cle <- function() paste(ech$familles, collapse = "+")

    output$composition <- shiny::renderUI(sc_composition_ui(shiny::reactiveValuesToList(ech), ref(), ns))
    output$suggestions <- shiny::renderUI({
      texte <- input$recherche_texte %||% ""
      shiny::req(nchar(trimws(texte)) >= 2)
      r <- ref()
      cand <- rechercher_collectivites(r[r$famille_dgfip %in% ech$familles, ], texte)
      cand <- utils::head(cand[!cand$siren %in% echantillon()$siren, ], 8)
      if (nrow(cand) == 0) return(shiny::span(class = "ech-vide", "Aucune collectivité de ces strates"))
      shiny::tagList(lapply(seq_len(nrow(cand)), function(i) shiny::tags$button(
        type = "button", class = "ech-suggestion", onclick = ve_js(ns, "ech_ajout", sprintf("'%s'", cand$siren[i])),
        "+ ", cand$nom[i])))
    })
    output$resume <- shiny::renderUI(
      ech_resume_ui(echantillon(), list(famille = cle()), ref(), lance(), ns, plafond = PLAFOND_SANTE, action = "le graphique"))

    # ---- Lancement ----
    lance <- shiny::reactiveVal(NULL)
    annee <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$ech_lancer, {
      e <- echantillon()
      shiny::req(nrow(e) > 0, nrow(e) <= PLAFOND_SANTE)
      lance(list(famille = cle(), familles = intersect(ech$familles, unique(e$famille_dgfip)), sirens = e$siren,
                 echantillon = e, n = nrow(e), description = sc_description(shiny::reactiveValuesToList(ech), ref()),
                 jeton = as.numeric(Sys.time())))
      annee(NULL)
      depart(NULL)
      vue("annee")
    })
    shiny::observeEvent(input$kl_annee, annee(as.integer(input$kl_annee)))
    # Vue : une année, trajectoires (flèches d'un exercice de départ à
    # l'exercice affiché) ou animation (tous les exercices, joués dans le
    # navigateur). En quittant l'animation, la valeur reçue porte l'exercice
    # où elle s'est arrêtée (« annee:2017 »).
    vue <- shiny::reactiveVal("annee")
    anime <- shiny::reactive(vue() == "animation")
    depart <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$kl_vue, {
      v <- strsplit(as.character(input$kl_vue), ":", fixed = TRUE)[[1]]
      l <- lance(); shiny::req(l, v[1] %in% names(VUES_SANTE))
      if (v[1] != "annee" && l$n > PLAFOND_SANTE_ANIMATION) return()
      a <- suppressWarnings(as.integer(v[2]))
      if (!is.na(a)) annee(a)
      vue(v[1])
    })
    shiny::observeEvent(input$kl_depart, depart(as.integer(input$kl_depart)))
    # Trajectoires : couleur selon le changement de niveau ou selon le groupe
    # (classification des trajectoires, nombre de groupes au choix)
    couleur <- shiny::reactiveVal("niveau")
    # Noms des collectivités sur le graphique
    noms <- shiny::reactiveVal("auto")
    shiny::observeEvent(input$kl_noms, if (input$kl_noms %in% names(NOMS_SANTE)) noms(input$kl_noms))
    nb_groupes <- shiny::reactiveVal(4L)
    shiny::observeEvent(input$kl_couleur, if (input$kl_couleur %in% c("niveau", "groupes")) couleur(input$kl_couleur))
    shiny::observeEvent(input$kl_groupes, {
      k <- suppressWarnings(as.integer(input$kl_groupes))
      if (!is.na(k) && k %in% GROUPES_SANTE) nb_groupes(k)
    })
    series <- shiny::reactive({
      l <- lance(); shiny::req(l, anime())
      shiny::withProgress(message = "Comptes de l'échantillon, tous les exercices (OFGL)", value = 0, {
        ratios_sante_series(l$echantillon, annees_strates(l$familles), charger,
                            progres = function(k, n) shiny::setProgress(k / n))
      })
    })

    # Ratios de l'exercice choisi ; par défaut, le plus récent publié pour
    # au moins 80 % de l'échantillon
    ratios <- shiny::reactive({
      l <- lance(); shiny::req(l, length(l$familles) > 0)
      annees <- rev(annees_strates(l$familles))
      choisie <- annee()
      shiny::withProgress(message = "Comptes de l'échantillon (OFGL)", value = 0.3, {
        if (!is.null(choisie)) return(list(annee = choisie, r = ratios_sante_strates(l$echantillon, choisie, charger)))
        for (a in annees) {
          r <- tryCatch(ratios_sante_strates(l$echantillon, a, charger), error = function(e) NULL)
          if (!is.null(r) && mean(r$statut != "sans_donnees") >= 0.8) return(list(annee = a, r = r))
        }
        list(annee = annees[1], r = ratios_sante_strates(l$echantillon, annees[1], charger))
      })
    })

    # Exercice de départ des trajectoires : celui choisi s'il précède
    # l'exercice affiché, sinon cinq ans plus tôt (ou le premier publié)
    trajectoire <- shiny::reactive({
      l <- lance(); shiny::req(l, vue() == "trajectoire")
      x <- ratios()
      possibles <- annees_strates(l$familles)
      possibles <- possibles[possibles < x$annee]
      shiny::req(length(possibles) > 0)
      d <- depart()
      if (is.null(d) || !d %in% possibles) d <- max(min(possibles), x$annee - 5)
      shiny::withProgress(message = "Comptes de l'exercice de départ (OFGL)", value = 0.5,
                          list(annee = d, r = ratios_sante_strates(l$echantillon, d, charger)))
    })

    # Groupes de trajectoires sur tous les exercices de la période
    classification <- shiny::reactive({
      l <- lance(); shiny::req(l, vue() == "trajectoire", couleur() == "groupes")
      x <- ratios(); d <- trajectoire()
      annees <- annees_strates(l$familles)
      annees <- annees[annees >= d$annee & annees <= x$annee]
      s <- shiny::withProgress(message = "Comptes de l'échantillon sur la période (OFGL)", value = 0,
                               ratios_sante_series(l$echantillon, annees, charger, couverture = 0,
                                                   progres = function(k, n) shiny::setProgress(k / n)))
      classer_trajectoires(s, nb_groupes())
    })

    output$contenu <- shiny::renderUI({
      l <- lance()
      if (is.null(l)) {
        return(shiny::div(class = "ve-carte sf-carte ech-attente",
                          shiny::p("Composez l'échantillon ci-dessus, puis lancez le graphique.")))
      }
      if (l$n < 2) {
        return(shiny::div(class = "ve-carte sf-carte ech-attente",
                          shiny::p("Il faut au moins deux collectivités pour les comparer.")))
      }
      if (anime()) {
        s <- series()
        if (length(s) > 1) return(kl_carte(s[[1]], l, as.integer(names(s)[1]), ns, series = s, noms = noms()))
      }
      x <- ratios()
      if (vue() == "trajectoire" && any(annees_strates(l$familles) < x$annee)) {
        d <- trajectoire()
        classes <- if (couleur() == "groupes") classification()
        return(kl_carte(x$r, l, x$annee, ns, depart = d$r, annee_depart = d$annee, classes = classes,
                        couleur = couleur(), nb_groupes = nb_groupes(), noms = noms()))
      }
      kl_carte(x$r, l, x$annee, ns, noms = noms())
    })
  })
}

#' Libellé d'une strate au pluriel, en minuscules (« communes »)
#' @keywords internal
sc_libelle <- function(f, n = 2) {
  l <- tolower(STRATES_SANTE[[f]])
  if (n > 1) l else sub("s$", "", l)
}

#' Énumération « a, b et c »
#' @keywords internal
sc_enumerer <- function(x) {
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste(paste(utils::head(x, -1), collapse = ", "), "et", utils::tail(x, 1))
}

#' Description courte de l'échantillon (strates, filtres, territoire)
#' @param ech état de la composition (liste)
#' @keywords internal
sc_description <- function(ech, ref) {
  f <- ech$familles
  tranches <- unlist(lapply(f, function(x) {
    k <- sub(paste0("^", x, ":"), "", ech$tranches[startsWith(ech$tranches, paste0(x, ":"))])
    if (length(k) == 0) return(NULL)
    t <- tranches_echantillon(x)[k]
    if (length(f) > 1) paste(sc_libelle(x), sc_enumerer(t)) else sc_enumerer(t)
  }))
  terr <- territoires_strates(f)[[ech$mode]] %||% ""
  val <- if (!is.null(ech$valeur)) ref$nom[match(ech$valeur, ref$siren)]
  libelles <- STRATES_SANTE[f]
  liste <- sc_enumerer(tolower(libelles))
  strates <- if (length(f) == length(STRATES_SANTE)) "Toutes les strates"
             else paste0(toupper(substr(liste, 1, 1)), substring(liste, 2))
  paste(c(strates,
          if (length(ech$natures) > 0) tolower(sc_enumerer(NATURES_ECHANTILLON[ech$natures])),
          tranches,
          if (ech$mode %in% c("region", "departement", "gfp")) paste(terr, val %||% "à choisir")
          else if (ech$mode %in% c("hexagone", "hexagone_corse", "outremer_seul")) terr,
          if (ech$mode == "choix") "composition au choix",
          if (length(ech$ajouts) > 0) sprintf("%d ajoutée%s", length(ech$ajouts), if (length(ech$ajouts) > 1) "s" else ""),
          if (length(ech$retraits) > 0) sprintf("%d retirée%s", length(ech$retraits), if (length(ech$retraits) > 1) "s" else "")),
        collapse = " · ")
}

#' Commandes de composition : strates, nature, population par strate,
#' territoire ; les choix qui laisseraient moins de deux collectivités sont
#' grisés
#' @param ech état de la composition (liste)
#' @keywords internal
sc_composition_ui <- function(ech, ref, ns) {
  f <- ech$familles
  agrege <- length(f) > 1
  territoires <- territoires_strates(f)
  taille <- function(...) {
    a <- utils::modifyList(list(familles = f, tranches = ech$tranches, mode = ech$mode, valeur = ech$valeur,
                                natures = ech$natures), list(...))
    nrow(composer_echantillon_strates(ref, a$familles, a$tranches, a$mode, a$valeur, ech$ajouts, ech$retraits, a$natures))
  }
  basculer <- function(x, k) if (k %in% x) setdiff(x, k) else c(x, k)
  motif <- "Moins de deux collectivités avec ce choix"
  trop_peu <- function(cles, fn) cles[vapply(cles, function(k) fn(k) < 2, TRUE)]
  puces <- function(options, actives, champ, inactives, libelle) shiny::div(
    class = "ech-puces", role = "group", `aria-label` = paste(libelle, "(toutes si aucune n'est cochée)"),
    lapply(names(options), function(k) {
      coche <- k %in% actives
      inactif <- k %in% inactives && !coche
      shiny::tags$button(type = "button", class = paste("ech-puce", if (coche) "actif"),
                         `aria-pressed` = if (coche) "true" else "false",
                         disabled = if (inactif) NA, title = if (inactif) motif,
                         onclick = ve_js(ns, champ, sprintf("'%s'", k)),
                         sub("^de ", "", options[[k]]))
    }),
    if (length(actives) == 0) shiny::span(class = "ech-note", "toutes si aucune n'est cochée"))

  # Strates
  toutes <- MELANGE_STRATES_SANTE && length(f) == length(STRATES_SANTE)
  bouton_strate <- function(k, texte, actif) shiny::tags$button(
    type = "button", class = if (actif) "actif", `aria-pressed` = if (actif) "true" else "false",
    onclick = ve_js(ns, "ech_strate", sprintf("'%s'", k)), texte)
  strates <- shiny::div(
    class = "mbl-segments cad-segments ech-strates", role = "group",
    `aria-label` = if (MELANGE_STRATES_SANTE) "Strates (plusieurs = lecture agrégée)" else "Strate",
    if (MELANGE_STRATES_SANTE) bouton_strate("toutes", "Toutes les strates (lecture agrégée)", toutes),
    lapply(names(STRATES_SANTE), function(k) bouton_strate(k, STRATES_SANTE[[k]], !toutes && k %in% f)))

  # Nature des intercommunalités
  natures <- if ("gfp" %in% f) {
    presentes <- unique(ref$nature[ref$famille_dgfip == "gfp"])
    NATURES_ECHANTILLON[names(NATURES_ECHANTILLON) %in% presentes]
  }
  # Population, une ligne par strate qui a des tranches
  lignes_population <- lapply(intersect(f, names(BORNES_TRANCHES)), function(x) {
    t <- tranches_echantillon(x)
    cles <- paste0(x, ":", names(t))
    options <- stats::setNames(unname(t), cles)
    shiny::div(class = "cad-commande ech-tranches",
               shiny::span(class = "cad-commande-libelle", if (agrege) paste("Population des", sc_libelle(x)) else "Population"),
               puces(options, ech$tranches, "ech_tranche",
                     trop_peu(cles, function(k) taille(tranches = basculer(ech$tranches, k))), "Tranches de population"))
  })
  # Territoire
  modes_inactifs <- trop_peu(intersect(names(territoires), c("hexagone", "hexagone_corse", "outremer_seul")),
                             function(k) taille(mode = k, valeur = NULL))
  champ_valeur <- if (ech$mode %in% c("region", "departement", "gfp")) {
    candidats <- switch(ech$mode,
                        region = ref[ref$strate == "Région", ],
                        departement = ref[ref$famille_dgfip == "departements", ],
                        gfp = ref[ref$famille_dgfip == "gfp", ])
    base <- composer_echantillon_strates(ref, f, ech$tranches, "france", natures = ech$natures)
    n <- table(rattachement_territoire(base, ech$mode))
    compte <- as.integer(n[candidats$siren]); compte[is.na(compte)] <- 0L
    candidats <- candidats[compte >= 2 | candidats$siren %in% ech$valeur, ]
    candidats <- candidats[order(normaliser_texte(candidats$nom)), ]
    shiny::tags$select(
      class = "cad-select ech-valeur", `aria-label` = territoires[[ech$mode]],
      onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns("ech_valeur")),
      shiny::tags$option(value = "", selected = if (is.null(ech$valeur)) NA, "— choisir —"),
      lapply(seq_len(nrow(candidats)), function(i) shiny::tags$option(
        value = candidats$siren[i], selected = if (identical(candidats$siren[i], ech$valeur)) NA, candidats$nom[i])))
  }
  modifs <- c(ech$ajouts, ech$retraits)
  shiny::div(
    class = "cad-commandes ech-commandes",
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Strate"),
               strates,
               if (agrege) shiny::span(class = "ech-note", "Lecture agrégée, chaque collectivité jugée selon les seuils de sa strate")),
    if (length(natures) > 0) shiny::div(
      class = "cad-commande ech-tranches",
      shiny::span(class = "cad-commande-libelle", if (agrege) "Nature des intercommunalités" else "Nature"),
      puces(natures, ech$natures, "ech_nature",
            trop_peu(names(natures), function(k) taille(natures = basculer(ech$natures, k))), "Natures juridiques")),
    lignes_population,
    shiny::div(class = "cad-commande ech-territoire",
               shiny::span(class = "cad-commande-libelle", "Territoire"),
               rd_interrupteur(ns, "ech_mode", territoires, ech$mode, "Territoire", classe = "mbl-segments cad-segments",
                               desactives = modes_inactifs, motif = motif),
               champ_valeur),
    if (length(modifs) > 0) shiny::div(
      class = "cad-commande ech-modifs",
      shiny::span(class = "cad-commande-libelle", "À la main"),
      lapply(modifs, function(s) shiny::tags$button(
        type = "button", class = paste("ech-puce actif", if (s %in% ech$retraits) "ech-puce--retrait"),
        title = "Annuler", onclick = ve_js(ns, "ech_annuler", sprintf("'%s'", s)),
        if (s %in% ech$retraits) "− " else "+ ", ref$nom[match(s, ref$siren)], " ×")))
  )
}

#' Phrase de bilan d'une strate (ou de l'échantillon)
#' @keywords internal
sc_phrase_bilan <- function(b, type, type_sing) {
  if (b$n == 0) return(NULL)
  if (b$n == 1) {
    etat <- if (b$bonne == 1) "ne franchit aucun seuil" else if (b$vigilance == 1) "est en vigilance"
            else if (b$epargne_negative == 1) "est en alerte, avec une épargne brute négative" else "est en alerte"
    return(sprintf("%s %s de l'échantillon %s.", if (type_sing == "département") "Le seul" else "La seule", type_sing, etat))
  }
  paste0(
    sprintf("Sur %s %s, %s ne franchi%s aucun seuil, %s %s en vigilance et %s en alerte",
            format_nombre(b$n), if (b$n > 1) type else type_sing,
            format_nombre(b$bonne), if (b$bonne > 1) "ssent" else "t",
            format_nombre(b$vigilance), if (b$vigilance > 1) "sont" else "est", format_nombre(b$alerte)),
    if (b$epargne_negative > 0) sprintf(", dont %s avec une épargne brute négative", format_nombre(b$epargne_negative)) else "",
    ".",
    if (b$n >= 3) sprintf(" En médiane, les %s épargnent %s %% de leurs recettes de fonctionnement et rembourseraient leur dette en %s.",
                          type, format_nombre(b$mediane_taux, 1),
                          if (is.finite(b$mediane_dd)) paste(format_nombre(b$mediane_dd, 1), "ans") else "un temps non calculable")
    else "")
}

#' Carte du graphe de Klopfer : année, graphique, légende, bilan, sources
#' @param r résultat de ratios_sante_strates()
#' @param l échantillon lancé (familles, description, n)
#' @param annee exercice affiché
#' @param series NULL, ou ratios_sante_series() (lecture animée)
#' @keywords internal
kl_carte <- function(r, l, annee, ns, series = NULL, depart = NULL, annee_depart = NULL, classes = NULL,
                     couleur = "niveau", nb_groupes = 4L, noms = "auto") {
  if (noms == "tous" && !isTRUE(l$n <= PLAFOND_SANTE_ANIMATION)) noms <- "auto"
  familles <- intersect(names(STRATES_SANTE), unique(r$famille))
  agrege <- length(familles) > 1
  anime <- length(series) > 1
  trajectoire <- !anime && !is.null(depart)
  vue <- if (anime) "animation" else if (trajectoire) "trajectoire" else "annee"
  annees <- rev(annees_strates(l$familles))
  pluriel <- function(n, s = "s") if (n > 1) s else ""
  # Bilan d'un exercice : une phrase par strate, collectivités sans comptes
  bilan_annee <- function(r, annee) {
    b <- unlist(lapply(familles, function(f) sc_phrase_bilan(bilan_sante(r[r$famille == f, ]), sc_libelle(f), sc_libelle(f, 1))))
    if (length(b) == 0) b <- "Aucune collectivité de l'échantillon n'a de comptes publiés pour cet exercice."
    sans_donnees <- sum(r$statut == "sans_donnees")
    shiny::tagList(
      lapply(b, function(x) shiny::p(class = "kl-bilan", x)),
      if (sans_donnees > 0) shiny::p(class = "ech-note", sprintf(
        "%d collectivité%s sans comptes publiés par l'OFGL en %d n'apparai%s pas.", sans_donnees, pluriel(sans_donnees),
        annee, if (sans_donnees > 1) "ssent" else "t")))
  }
  groupes <- trajectoire && couleur == "groupes"
  bilans <- if (groupes) sc_groupes_ui(classes, r, annee_depart, annee)
            else if (trajectoire) shiny::tagList(
              lapply(familles, function(f) shiny::p(class = "kl-bilan kl-bilan-trajet", sc_phrase_trajectoire(
                depart[depart$famille == f, ], r[r$famille == f, ], sc_libelle(f), annee_depart, annee))),
              sc_note_trajectoire(depart, r, annee_depart, annee))
            else if (!anime) bilan_annee(r, annee)
            else lapply(names(series), function(a) shiny::div(
              class = "kl-bilan-annee", `data-annee` = a, hidden = if (as.integer(a) != annee) NA,
              bilan_annee(series[[a]], as.integer(a))))
  premiere <- if (anime) min(as.integer(names(series))) else annee
  derniere <- if (anime) max(as.integer(names(series))) else annee
  if (trajectoire) premiere <- annee_depart
  periode <- if (anime || trajectoire) sprintf("%d et %d", premiere, derniere) else as.character(annee)
  if (anime) periode <- sprintf("de %d à %d", premiere, derniere)
  jeux <- jeux_seuils(r)
  libelles <- vapply(familles, sc_libelle, "")
  forme_svg <- function(f, classe = "kl-forme") shiny::HTML(sprintf(
    '<svg class="%s" viewBox="-7 -7 14 14" aria-hidden="true">%s</svg>', classe, forme_point(FORMES_STRATES[[f]], 0, 0, 5)))
  legende <- if (!agrege) list(
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-pastille kl-zone--0"), "Aucun seuil franchi"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-pastille kl-zone--2"), "Vigilance"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-pastille kl-zone--4"), "Alerte"),
    if (trajectoire) shiny::span(class = "kl-legende-item", forme_svg("communes", "kl-forme kl-forme-mediane"), "Médiane de l'échantillon")
    else shiny::span(class = "kl-legende-item", shiny::span(class = "kl-trait-mediane"), "Médianes de l'échantillon"))
  else list(
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-pastille kl-zone--0"), "Épargne au-dessus de 15 %"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-pastille kl-zone--2"), "Entre 10 et 15 %"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-pastille kl-zone--4"), "Sous 10 %"),
    lapply(seq_along(jeux), function(k) shiny::span(
      class = "kl-legende-item", shiny::span(class = paste0("kl-trait-seuil kl-trait-seuil--jeu", k)),
      sprintf("Seuils de dette des %s (%s et %s ans)", sc_enumerer(vapply(jeux[[k]]$familles, sc_libelle, "")),
              jeux[[k]]$seuils[1], jeux[[k]]$seuils[2]))),
    lapply(familles, function(f) shiny::span(class = "kl-legende-item", forme_svg(f), STRATES_SANTE[[f]])),
    shiny::span(class = "kl-legende-item", forme_svg("communes", "kl-forme kl-forme-mediane"), "Médiane de chaque strate"),
    shiny::span(class = "kl-legende-item", "Couleur du point selon les seuils de sa strate"))
  if (groupes) legende <- c(legende[1:3], if (agrege) lapply(familles, function(f) shiny::span(class = "kl-legende-item", forme_svg(f), STRATES_SANTE[[f]])), list(
    if (!is.null(classes)) lapply(seq_len(classes$k), function(g) shiny::span(
      class = "kl-legende-item", shiny::span(class = "kl-groupe-pastille", style = sprintf("background: var(--kl-g%d)", g)), paste("Groupe", g))),
    shiny::span(class = "kl-legende-item", "Trait épais, trajectoire moyenne du groupe"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-depart-legende"), sprintf("Position en %d", annee_depart))))
  else if (trajectoire) legende <- c(legende, list(
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-trait-fleche kl-trait-fleche--mieux"), "Vers un niveau plus sain"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-trait-fleche kl-trait-fleche--pire"), "Vers un niveau plus tendu"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-trait-fleche kl-trait-fleche--stable"), "Même niveau"),
    shiny::span(class = "kl-legende-item", shiny::span(class = "kl-depart-legende"), sprintf("Position en %d", annee_depart))))
  seuils_texte <- sc_enumerer(vapply(jeux, function(j) sprintf(
    "vigilance au-delà de %s ans et alerte au-delà de %s ans pour les %s", j$seuils[1], j$seuils[2],
    sc_enumerer(vapply(j$familles, sc_libelle, ""))), ""))
  # Choix de la vue ; trajectoires et animation jusqu'au plafond, avec au
  # moins deux exercices publiés
  bloquees <- if (length(annees) < 2 || !isTRUE(l$n <= PLAFOND_SANTE_ANIMATION)) c("trajectoire", "animation") else character()
  motif <- if (length(annees) < 2) "Un seul exercice publié"
           else sprintf("Proposé jusqu'à %d collectivités", PLAFOND_SANTE_ANIMATION)
  choix_vue <- shiny::div(
    class = "rd-interrupteur kl-vues", role = "group", `aria-label` = "Vue",
    lapply(names(VUES_SANTE), function(v) {
      actif <- v == vue
      inactif <- v %in% bloquees
      shiny::tags$button(
        type = "button", class = if (actif) "actif", `aria-pressed` = if (actif) "true" else "false",
        disabled = if (inactif) NA, title = if (inactif) motif, `data-vue` = v,
        # Depuis l'animation, www/sante_comparee.js ajoute l'exercice atteint
        onclick = if (!anime && !actif) ve_js(ns, "kl_vue", sprintf("'%s'", v)),
        `data-input` = if (anime) ns("kl_vue"),
        VUES_SANTE[[v]])
    }))
  choix_annee <- function(champ, valeurs, choisie, libelle) shiny::div(
    class = "cad-commande",
    shiny::span(class = "cad-commande-libelle", libelle),
    shiny::tags$select(
      class = "cad-select", `aria-label` = libelle,
      onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns(champ)),
      lapply(valeurs, function(a) shiny::tags$option(value = a, selected = if (a == choisie) NA, a))))
  commandes <- shiny::div(
    class = "kl-commandes",
    choix_vue,
    if (vue == "annee") choix_annee("kl_annee", annees, annee, "Exercice"),
    if (vue == "trajectoire") shiny::tagList(
      choix_annee("kl_depart", annees[annees < annee], annee_depart, "De"),
      choix_annee("kl_annee", annees[annees > min(annees)], annee, "à")),
    if (trajectoire) shiny::div(
      class = "cad-commande",
      shiny::span(class = "cad-commande-libelle", "Couleur"),
      rd_interrupteur(ns, "kl_couleur", c(niveau = "Changement de niveau", groupes = "Groupes de trajectoires"), couleur,
                      "Couleur des flèches")),
    if (groupes) choix_annee("kl_groupes", GROUPES_SANTE, nb_groupes, "Groupes"),
    # Tous les noms : jusqu'au plafond des trajectoires, au-delà illisible et lent
    shiny::div(
      class = "cad-commande",
      shiny::span(class = "cad-commande-libelle", "Noms"),
      rd_interrupteur(ns, "kl_noms", NOMS_SANTE, noms, "Noms des collectivités",
                      desactives = if (!isTRUE(l$n <= PLAFOND_SANTE_ANIMATION)) "tous",
                      motif = sprintf("Proposé jusqu'à %d collectivités", PLAFOND_SANTE_ANIMATION))),
    if (anime) shiny::div(
      class = "kl-lecteur",
      shiny::tags$button(type = "button", class = "cad-bascule kl-lecture", `aria-pressed` = "false", "▶ Lire"),
      shiny::tags$input(type = "range", class = "kl-curseur", min = 0, max = length(series) - 1, step = 1, value = 0,
                        `aria-label` = "Exercice", `aria-valuetext` = premiere)))
  titre <- if (trajectoire) shiny::tags$h3(class = "ve-titre", sprintf("Épargne et dette, de %d à %d", annee_depart, annee))
           else shiny::tags$h3(class = "ve-titre", "Épargne et dette en ", shiny::span(class = "kl-titre-annee", annee))
  shiny::div(
    class = paste("ve-carte sf-carte cad-carte kl-carte", if (anime) "kl-carte--anime"),
    shiny::div(
      class = "kl-entete",
      titre,
      commandes
    ),
    shiny::p(class = "kl-echantillon", l$description),
    shiny::div(class = "kl-graphique", graphique_klopfer(r, annee, series, depart, annee_depart, classes, noms)),
    shiny::div(class = "kl-legende", `aria-hidden` = "true", legende),
    shiny::div(class = "kl-bilans", `aria-live` = if (anime) "polite", bilans),
    if (isTRUE(l$n > PLAFOND_SANTE_ANIMATION)) shiny::p(class = "ech-note", sprintf(
      "Les trajectoires et l'animation sont proposées jusqu'à %d collectivités.", PLAFOND_SANTE_ANIMATION)),
    shiny::tags$details(
      class = "sf-plus-loin",
      shiny::tags$summary("Comment lire ce graphique"),
      shiny::p(paste(
        "Chaque point est une collectivité. Plus il est à droite, plus elle dégage d'épargne sur ses recettes courantes ;",
        "plus il est bas, plus vite elle pourrait rembourser sa dette avec cette épargne. Les repères sont ceux",
        sprintf("de l'ANAFI, vigilance sous 15 %% d'épargne brute et alerte sous 10 %%, %s.", seuils_texte),
        "Une collectivité dont l'épargne brute est nulle ou négative ne peut pas rembourser sa dette avec ses",
        "recettes courantes, elle est placée dans la bande du haut.",
        sprintf("Le graphique s'arrête à %d ans, une collectivité au-delà est épinglée en haut.", BORNE_DESENDETTEMENT))),
      if (agrege) shiny::p(paste(
        "En lecture agrégée, chaque collectivité est jugée selon les seuils de sa strate, ce que dit la couleur de son point.",
        "Les strates n'exercent pas les mêmes compétences et ne portent pas les mêmes dépenses. Le graphique situe",
        "leur santé financière les unes par rapport aux autres, il ne compare pas leurs budgets.")),
      if (groupes) shiny::p(paste(
        "Les groupes rassemblent les collectivités dont les trajectoires se ressemblent. Chacune est décrite par",
        sprintf("son taux d'épargne brute et sa capacité de désendettement à chaque exercice de %d à %d,", annee_depart, annee),
        sprintf("la capacité étant bornée à %d ans (une épargne négative compte pour %d ans).", BORNE_DESENDETTEMENT, BORNE_DESENDETTEMENT),
        "Une méthode de partition (k-means) forme le nombre de groupes choisi, en rapprochant les collectivités",
        "qui ont eu des niveaux voisins chaque année. Les groupes sont numérotés de l'épargne moyenne la plus élevée",
        "à la plus faible. Le calcul est refait à l'identique à chaque affichage, mais il dépend de l'échantillon et",
        "de la période. Un groupe décrit une ressemblance, il ne juge pas les collectivités qui le composent.")),
      if (trajectoire) shiny::p(paste(
        sprintf("Chaque flèche relie la position d'une collectivité en %d à sa position en %d.", annee_depart, annee),
        "Elle est verte quand la collectivité passe à un niveau plus sain (de l'alerte à la vigilance, par exemple),",
        "rouge quand elle passe à un niveau plus tendu, grise quand elle reste au même niveau. La flèche épaisse suit",
        "la médiane de l'échantillon. Une collectivité sans comptes publiés à l'un des deux exercices n'a pas de flèche.")),
      if (anime) shiny::p(paste(
        sprintf("L'animation parcourt les exercices de %d à %d, ceux où au moins 80 %% de l'échantillon a des comptes publiés.",
                premiere, derniere),
        "L'échelle reste la même d'un exercice à l'autre. Une collectivité sans comptes publiés une année disparaît",
        "le temps de cet exercice. Le curseur permet de s'arrêter sur une année et de lire les infobulles."))
    ),
    pied_sources(organismes = "OFGL", paste(
      sprintf("bases consolidées des %s de l'OFGL (budget principal, %s %s), via l'API data.ofgl.fr.",
              sc_enumerer(libelles), if (anime || trajectoire) "exercices" else "exercice", periode),
      "Le taux d'épargne brute rapporte l'épargne brute aux recettes de fonctionnement, la capacité de désendettement",
      "rapporte l'encours de dette au 31 décembre à l'épargne brute, selon les définitions de l'OFGL (cessions",
      "d'immobilisations exclues des recettes).", paste0("Échantillon retenu, ", l$description, ".")))
  )
}

#' Phrase de bilan des trajectoires d'une strate entre deux exercices
#'
#' Collectivités publiées aux deux exercices : combien passent à un niveau
#' plus sain, plus tendu ou restent au même niveau (pire des deux ratios,
#' seuils de la strate), puis l'évolution des médianes.
#' @param a,b ratios de l'exercice de départ et de l'exercice d'arrivée
#' @keywords internal
sc_phrase_trajectoire <- function(a, b, type, annee_a, annee_b) {
  a <- a[match(b$siren, a$siren), ]
  garder <- !is.na(a$statut) & a$statut != "sans_donnees" & b$statut != "sans_donnees"
  a <- a[garder, ]; b <- b[garder, ]
  n <- nrow(b)
  if (n == 0) return(sprintf("Aucune des %s n'a de comptes publiés en %d et en %d.", type, annee_a, annee_b))
  pire <- function(x) { v <- niveau_sante(x$taux_epargne, x$desendettement, x$seuil_vigilance, x$seuil_alerte); pmax(v$epargne, v$dette) }
  d <- pire(b) - pire(a)
  aucun <- if (type == "départements") "aucun" else "aucune"
  # « 3 passent », « 1 passe », « aucune ne passe » (en tête) ou « aucune »
  verbe <- function(k, s, p, tete = FALSE) {
    if (k == 0) return(if (tete) paste(aucun, "ne", s) else aucun)
    sprintf("%d %s", k, if (k > 1) p else s)
  }
  plus_tendu <- verbe(sum(d > 0), "passe", "passent")
  if (sum(d > 0) == 0) plus_tendu <- aucun
  phrase <- sprintf("Entre %d et %d, sur %d %s, %s à un niveau plus sain, %s à un niveau plus tendu et %s au même niveau.",
                    annee_a, annee_b, n, type, verbe(sum(d < 0), "passe", "passent", tete = TRUE), plus_tendu,
                    verbe(sum(d == 0), "reste", "restent"))
  ba <- bilan_sante(a); bb <- bilan_sante(b)
  if (n >= 3) {
    phrase <- paste(phrase, sprintf("En médiane, le taux d'épargne brute passe de %s %% à %s %%",
                                    format_nombre(ba$mediane_taux, 1), format_nombre(bb$mediane_taux, 1)))
    phrase <- if (is.finite(ba$mediane_dd) && is.finite(bb$mediane_dd))
      paste0(phrase, sprintf(" et la capacité de désendettement de %s à %s ans.", format_nombre(ba$mediane_dd, 1), format_nombre(bb$mediane_dd, 1)))
    else paste0(phrase, ".")
  }
  phrase
}

#' Note sur les collectivités sans flèche (comptes manquants à un exercice)
#' @keywords internal
sc_note_trajectoire <- function(a, b, annee_a, annee_b) {
  sa <- a$statut[match(b$siren, a$siren)]
  k <- sum(is.na(sa) | sa == "sans_donnees" | b$statut == "sans_donnees")
  if (k == 0) return(NULL)
  shiny::p(class = "ech-note", sprintf("%d collectivité%s sans comptes publiés par l'OFGL en %d ou en %d %s pas de flèche.",
                                       k, if (k > 1) "s" else "", annee_a, annee_b, if (k > 1) "n'ont" else "n'a"))
}

#' Description des groupes de trajectoires
#'
#' Une ligne par groupe : effectif, trajectoire moyenne (début et fin de la
#' période), collectivités les plus peuplées.
#' @param classes classer_trajectoires() ou NULL
#' @param r ratios de l'exercice d'arrivée (noms, populations)
#' @keywords internal
sc_groupes_ui <- function(classes, r, annee_a, annee_b) {
  if (is.null(classes)) return(shiny::p(class = "kl-bilan", sprintf(
    "Trop peu de collectivités ont des comptes publiés à chaque exercice de %d à %d pour former des groupes.", annee_a, annee_b)))
  pluriel <- function(n) if (n > 1) "s" else ""
  shiny::tagList(
    shiny::p(class = "kl-bilan", sprintf(
      "De %d à %d, les trajectoires des %d collectivités classées forment %d groupes.",
      annee_a, annee_b, sum(classes$effectifs), classes$k)),
    shiny::tags$ul(class = "kl-groupes", lapply(seq_len(classes$k), function(g) {
      cg <- classes$centres[[g]]; m <- nrow(cg)
      membres <- classes$groupes$siren[classes$groupes$groupe == g]
      x <- r[r$siren %in% membres, ]
      x <- x[order(-x$population), ]
      noms <- utils::head(x$nom, 4)
      shiny::tags$li(
        class = "kl-groupe",
        shiny::span(class = "kl-groupe-pastille", style = sprintf("background: var(--kl-g%d)", g)),
        shiny::span(
          shiny::tags$strong(sprintf("Groupe %d, %d collectivité%s.", g, classes$effectifs[g], pluriel(classes$effectifs[g]))),
          sprintf(" En moyenne, épargne brute de %s %% à %s %% et capacité de désendettement de %s à %s ans.",
                  format_nombre(cg$taux[1], 1), format_nombre(cg$taux[m], 1), format_nombre(cg$dd[1], 1), format_nombre(cg$dd[m], 1)),
          shiny::span(class = "kl-groupe-exemples", sprintf(
            " %s %s%s", if (length(membres) > length(noms)) "Dont" else "Soit", paste(noms, collapse = ", "),
            if (length(membres) > length(noms)) "…" else "."))))
    })),
    if (classes$non_classees > 0) shiny::p(class = "ech-note", sprintf(
      "%d collectivité%s sans comptes publiés à l'un des exercices de la période %s pas classée%s (en gris).",
      classes$non_classees, pluriel(classes$non_classees), if (classes$non_classees > 1) "ne sont" else "n'est",
      pluriel(classes$non_classees))))
}
