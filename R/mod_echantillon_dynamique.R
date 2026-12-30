# Rubrique « Analyse dynamique d'un échantillon » du mode Explorateur·ice :
# on compose un échantillon de collectivités (type, tranche de population,
# territoire, ajouts et retraits), puis
#   - vue 1 : cadran des postes de l'échantillon agrégé (somme des montants),
#     avec la diffusion de chaque tendance (part des collectivités en hausse,
#     évolution médiane) ;
#   - vue 2 : pour un poste, une bulle par collectivité.
# Calculs : R/echantillon.R ; cadran et graphique : R/cadran.R,
# R/graphique_cadran.R ; commandes partagées avec le mode pro
# (R/mod_analyse_dynamique.R).

TITRE_ECHANTILLON <- "Analyse dynamique d'un échantillon de collectivités"
TITRE_ECHANTILLON_FONCTION <- "Analyse dynamique des recettes et des dépenses d'un échantillon (par fonction)"
TITRE_ECHANTILLON_INVESTISSEMENT <- "Analyse dynamique des dépenses d'investissement d'un échantillon"
TITRE_ECHANTILLON_INVESTISSEMENT_FONCTION <- "Analyse dynamique des dépenses d'investissement d'un échantillon (par fonction)"

#' Titre d'une rubrique d'échantillon
#' @keywords internal
titre_echantillon <- function(axe = "nature", section = "fonctionnement") {
  fonction <- identical(axe, "fonction")
  if (identical(section, "investissement")) {
    if (fonction) TITRE_ECHANTILLON_INVESTISSEMENT_FONCTION else TITRE_ECHANTILLON_INVESTISSEMENT
  } else if (fonction) TITRE_ECHANTILLON_FONCTION else TITRE_ECHANTILLON
}

QUADRANTS_PAR_COLLECTIVITE <- list(
  depenses = c(hd = "Poste lourd en forte hausse", bd = "Poste lourd contenu",
               hg = "Poste léger en forte hausse", bg = "Poste léger contenu"),
  recettes = c(hd = "Recette lourde et dynamique", bd = "Recette lourde en retrait",
               hg = "Recette légère et dynamique", bg = "Recette légère en retrait"),
  investissement = c(hd = "Poste lourd en forte hausse", bd = "Poste lourd en repli",
                     hg = "Poste léger en forte hausse", bg = "Poste léger en repli")
)

#' Interface de la rubrique
#' @param id identifiant du module
#' @param axe "nature" ou "fonction"
#' @param section "fonctionnement" ou "investissement"
mod_echantillon_dynamique_ui <- function(id, axe = "nature", section = "fonctionnement") {
  ns <- shiny::NS(id)
  par_fonction <- identical(axe, "fonction")
  invest <- identical(section, "investissement")
  shiny::div(
    class = "sf cad ech",
    shiny::div(
      class = "cad-entete",
      shiny::tags$h2(titre_echantillon(axe, section)),
      shiny::tags$p(class = "cad-sous-titre", if (invest && par_fonction)
                    "Composez un échantillon, puis voyez vers quelles politiques publiques (fonctions M57) se porte son investissement et si la tendance est générale ou tirée par quelques collectivités. Communes de 3 500 habitants et plus seulement."
                    else if (invest)
                    "Composez un échantillon, puis voyez la tendance d'ensemble de ses dépenses d'investissement et si elle est générale ou tirée par quelques collectivités."
                    else if (par_fonction)
                    "Composez un échantillon, puis voyez quelles politiques publiques (fonctions M57) pèsent et dérivent et si la tendance est générale ou tirée par quelques collectivités. Communes de 3 500 habitants et plus seulement."
                    else "Composez un échantillon, puis voyez la tendance d'ensemble de ses dépenses et recettes et si elle est générale ou tirée par quelques collectivités.")
    ),
    shiny::div(
      class = "ve-carte sf-carte ech-composition",
      shiny::tags$h3(class = "ve-titre", "Échantillon"),
      shiny::uiOutput(ns("composition")),
      shiny::div(
        class = "ech-ajout",
        shiny::span(class = "cad-commande-libelle", "Ajouter à la main"),
        shiny::tags$input(id = ns("recherche"), type = "search", class = "ech-recherche",
                          placeholder = "Nom d'une collectivité du même type…", autocomplete = "off",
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
#' @param reference,charger_nomenclatures,charger_montants chargeurs
#'   (remplaçables en test) ; charger_montants(sirens, famille, exercices,
#'   axe = )
#' @param axe "nature" (postes = comptes) ou "fonction" (postes = fonctions)
#' @param section "fonctionnement" (cadrans des dépenses et des recettes) ou
#'   "investissement" (cadran des dépenses d'investissement)
mod_echantillon_dynamique_server <- function(id, collectivite_rv = NULL, reference = collectivites_reference,
                                             charger_nomenclatures = nomenclatures_echantillon,
                                             charger_montants = montants_echantillon_bruts, axe = "nature",
                                             section = "fonctionnement") {
  par_fonction <- identical(axe, "fonction")
  invest <- identical(section, "investissement")
  sens_vus <- SENS_SECTION[[section]]
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ref <- shiny::reactive(reference())

    # ---- Composition ----
    comp <- ech_composition_server(input, output, ref, ns)
    ech <- comp$ech
    echantillon <- comp$echantillon
    output$resume <- shiny::renderUI(ech_resume_ui(echantillon(), ech, ref(), lance(), ns))

    # ---- Lancement ----
    lance <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$ech_lancer, {
      e <- echantillon()
      shiny::req(nrow(e) > 0, nrow(e) <= PLAFOND_ECHANTILLON)
      lance(list(famille = ech$famille, sirens = e$siren, description = ech_description(ech, ref()), n = nrow(e),
                 jeton = as.numeric(Sys.time())))
    })

    nomen <- shiny::reactive({
      l <- lance()
      shiny::req(l)
      shiny::withProgress(message = "Nomenclatures des budgets", value = 0.3,
                          tryCatch(charger_nomenclatures(l$famille), error = function(e) NULL))
    })
    # Exercices où au moins une collectivité de l'échantillon est en M57
    exercices <- shiny::reactive({
      n <- nomen(); l <- lance()
      if (is.null(n)) return(integer())
      x <- n[n$siren %in% l$sirens & startsWith(n$nomen, "M57"), ]
      sort(unique(as.integer(x$exercice)))
    })

    etat <- do.call(shiny::reactiveValues, stats::setNames(
      lapply(sens_vus, function(s) cad_etat_initial(integer(), axe = axe, section = section)), sens_vus))
    vue_ct <- shiny::reactiveValues()
    shiny::observeEvent(exercices(), {
      ex <- exercices(); n <- nomen(); l <- lance()
      # Départ par défaut : premier exercice où la moitié de l'échantillon est en M57
      part <- vapply(ex, function(a) mean(l$sirens %in% n$siren[n$exercice == a & startsWith(n$nomen, "M57")]), 0)
      debut <- if (length(ex) >= 2) min(ex[part >= 0.5 & ex < max(ex)], max(ex) - 1) else NULL
      for (sens in sens_vus) {
        garde <- etat[[sens]][c("pilote", "niveaux", "hypothese", "taux", "nature")]
        etat[[sens]] <- utils::modifyList(cad_etat_initial(ex, debut, axe = axe, section = section), garde)
        vue_ct[[sens]] <- NULL
      }
    })

    agreges <- list()
    cad_observer_commandes(input, etat, function(sens) agreges[[sens]](), sens_vus)
    lapply(sens_vus, function(sens) {
      shiny::observeEvent(input[[paste0("par_ct_", sens)]], vue_ct[[sens]] <- as.character(input[[paste0("par_ct_", sens)]]))
    })

    par_sens <- lapply(stats::setNames(sens_vus, sens_vus), function(sens) {
      # Clés : on ne recharge les montants que si la période ou le panel change
      cle_annees <- shiny::reactiveVal(NULL)
      shiny::observe({
        p <- etat[[sens]]; l <- lance()
        shiny::req(l, p$debut, p$fin)
        lissage <- isTRUE(p$lisser) && (p$fin - p$debut) >= 3
        k <- list(jeton = l$jeton, debut = p$debut, fin = p$fin,
                  annees = if (lissage) c(p$debut, p$debut + 1, p$fin - 1, p$fin) else c(p$debut, p$fin))
        if (!identical(k, shiny::isolate(cle_annees()))) cle_annees(k)
      })
      panel <- shiny::reactive({
        k <- cle_annees(); shiny::req(k)
        panel_m57(nomen(), lance()$sirens, k$debut:k$fin)
      })
      bruts <- shiny::reactive({
        k <- cle_annees(); s <- panel()
        shiny::req(k, length(s) > 0)
        shiny::withProgress(
          message = if (par_fonction) "Balances par fonction de l'échantillon" else "Balances de l'échantillon",
          detail = sprintf("%d collectivités", length(s)), value = 0.3,
          if (invest) charger_montants(s, lance()$famille, k$annees, axe = axe, section = "investissement")
          else if (par_fonction) charger_montants(s, lance()$famille, k$annees, axe = "fonction")
          else charger_montants(s, lance()$famille, k$annees))
      })
      # Panel effectif : par fonction, il faut aussi une balance par fonction
      # chaque année retenue (absente sous 3 500 habitants)
      panel_effectif <- shiny::reactive({
        s <- panel()
        if (!par_fonction) return(s)
        b <- bruts(); k <- cle_annees()
        n <- tapply(b$exercice, b$siren, function(x) length(unique(x)))
        intersect(s, names(n)[n == length(unique(k$annees))])
      })
      cle_montants <- shiny::reactiveVal(NULL)
      shiny::observe({
        p <- etat[[sens]]
        k <- list(hypothese = p$hypothese, pilote = isTRUE(p$pilote) && !par_fonction && !invest)
        if (!identical(k, shiny::isolate(cle_montants()))) cle_montants(k)
      })
      montants_tous <- shiny::reactive({
        k <- cle_montants(); shiny::req(k)
        m <- if (invest) montants_echantillon_investissement(bruts(), k$hypothese, axe = axe)
             else montants_echantillon(bruts(), sens, k$hypothese, axe = axe)
        if (par_fonction) m <- m[m$siren %in% panel_effectif(), ]
        if (k$pilote) pilotabilite_montants(m) else m
      })
      # Par fonction : restreints au chapitre de nature choisi (croisement)
      montants <- shiny::reactive(filtrer_nature(montants_tous(), etat[[sens]]$nature))
      agreges[[sens]] <<- shiny::reactive(agreger_echantillon(montants()))
      list(panel = panel, panel_effectif = panel_effectif, montants = montants, montants_tous = montants_tous)
    })

    output$contenu <- shiny::renderUI({
      l <- lance()
      if (is.null(l)) {
        return(shiny::div(class = "ve-carte sf-carte ech-attente",
                          shiny::p("Composez l'échantillon ci-dessus, puis lancez l'analyse.")))
      }
      ex <- exercices()
      if (length(ex) < 2) {
        return(shiny::div(class = "ve-carte sf-carte ech-attente", shiny::p(
          "Le cadran porte sur les exercices en nomenclature M57 : l'échantillon en compte moins de deux.")))
      }
      r <- ref()
      cartes <- lapply(sens_vus, function(sens) {
        p <- etat[[sens]]
        shiny::req(p$debut, p$fin)
        s <- par_sens[[sens]]$panel()
        if (length(s) == 0) {
          return(shiny::div(class = "ve-carte sf-carte ech-attente", shiny::p(sprintf(
            "%s. Aucune collectivité de l'échantillon n'est en M57 sur toute la période %d → %d. Raccourcissez la période.",
            SENS_CADRAN[[sens]]$titre, p$debut, p$fin))))
        }
        if (par_fonction) {
          s <- par_sens[[sens]]$panel_effectif()
          if (length(s) == 0) {
            return(shiny::div(class = "ve-carte sf-carte ech-attente", shiny::p(sprintf(
              "%s. Aucune collectivité de l'échantillon n'a de balance par fonction sur toute la période %d → %d (la DGFiP ne la publie pas pour les communes de moins de 3 500 habitants).",
              SENS_CADRAN[[sens]]$titre, p$debut, p$fin))))
          }
        }
        m <- par_sens[[sens]]$montants()
        pilote <- isTRUE(p$pilote) && !par_fonction && !invest
        d <- donnees_cadran(agreges[[sens]](), p$debut, p$fin, p$maille, p$filtre, seuil = p$seuil, lisser = p$lisser,
                            niveaux = if (pilote) p$niveaux, axe = axe)
        d <- diffusion_postes(d, m, p$maille, p$filtre)
        # Poste de la vue par collectivité : le choix, sinon la plus forte contribution
        postes <- d[!d$autres, ]
        code <- vue_ct[[sens]]
        if (is.null(code) || !code %in% postes$code) code <- postes$code[which.max(abs(postes$contribution))]
        dct <- if (length(code) == 1) donnees_par_collectivite(m, d, p$maille, p$filtre, code, r)
        shiny::tagList(
          cad_carte(d, sens, p, ns, ex, options = c(
            ech_options(d, sens, p, l, length(s), ns, n_m57 = length(par_sens[[sens]]$panel())),
            if (par_fonction) list(natures = natures_presentes(par_sens[[sens]]$montants_tous())))),
          if (!is.null(dct)) ech_carte_ct(dct, d, sens, p, code, ns)
        )
      })
      shiny::div(class = "cad-grille", cartes)
    })
  })
}

#' Interface de la rubrique par fonction
#' @param id identifiant du module
mod_echantillon_fonction_ui <- function(id) mod_echantillon_dynamique_ui(id, axe = "fonction")

#' Logique de la rubrique par fonction
#' @inheritParams mod_echantillon_dynamique_server
mod_echantillon_fonction_server <- function(id, collectivite_rv = NULL, reference = collectivites_reference,
                                            charger_nomenclatures = nomenclatures_echantillon,
                                            charger_montants = montants_echantillon_bruts) {
  mod_echantillon_dynamique_server(id, collectivite_rv, reference, charger_nomenclatures, charger_montants, axe = "fonction")
}

#' Interface de la rubrique des dépenses d'investissement
#' @param id identifiant du module
mod_echantillon_investissement_ui <- function(id) mod_echantillon_dynamique_ui(id, section = "investissement")

#' Logique de la rubrique des dépenses d'investissement
#' @inheritParams mod_echantillon_dynamique_server
mod_echantillon_investissement_server <- function(id, collectivite_rv = NULL, reference = collectivites_reference,
                                                  charger_nomenclatures = nomenclatures_echantillon,
                                                  charger_montants = montants_echantillon_bruts) {
  mod_echantillon_dynamique_server(id, collectivite_rv, reference, charger_nomenclatures, charger_montants,
                                   section = "investissement")
}

#' Interface de la rubrique des dépenses d'investissement par fonction
#' @param id identifiant du module
mod_echantillon_investissement_fonction_ui <- function(id) {
  mod_echantillon_dynamique_ui(id, axe = "fonction", section = "investissement")
}

#' Logique de la rubrique des dépenses d'investissement par fonction
#' @inheritParams mod_echantillon_dynamique_server
mod_echantillon_investissement_fonction_server <- function(id, collectivite_rv = NULL, reference = collectivites_reference,
                                                           charger_nomenclatures = nomenclatures_echantillon,
                                                           charger_montants = montants_echantillon_bruts) {
  mod_echantillon_dynamique_server(id, collectivite_rv, reference, charger_nomenclatures, charger_montants,
                                   axe = "fonction", section = "investissement")
}

#' Composition d'un échantillon : état, observateurs des commandes, liste
#'
#' Partagée par les rubriques du mode Explorateur·ice. Les commandes
#' (ech_composition_ui) envoient ech_famille, ech_tranche, ech_nature,
#' ech_mode, ech_valeur, ech_ajout, ech_retrait et ech_annuler.
#' @param input,output,ns ceux du module (remplit output$composition et
#'   output$suggestions)
#' @param ref reactive du référentiel (avec la colonne nature pour les
#'   intercommunalités, si l'on veut filtrer par nature)
#' @param territoires territoires proposés par type
#' @param famille type de départ
#' @param desactiver griser les choix qui laisseraient moins de deux
#'   collectivités
#' @return list(ech = reactiveValues, echantillon = reactive)
#' @keywords internal
ech_composition_server <- function(input, output, ref, ns, territoires = TERRITOIRES_ECHANTILLON, famille = "departements",
                                   desactiver = FALSE) {
  ech <- shiny::reactiveValues(famille = famille, tranches = character(), natures = character(), mode = "france",
                               valeur = NULL, ajouts = character(), retraits = character())
  basculer <- function(x, k) if (k %in% x) setdiff(x, k) else c(x, k)
  shiny::observeEvent(input$ech_famille, {
    shiny::req(input$ech_famille %in% names(TYPES_ECHANTILLON))
    ech$famille <- input$ech_famille
    ech$tranches <- character(); ech$natures <- character(); ech$mode <- "france"; ech$valeur <- NULL
    ech$ajouts <- character(); ech$retraits <- character()
  })
  shiny::observeEvent(input$ech_tranche, ech$tranches <- basculer(ech$tranches, as.character(input$ech_tranche)))
  shiny::observeEvent(input$ech_nature, ech$natures <- basculer(ech$natures, as.character(input$ech_nature)))
  shiny::observeEvent(input$ech_mode, {
    shiny::req(input$ech_mode %in% names(territoires[[ech$famille]]))
    ech$mode <- input$ech_mode
    ech$valeur <- if (input$ech_mode == "outremer") "metropole" else NULL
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
  echantillon <- shiny::reactive(composer_echantillon(ref(), ech$famille, ech$tranches, ech$mode, ech$valeur,
                                                      ech$ajouts, ech$retraits, ech$natures))
  output$composition <- shiny::renderUI(ech_composition_ui(ech, ref(), ns, territoires, desactiver))
  output$suggestions <- shiny::renderUI({
    texte <- input$recherche_texte %||% ""
    shiny::req(nchar(trimws(texte)) >= 2)
    r <- ref()
    cand <- rechercher_collectivites(r[r$famille_dgfip == ech$famille, ], texte)
    cand <- utils::head(cand[!cand$siren %in% echantillon()$siren, ], 8)
    if (nrow(cand) == 0) return(shiny::span(class = "ech-vide", "Aucune collectivité de ce type"))
    shiny::tagList(lapply(seq_len(nrow(cand)), function(i) shiny::tags$button(
      type = "button", class = "ech-suggestion", onclick = ve_js(ns, "ech_ajout", sprintf("'%s'", cand$siren[i])),
      "+ ", cand$nom[i])))
  })
  list(ech = ech, echantillon = echantillon)
}

#' Description courte de l'échantillon (type, tranches, territoire)
#' @keywords internal
ech_description <- function(ech, ref, territoires = TERRITOIRES_ECHANTILLON) {
  t <- tranches_echantillon(ech$famille)
  terr <- territoires[[ech$famille]][[ech$mode]] %||% ""
  val <- if (ech$mode == "outremer") c(metropole = "Hexagone + Corse", outremer = "outre-mer")[[ech$valeur %||% "metropole"]]
         else if (!is.null(ech$valeur)) ref$nom[match(ech$valeur, ref$siren)]
  paste(c(TYPES_ECHANTILLON[[ech$famille]],
          if (length(ech$natures) > 0) tolower(paste(NATURES_ECHANTILLON[ech$natures], collapse = ", ")),
          if (length(ech$tranches) > 0) paste(t[ech$tranches], collapse = ", "),
          if (ech$mode == "outremer") val
          else if (ech$mode %in% names(CHAMP_TERRITOIRE)) paste(tolower(terr), val %||% "à choisir")
          else if (ech$mode %in% c("hexagone", "hexagone_corse", "outremer_seul")) terr,
          if (ech$mode == "choix") "composition au choix",
          if (length(ech$ajouts) > 0) sprintf("%d ajoutée%s", length(ech$ajouts), if (length(ech$ajouts) > 1) "s" else ""),
          if (length(ech$retraits) > 0) sprintf("%d retirée%s", length(ech$retraits), if (length(ech$retraits) > 1) "s" else "")),
        collapse = " · ")
}

#' Commandes de composition de l'échantillon
#'
#' @param territoires territoires proposés par type
#' @param desactiver griser les choix qui laisseraient moins de deux
#'   collectivités dans l'échantillon
#' @keywords internal
ech_composition_ui <- function(ech, ref, ns, territoires = TERRITOIRES_ECHANTILLON, desactiver = FALSE) {
  tranches <- tranches_echantillon(ech$famille)
  territoires <- territoires[[ech$famille]]
  natures <- if (ech$famille == "gfp" && "nature" %in% names(ref)) {
    presentes <- unique(ref$nature[ref$famille_dgfip == "gfp"])
    NATURES_ECHANTILLON[names(NATURES_ECHANTILLON) %in% presentes]
  }
  # Taille de l'échantillon si l'on modifiait un réglage
  taille <- function(...) {
    a <- utils::modifyList(list(tranches = ech$tranches, mode = ech$mode, valeur = ech$valeur, natures = ech$natures), list(...))
    nrow(composer_echantillon(ref, ech$famille, a$tranches, a$mode, a$valeur, ech$ajouts, ech$retraits, a$natures))
  }
  basculer <- function(x, k) if (k %in% x) setdiff(x, k) else c(x, k)
  motif <- "Moins de deux collectivités avec ce choix"
  trop_peu <- function(cles, f) if (desactiver) cles[vapply(cles, function(k) f(k) < 2, TRUE)] else character()
  modes_inactifs <- trop_peu(setdiff(names(territoires), c("choix", names(CHAMP_TERRITOIRE))),
                             function(k) taille(mode = k, valeur = if (k == "outremer") "metropole"))
  puces <- function(options, actives, champ, inactives) shiny::div(
    class = "ech-puces", role = "group",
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
  champ_valeur <- if (ech$mode %in% names(CHAMP_TERRITOIRE)) {
    v <- valeurs_territoire(ref, ech$famille, ech$mode)
    if (desactiver) {
      base <- composer_echantillon(ref, ech$famille, ech$tranches, natures = ech$natures)
      n <- table(base[[CHAMP_TERRITOIRE[[ech$mode]]]])
      compte <- as.integer(n[v]); compte[is.na(compte)] <- 0L
      v <- v[compte >= 2 | v %in% ech$valeur]
    }
    shiny::tags$select(
      class = "cad-select ech-valeur", `aria-label` = territoires[[ech$mode]],
      onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns("ech_valeur")),
      shiny::tags$option(value = "", selected = if (is.null(ech$valeur)) NA, "— choisir —"),
      lapply(seq_along(v), function(i) shiny::tags$option(value = v[[i]], selected = if (identical(v[[i]], ech$valeur)) NA, names(v)[i])))
  } else if (ech$mode == "outremer") {
    rd_interrupteur(ns, "ech_valeur", c(metropole = "Hexagone + Corse", outremer = "Outre-mer"), ech$valeur %||% "metropole",
                    "Territoire", classe = "mbl-segments cad-segments")
  }
  modifs <- c(ech$ajouts, ech$retraits)
  shiny::div(
    class = "cad-commandes ech-commandes",
    shiny::div(class = "cad-commande",
               shiny::span(class = "cad-commande-libelle", "Type"),
               rd_interrupteur(ns, "ech_famille", TYPES_ECHANTILLON, ech$famille, "Type de collectivité",
                               classe = "mbl-segments cad-segments")),
    if (length(natures) > 0) shiny::div(
      class = "cad-commande ech-tranches",
      shiny::span(class = "cad-commande-libelle", "Nature"),
      shiny::tagAppendAttributes(
        puces(natures, ech$natures, "ech_nature",
              trop_peu(names(natures), function(k) taille(natures = basculer(ech$natures, k)))),
        `aria-label` = "Natures juridiques (toutes si aucune n'est cochée)")),
    shiny::div(class = "cad-commande ech-tranches",
               shiny::span(class = "cad-commande-libelle", "Population"),
               if (is.null(tranches)) shiny::span(class = "ech-note", "Pas de strate de population pour ce type.")
               else shiny::tagAppendAttributes(
                 puces(tranches, ech$tranches, "ech_tranche",
                       trop_peu(names(tranches), function(k) taille(tranches = basculer(ech$tranches, k)))),
                 `aria-label` = "Tranches de population (toutes si aucune n'est cochée)")),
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

#' Résumé de l'échantillon, liste des collectivités et bouton de lancement
#' @param plafond taille maximale de l'échantillon
#' @param action ce que lance le bouton (« l'analyse », « le graphique »)
#' @keywords internal
ech_resume_ui <- function(e, ech, ref, lance, ns, plafond = PLAFOND_ECHANTILLON, action = "l'analyse") {
  n <- nrow(e)
  trop <- n > plafond
  a_jour <- !is.null(lance) && identical(sort(lance$sirens), sort(e$siren)) && identical(lance$famille, ech$famille)
  shiny::div(
    class = "ech-resume",
    shiny::p(class = paste("ech-compte", if (trop) "ech-compte--trop"),
             shiny::strong(sprintf("%s collectivité%s", format_nombre(n), if (n > 1) "s" else "")),
             sprintf(" · %s habitants", format_nombre(sum(e$population, na.rm = TRUE))),
             if (trop) sprintf(" · au-delà du plafond de %d, affinez l'échantillon (tranche, territoire).", plafond)),
    shiny::div(
      class = "ech-actions",
      shiny::tags$button(
        type = "button", class = "ech-lancer", disabled = if (n == 0 || trop) NA,
        onclick = ve_js(ns, "ech_lancer", "Math.random()"),
        paste(if (a_jour) "Relancer" else "Lancer", action)),
      if (!is.null(lance) && !a_jour) shiny::span(class = "ech-note", "L'échantillon a changé depuis le dernier lancement.")
    ),
    if (n > 0) shiny::tags$details(
      class = "sf-plus-loin ech-liste",
      shiny::tags$summary(sprintf("Liste des collectivités (%d)", min(n, plafond))),
      shiny::div(class = "ech-liste-corps", lapply(seq_len(min(n, plafond)), function(i) shiny::span(
        class = "ech-membre",
        e$nom[i], shiny::span(class = "ech-pop", format_nombre(e$population[i])),
        shiny::tags$button(type = "button", class = "ech-retirer", title = "Retirer de l'échantillon",
                           `aria-label` = paste("Retirer", e$nom[i]),
                           onclick = ve_js(ns, "ech_retrait", sprintf("'%s'", e$siren[i])), "×"))))
    )
  )
}

#' Réglages de la carte des postes en mode Explorateur·ice
#' @keywords internal
#' @param n_panel collectivités analysées ; n_m57 : en M57 sur toute la
#'   période (par fonction, n_panel peut être plus petit : pas de balance
#'   par fonction sous 3 500 habitants)
ech_options <- function(d, sens, p, lance, n_panel, ns, n_m57 = n_panel) {
  def <- SENS_CADRAN[[sens]]
  dt <- attr(d, "diffusion_total")
  par_fonction <- identical(p$axe, "fonction")
  nature <- if (par_fonction) p$nature %||% "" else ""
  hors_m57 <- lance$n - n_m57
  sans_fonction <- n_m57 - n_panel
  ecartees <- lance$n - n_panel
  pluriel <- function(n) if (n > 1) "s" else ""
  motifs <- c(if (hors_m57 > 0) sprintf("%d pas en M57 sur toute la période", hors_m57),
              if (sans_fonction > 0) sprintf("%d sans balance par fonction", sans_fonction))
  invest <- sens == "investissement"
  list(
    a_voir = if (invest) list(
      if (par_fonction) voir("La même analyse par compte de nature", "echantillon_investissement")
      else voir("La même analyse par fonction", "echantillon_investissement_fonction"),
      voir("Les dépenses et recettes de fonctionnement", if (par_fonction) "echantillon_dynamique_fonction" else "echantillon_dynamique"))
    else list(if (par_fonction) voir("La même analyse par compte de nature", "echantillon_dynamique")
                  else voir("La même analyse par fonction", "echantillon_dynamique_fonction")),
    table_pil = FALSE,
    par_ct = function(code) ve_js(ns, paste0("par_ct_", sens), sprintf("'%s'", code)),
    resume = shiny::span(class = "ech-diffusion", sprintf(
      " · somme de %d collectivités ; %s%s en hausse chez %s %% d'entre elles (%d sur %d), évolution médiane %s.",
      n_panel, def$total, if (nzchar(nature)) paste(" du chapitre", nature) else "", format_nombre(100 * dt[["part_hausse"]], 0), as.integer(dt[["n_hausse"]]),
      as.integer(dt[["n_ct"]]), pct_signe(dt[["mediane"]]))),
    source = sprintf(paste(
      "Source : balances comptables DGFiP%s, sommées par %s (API data.economie.gouv.fr) · budget principal ·",
      "opérations réelles nettes (OBNET − OOB) · M57 · panel constant de %d collectivités%s · %s%s.",
      "Échantillon : %s."),
      if (par_fonction) " en présentation croisée nature × fonction" else "",
      if (par_fonction) "fonction et par compte" else "compte",
      n_panel, if (ecartees > 0) sprintf(" (%d écartée%s : %s)", ecartees, pluriel(ecartees), paste(motifs, collapse = ", ")) else "",
      if (invest) sprintf("périmètre « %s » (définitions OFGL)", PERIMETRES_INVESTISSEMENT[[p$hypothese]])
      else paste("retraitements", p$hypothese),
      if (par_fonction) " · nomenclature fonctionnelle M57 (odm-budgetaire.org)" else "", lance$description),
    precautions = c(
      sprintf("La position des bulles vient de la somme des montants de l'échantillon, où les plus grosses collectivités pèsent le plus. La diffusion (« en hausse chez », évolution médiane) compte chaque collectivité pour une ; une tendance forte en somme mais peu diffusée est tirée par quelques-unes."),
      "La médiane et la part en hausse ne s'additionnent pas d'une maille à l'autre (la médiane d'un chapitre n'est pas la somme des médianes de ses comptes).",
      if (hors_m57 > 0) sprintf("Pour garder un panel constant, %d collectivité%s de l'échantillon, pas en M57 sur toute la période, %s écartée%s.",
                                hors_m57, pluriel(hors_m57), if (hors_m57 > 1) "sont" else "est", pluriel(hors_m57)),
      if (sans_fonction > 0) sprintf("%d collectivité%s sans balance par fonction sur toute la période (la DGFiP ne publie pas la présentation par fonction des communes de moins de 3 500 habitants) %s écartée%s.",
                                     sans_fonction, pluriel(sans_fonction), if (sans_fonction > 1) "sont" else "est", pluriel(sans_fonction)),
      if (par_fonction) "La finesse de ventilation varie d'une collectivité à l'autre. Aux mailles fines, un code non détaillé (« 42 » sans rubrique) reste à part ; la diffusion d'une rubrique ne compte que les collectivités qui l'utilisent."
    )
  )
}

#' Carte « une bulle par collectivité » pour un poste
#' @keywords internal
ech_carte_ct <- function(dct, d, sens, p, code, ns) {
  def <- SENS_CADRAN[[sens]]
  # Parts rapportées au chapitre de nature retenu, en cas de croisement
  def$total <- total_affiche(def$total, if (identical(p$axe, "fonction")) p$nature else "")
  postes <- d[!d$autres, ]
  ligne <- d[d$code == code, ]
  libelle <- paste(code, ligne$libelle[1])
  sans <- attr(dct, "sans_depart")
  choix <- shiny::tags$select(
    class = "cad-select ech-poste", `aria-label` = "Poste détaillé par collectivité",
    onchange = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'})", ns(paste0("par_ct_", sens))),
    lapply(seq_len(nrow(postes)), function(i) shiny::tags$option(
      value = postes$code[i], selected = if (identical(postes$code[i], code)) NA,
      paste(postes$code[i], postes$libelle[i]))))
  shiny::div(
    class = paste0("ve-carte sf-carte cad-carte ech-carte-ct cad-carte--", sens),
    shiny::tags$h3(class = "ve-titre", sprintf("%s : un poste, collectivité par collectivité", def$titre)),
    shiny::tags$p(class = "ve-question", "Qui tire la tendance ? Chaque bulle est une collectivité de l'échantillon."),
    shiny::div(class = "cad-commandes ech-commandes-ct",
               shiny::div(class = "cad-commande", shiny::span(class = "cad-commande-libelle", "Poste"), choix)),
    shiny::p(class = "cad-resume", shiny::HTML(sprintf(
      "%s : <strong>%s</strong> pour l'échantillon (somme), %s pour la collectivité médiane ; en hausse chez %s %% des %d collectivités qui le portent%s.",
      htmltools::htmlEscape(libelle), pct_signe(attr(dct, "taux_total")), pct_signe(ligne$mediane[1]),
      format_nombre(100 * ligne$part_hausse[1], 0), nrow(dct),
      if (sans > 0) sprintf(" (%d autre%s sans montant de départ, hors graphique)", sans, if (sans > 1) "s" else "") else ""))),
    shiny::div(class = "cad-legende cad-legende--ct", sprintf(
      "Abscisse : part du poste dans les %s de la collectivité au départ · ordonnée : évolution du poste · taille : montant d'arrivée · ligne : évolution de l'échantillon.",
      def$total)),
    shiny::div(class = "cad-graphique", graphique_cadran(
      dct, sens, p$taux, onclick = NULL, libelle_total = def$total, libelle_ligne = "Échantillon",
      quadrants = QUADRANTS_PAR_COLLECTIVITE[[sens]], max_etiquettes = 25)),
    shiny::tags$details(
      class = "sf-plus-loin cad-detail",
      shiny::tags$summary(sprintf("Tableau des collectivités (%d)", nrow(dct))),
      ech_tableau_ct(dct, def$total)
    )
  )
}

#' Tableau des collectivités pour un poste
#' @keywords internal
ech_tableau_ct <- function(dct, libelle_total) {
  entete <- function(texte, type = "nombre") shiny::tags$th(shiny::tags$button(type = "button", class = "cad-tri", `data-type` = type, texte))
  cellule <- function(texte, valeur) shiny::tags$td(`data-tri` = if (is.na(valeur)) "" else valeur, texte)
  shiny::tags$table(
    class = "cad-tableau",
    shiny::tags$thead(shiny::tags$tr(
      entete("Collectivité", "texte"), entete("Population"), entete("Départ"), entete("Arrivée"),
      entete(paste("Part des", libelle_total)), entete("Évolution"), entete("Par an"), entete("Contribution")
    )),
    shiny::tags$tbody(lapply(seq_len(nrow(dct)), function(i) {
      p <- dct[i, ]
      shiny::tags$tr(
        `data-code` = p$code,
        shiny::tags$td(`data-tri` = p$libelle, p$libelle),
        cellule(format_nombre(p$population), p$population),
        cellule(format_montant(p$v0, "k€"), p$v0), cellule(format_montant(p$v1, "k€"), p$v1),
        cellule(paste0(format_nombre(100 * p$part0, 1), " %"), p$part0),
        cellule(pct_signe(p$taux), p$taux), cellule(pct_signe(p$tcam), p$tcam),
        cellule(points_signe(p$contribution), p$contribution)
      )
    }))
  )
}
