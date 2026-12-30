# Rubrique « Comparer » du mode citoyen : situer la collectivité parmi un
# groupe de collectivités comparables (bases consolidées OFGL) :
#   - un sélecteur de groupe : même taille (strate), même département, même
#     intercommunalité, ou jusqu'à quatre collectivités choisies ;
#   - « Où se situe-t-elle ? » : une réglette par indicateur (moitié centrale
#     du groupe, médiane, position de la collectivité, seuils ANAFI) ;
#   - « Face à face » : la collectivité et trois ou quatre autres, indicateur
#     par indicateur, avec leur évolution ;
#   - « À garder en tête » : composition du groupe et précautions de lecture.

COULEURS_COMPARAISON <- c("#b5542d", "#2f6f8f", "#5a6e3a", "#7a4f8a", "#8c6d1f")
NB_CHOIX_MAX <- 4

#' Interface de la rubrique Comparer
#' @param id identifiant du module
mod_comparer_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf cmp", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Comparer
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_profil,charger_groupe,charger_series,reference chargeurs
#'   (remplaçables en test) : profil_comparaison(siren, famille),
#'   donnees_groupe_comparaison(famille, groupe, exercice),
#'   series_comparaison(sirens, famille)
mod_comparer_server <- function(id, collectivite_rv,
                                charger_profil = profil_comparaison,
                                charger_groupe = donnees_groupe_comparaison,
                                charger_series = series_comparaison,
                                reference = collectivites_reference) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    collectivite <- shiny::reactive({
      selection <- collectivite_rv()
      if (is.null(selection)) return(NULL)
      ref <- reference()
      ligne <- ref[ref$siren == selection$siren, ]
      c(selection, list(famille = famille_comparaison(ligne), population = ligne$population[1]))
    })

    profil <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      shiny::withProgress(message = "Chargement de la comparaison", detail = col$nom, value = 0.3, {
        famille <- col$famille
        p <- tryCatch(charger_profil(col$siren, famille), error = function(e) data.frame())
        if (nrow(p) == 0 && !is.na(FAMILLE_REPLI[famille])) {
          famille <- FAMILLE_REPLI[[famille]]
          p <- tryCatch(charger_profil(col$siren, famille), error = function(e) data.frame())
        }
        p <- completer_territoire(p, col$siren, reference())
        attr(p, "famille") <- famille
        p
      })
    })
    # Collectivité, avec la famille OFGL où elle a été trouvée
    collectivite_ofgl <- shiny::reactive({
      col <- collectivite()
      famille <- attr(profil(), "famille")
      if (!is.null(famille)) col$famille <- famille
      col
    })

    # Exercice affiché : le dernier publié par défaut
    choix_an <- shiny::reactiveVal(NULL)
    shiny::observeEvent(profil(), choix_an(NULL))
    an <- shiny::reactive({
      ex <- profil()$exercice
      a <- choix_an()
      if (!is.null(a) && a %in% ex) a else max(ex)
    })
    shiny::observeEvent(input$choix, choix_an(as.integer(input$choix)))
    shiny::observeEvent(input$nav, {
      ex <- sort(profil()$exercice)
      i <- match(an(), ex) + as.integer(input$nav)
      if (!is.na(i) && i >= 1 && i <= length(ex)) choix_an(ex[i])
    })

    # Groupe : strate par défaut ; collectivités choisies (même famille)
    type <- shiny::reactiveVal("strate")
    shiny::observeEvent(input$groupe, type(input$groupe))
    choix <- shiny::reactiveVal(character())
    shiny::observeEvent(collectivite_ofgl(), {
      col <- collectivite_ofgl()
      ref <- reference()
      garde <- choix()[ref$strate[match(choix(), ref$siren)] %in% col$strate & choix() != col$siren]
      choix(garde)
    })
    # Groupes proposés à la collectivité, pour l'exercice affiché ; un groupe
    # sans objet pour elle (Métropole de Lyon : pas de « même type ») est
    # remplacé par le premier proposé
    disponibles <- shiny::reactive({
      p <- profil()
      shiny::req(nrow(p) > 0)
      groupes_disponibles(collectivite_ofgl()$famille, p[p$exercice == an(), ])
    })
    type_effectif <- shiny::reactive({
      t <- type()
      if (t %in% c(names(disponibles()), "choix")) t else names(disponibles())[1] %||% "choix"
    })
    shiny::observeEvent(input$ajouter, {
      if (length(choix()) < NB_CHOIX_MAX && !input$ajouter %in% choix()) choix(c(choix(), input$ajouter))
    })
    shiny::observeEvent(input$retirer, choix(setdiff(choix(), input$retirer)))

    groupe <- shiny::reactive({
      col <- collectivite_ofgl()
      p <- profil()
      shiny::req(col, nrow(p) > 0)
      a <- an()
      t <- type_effectif()
      def <- definir_groupe(t, col$famille, p[p$exercice == a, ], c(col$siren, choix()))
      if (is.null(def) || (t == "choix" && length(choix()) == 0)) return(list(type = t, def = def, ind = NULL))
      montants <- shiny::withProgress(message = "Chargement du groupe de comparaison", detail = def$court, value = 0.4, {
        tryCatch(charger_groupe(col$famille, def, a), error = function(e) "erreur")
      })
      if (identical(montants, "erreur")) return(list(type = t, def = def, ind = NULL, erreur = TRUE))
      list(type = t, def = def, ind = if (!is.null(montants) && nrow(montants) > 0) indicateurs_comparaison(montants))
    })

    # Face-à-face : collectivités choisies, sinon les trois de taille la plus proche
    sirens_face <- shiny::reactive({
      col <- collectivite_ofgl()
      g <- groupe()
      autres <- if (g$type == "choix") choix() else if (!is.null(g$ind)) voisins_population(g$ind, col$siren, col$population)
      c(col$siren, autres)
    })
    series <- shiny::reactive({
      col <- collectivite_ofgl()
      sirens <- sirens_face()
      tryCatch(charger_series(sirens, col$famille), error = function(e) NULL)
    })

    # Recherche des collectivités à ajouter (« Mon choix »)
    recherche <- shiny::debounce(shiny::reactive(input$recherche), 200)
    output$suggestions <- shiny::renderUI({
      texte <- trimws(recherche() %||% "")
      col <- collectivite_ofgl()
      if (!nzchar(texte) || is.null(col)) return(NULL)
      ref <- reference()
      ref <- ref[ref$strate == col$strate &
                   !ref$siren %in% c(col$siren, choix()), , drop = FALSE]
      candidats <- utils::head(rechercher_collectivites(ref, texte), 6)
      if (nrow(candidats) == 0) return(shiny::div(class = "mbl-suggestions mbl-suggestions--vide", "Aucun résultat"))
      shiny::div(
        class = "mbl-suggestions cmp-suggestions",
        lapply(seq_len(nrow(candidats)), function(i) {
          libelle <- candidats$nom[i]
          libelle <- nom_avec_complement(libelle, candidats$complement[i])
          shiny::tags$button(type = "button", class = "mbl-suggestion-item cmp-suggestion",
                             # Vide la recherche (la liste se ferme) puis ajoute
                             onclick = paste0(sprintf("Shiny.setInputValue('%s', ''); ", ns("recherche")),
                                              ve_js(ns, "ajouter", sprintf("'%s'", candidats$siren[i]))),
                             libelle,
                             shiny::span(class = "mbl-suggestion-pop",
                                         if (!is.na(candidats$population[i])) paste(format_nombre(candidats$population[i]), "hab.")))
        })
      )
    })

    output$contenu <- shiny::renderUI({
      if (is.null(collectivite())) {
        return(sf_message_rubrique("Comparer", "Choisissez une collectivité dans la barre ci-dessus pour la comparer à d'autres."))
      }
      col <- collectivite_ofgl()
      p <- profil()
      if (nrow(p) == 0) {
        return(sf_message_rubrique("Comparer", sprintf("Les comptes de %s ne sont pas publiés par l'OFGL.", col$nom)))
      }
      g <- groupe()
      ref <- reference()
      cmp_page(col, p, an(), g, choix(), series(), sirens_face(), ref, ns, disponibles())
    })
  })
}

#' Nom d'affichage : celui du référentiel, sinon celui de l'OFGL
#' @keywords internal
cmp_noms <- function(sirens, ref, repli = NULL) {
  noms <- ref$nom[match(sirens, ref$siren)]
  if (!is.null(repli)) noms[is.na(noms)] <- repli[is.na(noms)]
  noms[is.na(noms)] <- sirens[is.na(noms)]
  noms
}

#' Page de la rubrique
#' @keywords internal
cmp_page <- function(col, profil, an, g, choix, series, sirens_face, ref, ns = shiny::NS(NULL),
                     groupes = groupes_comparaison(col$famille)) {
  def <- g$def
  barre <- cmp_barre_groupe(ns, groupes, g$type, choix, ref)
  entete <- entete_rubrique(
    col, "Comparer", pastille_annee(ns, an, profil$exercice),
    sprintf("%s · budget principal · %s", col$strate,
            if (!is.null(def)) paste("comparée aux", def$court) else "choisissez un groupe"),
    NULL, feuille = feuille_annee(ns, an, profil$exercice)
  )
  if (is.null(g$ind)) {
    message <- if (g$type == "choix") {
      sprintf("Ajoutez jusqu'à %d collectivités ci-dessus pour les comparer à %s.", NB_CHOIX_MAX, col$nom)
    } else if (isTRUE(g$erreur)) {
      "Le portail de l'OFGL n'a pas répondu. Réessayez dans un instant (choisissez un autre groupe puis revenez à celui-ci)."
    } else "Les données de ce groupe ne sont pas disponibles pour cet exercice."
    return(shiny::tagList(entete, barre, shiny::div(class = "cmp-vide", message)))
  }
  ind <- g$ind
  ind$nom <- cmp_noms(ind$siren, ref, ind$nom)
  if (!col$siren %in% ind$siren) {
    return(shiny::tagList(entete, barre, shiny::div(class = "cmp-vide",
      sprintf("Les comptes %d de %s ne sont pas publiés par l'OFGL.", an, col$nom))))
  }
  ligne_profil <- profil[profil$exercice == an, ]
  shiny::tagList(
    entete, barre,
    shiny::div(
      class = "sf-grille",
      cmp_carte_position(ind, col, def, g$type, an),
      cmp_carte_face(series, sirens_face, col, ref, an, g$type, ns),
      cmp_carte_groupe(ind, col, def, g$type, an,
                       precautions_comparaison(col$famille, col$siren, ligne_profil, g$type, ind))
    ),
    pied_sources(organismes = "OFGL", paste(
      "Bases consolidées de l'OFGL (budgets principaux, comptes réalisés, définitions OFGL) ;",
      "population totale de l'année. Les budgets annexes (eau, transports…) ne sont pas comptés.",
      "Survolez une réglette ou un point pour le détail."))
  )
}

#' Barre du choix de groupe : boutons segmentés, puis, pour « Mon choix »,
#' les collectivités retenues et la recherche
#' @keywords internal
cmp_barre_groupe <- function(ns, groupes, type, choix, ref) {
  options <- c(groupes, list(choix = "Mon choix"))
  shiny::div(
    class = "cmp-groupe",
    shiny::span(class = "cmp-groupe-libelle", "Comparer avec"),
    shiny::div(
      class = "mbl-segments mbl-segments--grand cmp-segments", role = "group", `aria-label` = "Groupe de comparaison",
      lapply(names(options), function(id) {
        shiny::tags$button(type = "button", class = if (id == type) "actif",
                           `aria-pressed` = if (id == type) "true" else "false",
                           onclick = ve_js(ns, "groupe", sprintf("'%s'", id)), options[[id]])
      })
    ),
    if (type == "choix") shiny::div(
      class = "cmp-choix",
      lapply(seq_along(choix), function(i) {
        shiny::span(class = "cmp-puce", style = sprintf("--puce:%s", COULEURS_COMPARAISON[i + 1]),
                    cmp_noms(choix[i], ref),
                    shiny::tags$button(type = "button", class = "cmp-puce-retirer", `aria-label` = "Retirer",
                                       onclick = ve_js(ns, "retirer", sprintf("'%s'", choix[i])), "×"))
      }),
      if (length(choix) < NB_CHOIX_MAX) shiny::div(
        class = "cmp-recherche",
        shiny::tags$input(type = "search", class = "cmp-recherche-champ", autocomplete = "off",
                          placeholder = if (length(choix) == 0) "Ajouter une collectivité…" else "Ajouter…",
                          `aria-label` = "Ajouter une collectivité à la comparaison",
                          oninput = sprintf("Shiny.setInputValue('%s', this.value)", ns("recherche"))),
        shiny::uiOutput(ns("suggestions"))
      )
    )
  )
}

#' Valeur formatée d'un indicateur
#' @keywords internal
cmp_format <- function(x, unite) {
  ifelse(is.na(x), "–", switch(unite,
    "€/hab" = paste0(format_nombre(x), " €"),
    "%" = format_pct(x),
    "ans" = paste(format_nombre(x, 1), "ans"),
    format_nombre(x, 1)))
}

#' Zones ANAFI d'un indicateur (de, a, niveau), ou NULL
#' @keywords internal
cmp_zones <- function(id, strate) {
  if (id == "taux_epargne") {
    s <- SEUILS_TAUX_EPARGNE
    return(list(c(-Inf, s[["alerte"]], 3), c(s[["alerte"]], s[["vigilance"]], 2), c(s[["vigilance"]], Inf, 1)))
  }
  if (id == "capacite") {
    s <- SEUILS_DESENDETTEMENT[[strate]] %||% SEUILS_DESENDETTEMENT$Commune
    return(list(c(-Inf, s[1], 1), c(s[1], s[2], 2), c(s[2], Inf, 3)))
  }
  NULL
}

#' Tuile « Où se situe-t-elle ? » : une réglette par indicateur
#' @keywords internal
cmp_carte_position <- function(ind, col, def, type, an) {
  moi <- ind[ind$siren == col$siren, ][1, ]
  autres <- ind[ind$siren != col$siren, ]
  choix <- type == "choix"
  regles <- lapply(seq_len(nrow(INDICATEURS_COMPARAISON)), function(k) {
    I <- INDICATEURS_COMPARAISON[k, ]
    cmp_reglette(I, moi[[I$id]], autres[[I$id]], autres$nom, col, def, choix)
  })
  dt_carte(
    "Où se situe-t-elle ?",
    sprintf("%s parmi les %s, en %d.", col$nom, def$court, an),
    shiny::tagList(paste("Chaque réglette va des 5 % des collectivités les plus basses aux 5 % les plus hautes du groupe",
          "(les valeurs extrêmes sont ramenées aux bords). La bande foncée contient la moitié du groupe,",
          "le trait marque la médiane (autant au-dessus qu'en dessous). Les fonds colorés reprennent les seuils de vigilance",
          "et d'alerte usuels (ANAFI) pour le taux d'épargne brute (15 % et 10 %) et la capacité de",
          "désendettement. Les définitions sont celles de l'OFGL (dépenses de fonctionnement réelles, investissement",
          "égal aux dépenses et subventions d'équipement versées, dette égale à l'encours au 31 décembre)."),
          shiny::tags$br(), shiny::tags$br(),
          lapply(seq_len(nrow(INDICATEURS_COMPARAISON)), function(k) shiny::tagList(
            shiny::tags$b(INDICATEURS_COMPARAISON$libelle[k]), ", ",
            tolower_premiere(INDICATEURS_COMPARAISON$question[k]), ".", shiny::tags$br()))),
    if (!choix) shiny::div(
      class = "sf-legende cmp-legende",
      shiny::span(class = "cmp-legende-el", shiny::span(class = "cmp-pt"), col$nom),
      shiny::span(class = "cmp-legende-el", shiny::span(class = "cmp-bd"), "la moitié du groupe"),
      shiny::span(class = "cmp-legende-el", shiny::span(class = "cmp-md"), "médiane")
    ),
    shiny::tagList(shiny::div(class = "cmp-regles", regles), donnees_tableau(cmp_tableau_position(moi, autres, an))),
    NULL,
    dirfi = dirfi(
      precautions = c(
        "La comparaison situe la collectivité, sans porter d'appréciation sur sa gestion. Les écarts tiennent souvent aux compétences exercées, au territoire et aux choix politiques.",
        PRECAUTION_PAR_HABITANT,
        if (choix) "Chaque point gris est une des collectivités choisies, dont le nom s'affiche au survol."),
      hypotheses = if (!choix) sprintf("Groupe de %s %s en %d. Seuls les budgets principaux sont retenus, sans l'eau, les transports ni les autres budgets annexes.",
                                       format_nombre(nrow(ind)), sub(" .*$", "", def$court), an),
      a_voir = if (col$famille == "communes") "Le groupe « Même intercommunalité », pour comparer aux communes voisines."
    )
  )
}

#' Données exportées de « Où se situe-t-elle ? » : valeur de la collectivité
#' et repères du groupe, indicateur par indicateur
#' @keywords internal
cmp_tableau_position <- function(moi, autres, an) {
  do.call(rbind, lapply(seq_len(nrow(INDICATEURS_COMPARAISON)), function(k) {
    I <- INDICATEURS_COMPARAISON[k, ]
    v <- autres[[I$id]]
    v <- v[is.finite(v)]
    x <- moi[[I$id]]
    q <- if (length(v) > 0) stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE) else rep(NA, 3)
    data.frame(`Année` = an, Indicateur = I$libelle, `Unité` = I$unite,
               `Valeur de la collectivité` = if (length(x) == 1 && is.finite(x)) round(x, 2) else NA,
               `Collectivités du groupe` = length(v),
               Minimum = if (length(v)) round(min(v), 2) else NA, `Premier quartile` = round(q[1], 2),
               `Médiane` = round(q[2], 2), `Troisième quartile` = round(q[3], 2),
               Maximum = if (length(v)) round(max(v), 2) else NA,
               `Part du groupe en dessous (%)` = if (length(v) && length(x) == 1 && is.finite(x)) round(100 * mean(v < x), 1) else NA,
               check.names = FALSE)
  }))
}

#' Une réglette : en-tête (indicateur, valeur), piste, bornes, phrase
#' @keywords internal
cmp_reglette <- function(I, x, valeurs, noms, col, def, choix = FALSE) {
  pos <- position_dans_groupe(valeurs, x)
  zones <- cmp_zones(I$id, col$strate)
  niveau <- if (!is.null(zones) && is.finite(x)) {
    zones[[which(vapply(zones, function(z) x >= z[1] && x < z[2], TRUE))[1]]][3]
  }
  tete <- shiny::div(
    class = "cmp-regle-tete",
    shiny::span(class = "cmp-regle-nom", title = I$question, I$libelle),
    shiny::span(class = paste("cmp-regle-valeur", if (!is.null(niveau)) c("", "cmp-vigilance", "cmp-alerte")[niveau]),
                cmp_format(x, I$unite))
  )
  if (pos$n == 0) {
    return(shiny::div(class = "cmp-regle", tete, shiny::p(class = "cmp-regle-phrase", "Pas de collectivité comparable.")))
  }
  bas <- if (choix) pos$min else pos$bas
  haut <- if (choix) pos$max else pos$haut
  if (is.finite(x)) { bas <- min(bas, x); haut <- max(haut, x) }
  marge <- max((haut - bas) * 0.04, 1e-9)
  bas <- bas - marge; haut <- haut + marge
  if (I$unite == "€/hab" && bas < 0 && min(valeurs, x, na.rm = TRUE) >= 0) bas <- 0
  pc <- function(v) 100 * (min(max(v, bas), haut) - bas) / (haut - bas)
  fond <- if (!is.null(zones)) {
    couleurs <- c("rgba(125,154,90,.18)", "rgba(217,164,65,.22)", "rgba(201,73,59,.18)")
    arrets <- unlist(lapply(zones, function(z) {
      sprintf("%s %.1f%% %.1f%%", couleurs[z[3]], pc(max(z[1], bas)), pc(min(z[2], haut)))
    }))
    sprintf("background:linear-gradient(90deg,%s)", paste(arrets, collapse = ","))
  }
  f <- function(v) cmp_format(v, I$unite)
  piste <- shiny::div(
    class = "cmp-regle-piste", style = fond,
    if (!choix) shiny::span(class = "cmp-regle-bande",
                            style = sprintf("left:%.1f%%;width:%.1f%%", pc(pos$q1), pc(pos$q3) - pc(pos$q1)),
                            title = sprintf("La moitié du groupe : de %s à %s", f(pos$q1), f(pos$q3))),
    if (!choix) shiny::span(class = "cmp-regle-mediane", style = sprintf("left:%.1f%%", pc(pos$mediane)),
                            title = sprintf("Médiane du groupe : %s", f(pos$mediane))),
    if (choix) lapply(seq_along(valeurs), function(i) {
      if (!is.finite(valeurs[i])) return(NULL)
      shiny::span(class = "cmp-regle-autre", style = sprintf("left:%.1f%%;--puce:%s", pc(valeurs[i]), COULEURS_COMPARAISON[i + 1]),
                  title = sprintf("%s : %s", noms[i], f(valeurs[i])))
    }),
    if (is.finite(x)) shiny::span(class = "cmp-regle-point", style = sprintf("left:%.1f%%", pc(x)),
                                  title = sprintf("%s : %s", col$nom, f(x)))
  )
  bornes <- shiny::div(class = "cmp-regle-bornes", shiny::span(f(bas + marge)), shiny::span(f(haut - marge)))
  # Phrase courte sous la réglette ; la phrase complète au survol
  shiny::div(class = "cmp-regle", tete, piste, bornes,
             shiny::p(class = "cmp-regle-phrase", title = cmp_phrase(I, x, pos, valeurs, col, def, choix),
                      cmp_phrase_courte(I, x, pos, valeurs, def, choix)))
}

#' Phrase courte : « Au-dessus de 71 % des communes de même taille »
#' @keywords internal
cmp_phrase_courte <- function(I, x, pos, valeurs, def, choix = FALSE) {
  if (!is.finite(x)) return(if (I$id == "capacite") "Ne se calcule pas, l'épargne étant nulle ou négative." else "Non disponible.")
  if (choix) {
    tous <- c(x, valeurs[is.finite(valeurs)])
    rang <- sum(tous > x) + 1
    return(sprintf("%s valeur sur %d", if (rang == 1) "1re" else paste0(rang, "e"), length(tous)))
  }
  groupe <- groupe_meme_taille(def$libelle)
  p <- pos$centile
  if (round(p) == 50) return(sprintf("Au milieu %s", groupe))
  if (round(p) >= 100) return(sprintf("Au-dessus de toutes les autres %s", sub("^des ", "", groupe)))
  if (round(100 - p) >= 100) return(sprintf("En dessous de toutes les autres %s", sub("^des ", "", groupe)))
  if (p > 50) sprintf("Au-dessus de %s %% %s", format_nombre(p), groupe)
  else sprintf("En dessous de %s %% %s", format_nombre(100 - p), groupe)
}

#' Phrase de positionnement
#' @keywords internal
cmp_phrase <- function(I, x, pos, valeurs, col, def, choix = FALSE) {
  if (!is.finite(x)) {
    if (I$id == "capacite") return(sprintf("L'épargne brute de %s est nulle ou négative. L'indicateur ne peut donc pas être calculé.", col$nom))
    return("Valeur non disponible.")
  }
  if (choix) {
    tous <- c(x, valeurs[is.finite(valeurs)])
    rang <- sum(tous > x) + 1
    return(sprintf("%s arrive %s sur %d, de la valeur la plus élevée à la plus faible.", col$nom,
                   if (rang == 1) "1re" else paste0(rang, "e"), length(tous)))
  }
  p <- pos$centile
  phrase <- if (p >= 50) sprintf("%s %s que %s %% %s.", col$nom, I$plus, format_nombre(p), def$libelle)
            else sprintf("%s %s que %s %% %s.", col$nom, I$moins, format_nombre(100 - p), def$libelle)
  # Au bout de la réglette : « plus que l'ensemble des … » plutôt que « 100 % »
  ensemble <- sub("^des ", "l'ensemble des autres ", def$libelle)
  if (round(p) >= 100) phrase <- sprintf("%s %s que %s.", col$nom, I$plus, ensemble)
  if (round(100 - p) >= 100) phrase <- sprintf("%s %s que %s.", col$nom, I$moins, ensemble)
  if (round(p) == 50) phrase <- sprintf("%s est au milieu du groupe (médiane de %s).", col$nom, cmp_format(pos$mediane, I$unite))
  phrase
}

#' Tuile « Face à face » : tableau indicateurs × collectivités, avec mini-
#' courbes ; un clic sur une ligne affiche les courbes comparées
#' @keywords internal
cmp_carte_face <- function(series, sirens, col, ref, an, type, ns) {
  if (is.null(series) || nrow(series) == 0 || length(sirens) < 2) {
    return(dt_carte("Face à face", "La collectivité et quelques autres, indicateur par indicateur.", "",
                    NULL, shiny::div(class = "cmp-vide", "Pas d'autre collectivité à comparer."), ""))
  }
  sirens <- sirens[sirens %in% series$siren]
  noms <- cmp_noms(sirens, ref, series$nom[match(sirens, series$siren)])
  couleurs <- COULEURS_COMPARAISON[seq_along(sirens)]
  exercices <- sort(unique(series$exercice))
  valeur <- function(s, id, a) {
    v <- series[[id]][series$siren == s & series$exercice == a]
    if (length(v) == 0) NA_real_ else v[1]
  }
  entete <- shiny::tags$tr(
    shiny::tags$th(scope = "col", class = "cmp-face-coin", an),
    lapply(seq_along(sirens), function(j) {
      pop <- valeur(sirens[j], "population", an)
      shiny::tags$th(scope = "col", class = if (j == 1) "cmp-face-moi", style = sprintf("--puce:%s", couleurs[j]),
                     shiny::span(class = "cmp-face-nom", noms[j]),
                     shiny::span(class = "cmp-face-pop", if (!is.na(pop)) paste(format_nombre(pop), "hab.")))
    })
  )
  lignes <- lapply(seq_len(nrow(INDICATEURS_COMPARAISON)), function(k) {
    I <- INDICATEURS_COMPARAISON[k, ]
    shiny::tags$tr(
      class = if (k == 1) "actif", `data-indicateur` = I$id, tabindex = "0",
      onclick = "cmpChoisirIndicateur(this)", onkeydown = "if (event.key === 'Enter') cmpChoisirIndicateur(this)",
      shiny::tags$th(scope = "row", I$libelle),
      lapply(seq_along(sirens), function(j) {
        shiny::tags$td(class = if (j == 1) "cmp-face-moi", style = sprintf("--puce:%s", couleurs[j]),
                       shiny::span(class = "cmp-face-valeur", cmp_format(valeur(sirens[j], I$id, an), I$unite)))
      })
    )
  })
  courbes <- lapply(seq_len(nrow(INDICATEURS_COMPARAISON)), function(k) {
    I <- INDICATEURS_COMPARAISON[k, ]
    s <- lapply(seq_along(sirens), function(j) {
      v <- vapply(exercices, function(a) valeur(sirens[j], I$id, a), 0)
      list(nom = noms[j], valeurs = v, forme = "courbe", echelle = 1, couleur = couleurs[j],
           figure = "rond",
           detail = sprintf("%s · %s %s\n%s", noms[j], I$libelle, exercices, cmp_format(v, I$unite)))
    })
    shiny::div(class = "cmp-face-courbe", `data-indicateur` = I$id, hidden = if (k > 1) NA,
               shiny::tags$p(class = "cmp-face-courbe-titre", I$libelle, shiny::span(I$question)),
               graphique_explorer(exercices, s, list(list(unite = I$unite, couleur = "#6b625b")),
                                  titre = I$libelle, largeur = 760, hauteur = 280))
  })
  dt_carte(
    "Face à face",
    if (type == "choix") sprintf("%s et les collectivités choisies, indicateur par indicateur.", col$nom)
    else sprintf("%s et les trois collectivités du groupe de taille la plus proche. « Mon choix » pour en comparer d'autres.", col$nom),
    paste("Mêmes définitions que la tuile « Où se situe-t-elle ? », sur tous les exercices publiés par l'OFGL.",
          "Cliquez sur une ligne pour comparer les évolutions sur une même échelle."),
    NULL,
    shiny::tagList(
      shiny::div(class = "cmp-face-defile", shiny::tags$table(class = "cmp-face", shiny::tags$thead(entete), shiny::tags$tbody(lignes))),
      shiny::div(class = "cmp-face-courbes", courbes),
      if (identical(col$strate, "Commune")) ic_avertissement_comparaison(sirens, noms)
    ),
    NULL,
    classe = "cmp-carte-face"
  )
}

#' Tuile « À garder en tête » : composition du groupe et précautions
#' @keywords internal
cmp_carte_groupe <- function(ind, col, def, type, an, precautions) {
  pops <- ind$population[is.finite(ind$population)]
  plus_grandes <- utils::head(ind[order(-ind$population), ], 5)
  dt_carte(
    "À garder en tête",
    "Qui compose le groupe et ce que la comparaison ne dit pas.",
    paste("Une comparaison de montants par habitant situe la collectivité, sans porter d'appréciation sur sa gestion.",
          "Les écarts tiennent souvent aux compétences exercées, au territoire (ville-centre, tourisme,",
          "relief) et aux choix politiques."),
    NULL,
    shiny::div(
      class = "cmp-groupe-compo",
      shiny::tags$p(shiny::tags$strong(sprintf("%s %s", format_nombre(nrow(ind)), def$court)),
                    if (length(pops) > 0) sprintf(" · de %s à %s habitants en %d", format_nombre(min(pops)),
                                                  format_nombre(max(pops)), an)),
      if (nrow(ind) > 1) shiny::tags$p(class = "cmp-groupe-liste",
                                       if (col$famille == "departements") "Les plus peuplés sont " else "Les plus peuplées sont ",
                                       paste(sprintf("%s (%s hab.)", plus_grandes$nom, format_nombre(plus_grandes$population)),
                                             collapse = ", ")),
      if (length(precautions) > 0) shiny::tags$ul(class = "cmp-precautions", lapply(precautions, shiny::tags$li))
    ),
    NULL,
    dirfi = if (col$famille == "communes") dirfi(
      a_voir = "L'intercommunalité de la commune, à rechercher en haut de page. Les deux niveaux réunis donnent une image plus juste de l'action publique locale."),
    image = FALSE
  )
}
