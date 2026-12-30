# Rubrique « Santé financière » du mode citoyen : trois chapitres (marges du
# fonctionnement, dette, investissement) regroupant sept tuiles
# pluriannuelles (définitions OFGL ; balance DGFiP, complétée par l'OFGL
# pour les exercices antérieurs ; moyennes de strate OFGL) :
#   1. taux d'épargne brute
#   2. capacité de désendettement (tuile partagée avec la rubrique Dette)
#   3. taux d'épargne nette (après remboursement de la dette)
#   4. fonctionnement et remboursement de la dette, rapportés aux recettes (R7)
#   5. rigidité des dépenses (personnel et intérêts / dépenses)
#   6. évolution des dépenses et des recettes de fonctionnement (effet de ciseaux)
#   7. financement de l'investissement par l'épargne
# La tuile fonds de roulement (sf_carte_fonds_roulement) est réservée au
# futur mode pro : elle n'est plus affichée ici.
# Période et années électorales comme la rubrique Dette.

#' Interface de la rubrique Santé financière
#' @param id identifiant du module
mod_sante_financiere_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "sf dt", shiny::uiOutput(ns("contenu")))
}

#' Logique de la rubrique Santé financière
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_strates,reference chargeurs
#'   (remplaçables en test)
mod_sante_financiere_server <- function(id, collectivite_rv,
                                        charger_historique = historique_vue_ensemble,
                                        charger_strates = series_strate_ofgl,
                                        reference = collectivites_reference) {
  shiny::moduleServer(id, function(input, output, session) {
    socle <- rubrique_pluriannuelle(input, collectivite_rv, charger_historique, charger_strates, reference,
                                    completer = completer_ratios)

    output$contenu <- shiny::renderUI({
      col <- socle$collectivite()
      if (is.null(col)) {
        return(sf_message("Choisissez une collectivité dans la barre ci-dessus pour analyser sa santé financière."))
      }
      d <- socle$donnees()
      if (is.null(d$ind) || nrow(d$ind) == 0) {
        return(sf_message(texte_indisponible(sprintf("Les comptes de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      sf_page(d$ind, d$strates, col, socle$periode(), session$ns,
              socle$elections(), socle$unite())
    })
  })
}

sf_message <- function(texte) {
  shiny::div(class = "mbl-section-placeholder",
             shiny::tags$h2("Santé financière"),
             shiny::tags$p(class = "mbl-section-contexte", texte))
}

# Couleurs des séries (thème de l'application)
COULEURS_EPARGNE <- c(gestion = "#5a6e3a", brute = "#b5542d")
COULEURS_SANTE <- c(collectivite = "#b5542d", strate = "#8c7d6e", investissement = "#e4b7a3",
                    epargne_nette = "#c5d1a8", autofinancement = "#5a6e3a")

sf_page <- function(ind, strates, col, periode = range(ind$exercice), ns = shiny::NS(NULL),
                    afficher_elections = FALSE, unite = "M€") {
  ind <- ind[order(ind$exercice), ]
  exercices_disponibles <- ind$exercice
  ind <- restreindre_periode(ind, periode)
  strates <- restreindre_periode(strates, periode)
  st <- if (!is.null(strates) && nrow(strates) > 0) strates[match(ind$exercice, strates$exercice), ] else NULL
  elections <- annees_electorales(col$strate)

  annees_ofgl <- ind$exercice[ind$source == "OFGL"]
  sources <- unique(ind$source)
  shiny::tagList(
    entete_pluriannuel(ns, col, "Santé financière", mention_strate(strates), exercices_disponibles,
                       periode, elections, afficher_elections, unite),
    sf_en_bref(ind, col),
    # Les quatre tuiles essentielles, rangées deux à deux
    shiny::div(
      class = paste("sf-grille", if (afficher_elections) "dt-elections"),
      sf_carte_epargne(ind, elections, unite),
      sf_carte_evolution(ind, st, col$nom, elections),
      dt_carte_capacite(ind, st, col, elections, unite),
      sf_carte_financement(ind, st, elections, unite)
    ),
    # Les indicateurs plus techniques, repliés
    shiny::tags$details(
      class = "sf-plus-loin",
      shiny::tags$summary(
        shiny::span(class = "sf-plus-loin-titre", "Pour aller plus loin"),
        shiny::span(class = "sf-plus-loin-detail", "rigidité des dépenses, dépenses obligatoires, épargne nette")
      ),
      shiny::div(
        class = paste("sf-grille", if (afficher_elections) "dt-elections"),
        sf_carte_rigidite(ind, st, col$nom, elections, unite),
        sf_carte_marge(ind, st, col$nom, elections, unite),
        sf_carte_epargne_nette(ind, st, col$nom, elections, unite)
      )
    ),
    pied_sources(organismes = c(if ("balance DGFiP" %in% sources) "DGFiP", "OFGL"), sprintf(
      "%s%s ; moyennes des collectivités comparables d'après les bases consolidées OFGL. Survolez un point ou une barre pour le détail.",
      paste(c(if ("balance DGFiP" %in% sources) "balance comptable DGFiP (budget principal, réalisé, définitions OFGL)",
              if ("OFGL" %in% sources) "agrégats OFGL"), collapse = " et "),
      if (length(annees_ofgl) > 0) sprintf(" (OFGL pour %s)", paste(unique(range(annees_ofgl)), collapse = "-")) else ""
    ))
  )
}

#' « En bref » de la santé financière : trois voyants (épargne, dette,
#' tendance) aux repères ANAFI, chacun avec une phrase
#' @keywords internal
sf_en_bref <- function(ind, col) {
  ind <- ind[order(ind$exercice), ]
  d <- utils::tail(ind, 1)
  an <- d$exercice
  voyant <- function(niveau, titre, phrase) {
    niveau <- if (is.na(niveau %||% NA)) "inconnu" else niveau
    etat <- c(bon = "vert, situation saine", vigilance = "orange, à surveiller", alerte = "rouge, alerte",
              inconnu = "éteint, non disponible")[[niveau]]
    # Feu tricolore : rouge en haut, vert en bas ; seule la lampe du niveau
    # atteint est allumée
    feu <- shiny::span(
      class = "sf-feu", role = "img", `aria-label` = paste("Feu", etat), title = paste("Feu", etat),
      shiny::span(class = paste("sf-feu-lampe sf-feu-rouge", if (niveau == "alerte") "sf-feu-allume")),
      shiny::span(class = paste("sf-feu-lampe sf-feu-orange", if (niveau == "vigilance") "sf-feu-allume")),
      shiny::span(class = paste("sf-feu-lampe sf-feu-vert", if (niveau == "bon") "sf-feu-allume"))
    )
    shiny::div(
      class = paste0("sf-voyant sf-voyant--", niveau),
      feu,
      shiny::div(shiny::tags$b(class = "sf-voyant-titre", titre), shiny::tags$p(class = "sf-voyant-texte", phrase))
    )
  }
  # Épargne
  n_epargne <- niveau_alerte(d$taux_epargne, "taux_epargne")
  p_epargne <- if (is.na(d$taux_epargne)) "Taux d'épargne non disponible." else sprintf(
    "En %s, son épargne brute atteint %s de ses recettes de fonctionnement%s.", an, format_pct(d$taux_epargne),
    switch(n_epargne, bon = ", au-dessus du repère de vigilance de 15 %",
           vigilance = ", entre le seuil d'alerte (10 %) et le repère de vigilance (15 %)",
           alerte = ", sous le seuil d'alerte de 10 %", ""))
  # Dette
  seuils <- SEUILS_DESENDETTEMENT[[col$strate]] %||% SEUILS_DESENDETTEMENT$Commune
  cdd <- d$capacite_desendettement
  n_dette <- if (isTRUE(d$encours_dette == 0)) "bon" else niveau_alerte(cdd, "desendettement", col$strate)
  p_dette <- if (isTRUE(d$encours_dette == 0)) "Elle n'a pas de dette." else if (is.na(cdd)) {
    paste("Son épargne brute est négative. Elle ne peut donc plus rembourser sa dette sur ses ressources",
          "de fonctionnement, ce qui constitue un signal d'alerte.")
  } else sprintf("Sa dette représente %s d'épargne brute, %s.", format_annees(cdd),
                 switch(niveau_alerte(cdd, "desendettement", col$strate),
                        vigilance = sprintf("entre %s et %s ans, en zone de vigilance", seuils[1], seuils[2]),
                        alerte = sprintf("au-delà du seuil d'alerte de %s ans", seuils[2]),
                        sprintf("sous le repère de vigilance de %s ans", seuils[1])))
  if (is.na(cdd) && !isTRUE(d$encours_dette == 0)) n_dette <- "alerte"
  # Tendance : rythme annuel moyen des dépenses et des recettes de fonctionnement
  recents <- utils::tail(ind[!is.na(ind$rrf) & !is.na(ind$drf) & ind$rrf > 0 & ind$drf > 0, ], 4)
  n_tendance <- NA_character_
  p_tendance <- "Pas assez d'années pour dégager une tendance."
  if (nrow(recents) >= 2) {
    k <- nrow(recents) - 1
    g <- function(x) 100 * ((x[length(x)] / x[1])^(1 / k) - 1)
    g_drf <- g(recents$drf); g_rrf <- g(recents$rrf)
    ecart <- g_drf - g_rrf
    n_tendance <- if (ecart <= 0.5) "bon" else if (ecart <= 2) "vigilance" else "alerte"
    # Le poste le plus dynamique ouvre la phrase ; « progressent » si les deux
    # augmentent, « évoluent » sinon
    verbe <- if (g_drf >= 0 && g_rrf >= 0) "progressent" else "évoluent"
    p_tendance <- paste(
      if (ecart <= 0) {
        sprintf("Depuis %s, ses recettes de fonctionnement %s plus vite que ses dépenses (%s par an contre %s).",
                recents$exercice[1], verbe, format_pct_signe(g_rrf), format_pct_signe(g_drf))
      } else {
        sprintf("Depuis %s, ses dépenses de fonctionnement %s %splus vite que ses recettes (%s par an contre %s).",
                recents$exercice[1], verbe,
                switch(n_tendance, bon = "légèrement ", vigilance = "un peu ", alerte = "nettement "),
                format_pct_signe(g_drf), format_pct_signe(g_rrf))
      },
      switch(n_tendance, bon = "Ses marges se maintiennent.", vigilance = "Ses marges se réduisent.",
             alerte = "Ses marges se contractent."))
  }
  shiny::div(
    class = "mbl-en-bref sf-en-bref",
    shiny::span(class = "mbl-en-bref-titre", "En bref"),
    shiny::div(class = "sf-voyants",
               voyant(n_epargne, "Épargne", p_epargne),
               voyant(n_dette, "Dette", p_dette),
               voyant(n_tendance, "Tendance", p_tendance))
  )
}

#' Chapitre de la rubrique : numéro, question, introduction, puis les tuiles
#' (en demi-largeur, rangées deux à deux)
#' @keywords internal
sf_chapitre <- function(ns, numero, afficher_elections, question, introduction, ...) {
  shiny::tags$section(
    class = "sf-chapitre", id = ns(paste0("chapitre-", numero)),
    shiny::div(
      class = "sf-chapitre-entete",
      shiny::span(class = "sf-chapitre-numero", `aria-hidden` = "true", numero),
      shiny::div(
        shiny::tags$h2(class = "sf-chapitre-titre", question),
        shiny::tags$p(class = "sf-chapitre-intro", introduction)
      )
    ),
    shiny::div(class = paste("sf-grille", if (afficher_elections) "dt-elections"), ...)
  )
}

#' Tuile : taux d'épargne brute, année après année
sf_carte_epargne <- function(ind, reperes = NULL, unite = "M€", large = FALSE) {
  ind <- ind[order(ind$exercice), ]
  detail <- function(nom, nom_montant, taux, montant) {
    sprintf("%s %s : %s\n%s %s · %s", nom, ind$exercice, format_pct(taux), nom_montant,
            format_montant(montant, unite), ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP"))
  }
  series <- list(
    list(nom = "Taux d'épargne brute", valeurs = ind$taux_epargne,
         couleur = COULEURS_EPARGNE[["brute"]],
         detail = detail("Taux d'épargne brute", "Épargne brute", ind$taux_epargne, ind$epargne_brute))
  )
  zones <- list(
    list(de = -100, a = SEUILS_TAUX_EPARGNE[["alerte"]], couleur = "rgba(201, 73, 59, 0.09)",
         libelle = "Zone d'alerte, épargne brute sous 10 % des recettes"),
    list(de = SEUILS_TAUX_EPARGNE[["alerte"]], a = SEUILS_TAUX_EPARGNE[["vigilance"]],
         couleur = "rgba(217, 164, 65, 0.14)",
         libelle = "Zone de vigilance, épargne brute entre 10 et 15 % des recettes")
  )
  dernier <- utils::tail(ind, 1)
  legende <- shiny::div(
    class = "sf-legende",
    lapply(seq_along(series), function(k) {
      s <- series[[k]]
      shiny::div(
        class = "sf-legende-item",
        shiny::span(class = "sf-legende-trait", style = sprintf("background:%s", s$couleur)),
        shiny::span(class = "sf-legende-nom", s$nom),
        shiny::span(class = "sf-legende-valeur", style = sprintf("color:%s", s$couleur),
                    sprintf("%s en %s", format_pct(utils::tail(s$valeurs, 1)), dernier$exercice))
      )
    }),
    shiny::div(class = "sf-legende-item sf-legende-zones",
               shiny::span(class = "sf-zone sf-zone--vigilance"), "vigilance",
               shiny::span(class = "sf-zone sf-zone--alerte"), "alerte")
  )
  avis <- dirfi(
    analyse = if (!is.na(dernier$taux_epargne)) sprintf(
      "En %s, son épargne brute s'élève à %s, soit %s de ses recettes de fonctionnement.%s",
      dernier$exercice, format_montant(dernier$epargne_brute, unite), format_pct(dernier$taux_epargne),
      sf_phrase_evolution(ind$epargne_brute, ind$exercice, "Elle")),
    precautions = c(
      "Les seuils de 15 % (vigilance) et de 10 % (alerte) sont des repères d'usage en analyse financière, sans valeur réglementaire.",
      "Une recette ou une dépense exceptionnelle peut faire varier le taux d'une année à l'autre. L'évolution sur plusieurs exercices est plus significative."),
    a_voir = list("La tuile « Évolution des dépenses et des recettes », qui explique les variations du taux.",
                  voir("Situer la collectivité parmi celles de même taille", "comparer"))
  )
  shiny::div(
    class = "ve-carte sf-carte",
    shiny::div(class = "ve-carte-actions", bouton_comprendre("Épargne brute", avis = avis, calcul = paste(
      "L'épargne brute est l'écart entre recettes et dépenses de fonctionnement, intérêts de la",
      "dette compris. Le taux rapporte l'épargne brute aux recettes de fonctionnement",
      "(définitions OFGL).")), bouton_image()),
    shiny::tags$h3(class = "ve-titre", "Épargne brute"),
    bascules_tuile(case_valeurs()),
    legende,
    graphique_deux_formats(function(largeur, hauteur) graphique_taux(
      ind$exercice, series, zones, titre = "Évolution du taux d'épargne brute", reperes = reperes,
      largeur = largeur, hauteur = hauteur, afficher_valeurs = TRUE), large)
  )
}

#' Tuile à un ratio : la collectivité et la moyenne de sa strate
#'
#' @param id colonne du ratio (catalogue des variables)
#' @param st strates alignées sur ind (ou NULL)
#' @param nom nom de la collectivité
#' @param detail_collectivite texte de la seconde ligne des bulles
#' @keywords internal
sf_carte_ratio <- function(id, ind, st, nom, titre, question, aide, explication = NULL, zones = list(), haut_min = 20,
                           depuis_zero = TRUE,
                           detail_collectivite = NULL, reperes = NULL, classe = NULL, legende_zones = NULL,
                           dirfi = NULL) {
  ex <- ind$exercice
  valeurs <- colonne(ind, id)
  source_annee <- ifelse(ind$source == "OFGL", "agrégats OFGL", "balance DGFiP")
  series <- list(list(
    nom = nom, valeurs = valeurs, couleur = COULEURS_SANTE[["collectivite"]],
    detail = sprintf("%s %s : %s\n%s%s", titre, ex, format_pct(valeurs),
                     if (!is.null(detail_collectivite)) paste0(detail_collectivite, " · ") else "", source_annee)
  ))
  valeurs_strate <- if (!is.null(st)) colonne(st, id)
  a_strate <- !is.null(valeurs_strate) && any(!is.na(valeurs_strate))
  if (a_strate) series[[2]] <- list(
    nom = moyenne_groupe(st), valeurs = valeurs_strate, couleur = COULEURS_SANTE[["strate"]], tirets = TRUE,
    classe = CLASSE_STRATE,
    detail = sprintf("%s %s : %s", moyenne_groupe(st), ex, format_pct(valeurs_strate))
  )
  dernier <- utils::tail(which(!is.na(valeurs)), 1)
  dernier_st <- if (a_strate) utils::tail(which(!is.na(valeurs_strate)), 1)
  shiny::div(
    class = paste("ve-carte sf-carte", classe, if (a_strate) "sf-masque-strate"),
    shiny::div(class = "ve-carte-actions", bouton_comprendre(titre, question, dirfi, calcul = aide), bouton_image()),
    shiny::tags$h3(class = "ve-titre", espaces_insecables(titre)),
    bascules_tuile(case_valeurs()),
    shiny::div(
      class = "sf-legende",
      shiny::div(class = "sf-legende-item",
                 shiny::span(class = "sf-legende-trait", style = sprintf("background:%s", COULEURS_SANTE[["collectivite"]])),
                 shiny::span(class = "sf-legende-nom", nom),
                 shiny::span(class = "sf-legende-valeur", style = sprintf("color:%s", COULEURS_SANTE[["collectivite"]]),
                             if (length(dernier) == 1) sprintf("%s en %s", format_pct(valeurs[dernier]), ex[dernier]) else "–")),
      if (a_strate) shiny::div(
        class = "sf-legende-item sf-legende--strate",
        shiny::span(class = "sf-legende-trait sf-legende-trait--tirets"),
        shiny::span(class = "sf-legende-nom", moyenne_groupe(st)),
        shiny::span(class = "sf-legende-valeur", style = sprintf("color:%s", COULEURS_SANTE[["strate"]]),
                    if (length(dernier_st) == 1) format_pct(valeurs_strate[dernier_st]) else "–")),
      if (a_strate) lien_strate(),
      legende_zones
    ),
    graphique_taux(ex, series, zones, titre = titre, haut_min = haut_min, reperes = reperes, depuis_zero = depuis_zero,
                   afficher_valeurs = TRUE),
    if (!is.null(explication)) shiny::tags$p(class = "sf-explication", explication)
  )
}

#' Analyse d'un ratio pour la Dirfi : dernière valeur et évolution
#' @keywords internal
#' @param avant,apres texte avant et après le pourcentage (« les intérêts
#'   représentent », « de ses dépenses de fonctionnement »)
sf_analyse_ratio <- function(ind, id, avant, apres) {
  v <- colonne(ind, id)
  k <- utils::tail(which(!is.na(v)), 1)
  if (length(k) == 0) return(NULL)
  p <- which(!is.na(v))[1]
  sprintf("En %s, %s %s %s%s.", ind$exercice[k], avant, format_pct(v[k]), apres,
          if (k > p) sprintf(", contre %s en %s", format_pct(v[p]), ind$exercice[p]) else "")
}

#' Phrase d'évolution d'un montant depuis la première année (« Elle a
#' progressé de 23,1 % depuis 2017. »), vide sans point de départ
#' @keywords internal
sf_phrase_evolution <- function(valeurs, exercices, sujet) {
  garde <- !is.na(valeurs)
  v <- valeurs[garde]; e <- exercices[garde]
  if (length(v) < 2 || v[1] <= 0) return("")
  ev <- 100 * (v[length(v)] / v[1] - 1)
  if (abs(ev) < 2) return(sprintf(" %s est stable depuis %s.", sujet, e[1]))
  sprintf(" %s a %s de %s depuis %s.", sujet, if (ev > 0) "progressé" else "reculé", format_pct(abs(ev)), e[1])
}

#' Phrase « Sur 100 € investis » : toutes les sources, les cessions et les
#' réserves seulement quand elles pèsent au moins 0,5 €
#' @param annee résultat de financement_sur_100()
#' @keywords internal
sf_phrase_financement <- function(annee, an) {
  origine <- c(epargne = "de l'épargne", subventions = "des subventions et dotations",
               autres = "des cessions et autres recettes", emprunt = "de l'emprunt", reserves = "des réserves")
  garde <- annee$id %in% c("epargne", "subventions", "emprunt") | annee$part >= 0.5
  morceaux <- sprintf("%s € %s", format_nombre(annee$part[garde]), origine[annee$id[garde]])
  # Le premier porte le verbe : « 45 € proviennent de l'épargne, 24 € des… »
  morceaux[1] <- sub(" € ", " € proviennent ", morceaux[1], fixed = TRUE)
  liste <- if (length(morceaux) > 1) paste(paste(utils::head(morceaux, -1), collapse = ", "), "et", utils::tail(morceaux, 1))
           else morceaux
  sprintf("Sur 100 € investis en %s, %s.", an, liste)
}

#' Analyse de l'effet de ciseaux d'une année : le verbe suit le sens de
#' chaque évolution, la conclusion l'écart entre dépenses et recettes
#' @param drf,rrf évolutions sur un an, en %
#' @keywords internal
sf_phrase_ciseaux <- function(an, drf, rrf) {
  if (is.na(drf) || is.na(rrf)) return(NULL)
  sens <- function(x) if (x >= 0.05) "hausse" else if (x <= -0.05) "baisse" else "stable"
  verbe <- function(x) switch(sens(x), hausse = "ont progressé de", baisse = "ont reculé de", stable = "sont restées stables")
  chiffre <- function(x) if (sens(x) == "stable") "" else paste0(" ", format_pct(abs(x)))
  sd <- sens(drf); sr <- sens(rrf)
  # Même sens : « et ses recettes de 7,8 % » ; sinon le verbe est répété
  recettes <- if (sd == sr && sr != "stable") paste0("ses recettes de", chiffre(rrf))
              else paste0("ses recettes ", verbe(rrf), chiffre(rrf))
  constat <- sprintf("En %s, ses dépenses de fonctionnement %s%s et %s.", an, verbe(drf), chiffre(drf), recettes)
  conclusion <- if (drf <= rrf) {
    if (sd == "baisse" && sr == "baisse") "Les dépenses baissant davantage que les recettes, l'épargne brute progresse."
    else if (sd == "hausse" && sr == "hausse") "Les recettes progressant plus vite que les dépenses, l'épargne brute s'améliore."
    else if (sd == "baisse" && sr == "hausse") "Les dépenses reculant et les recettes progressant, l'épargne brute s'améliore."
    else "Cet écart favorable améliore l'épargne brute."
  } else {
    if (sd == "baisse" && sr == "baisse") "Les recettes baissant davantage que les dépenses, l'épargne brute se réduit."
    else if (sd == "hausse" && sr == "hausse") "Les dépenses progressant plus vite que les recettes, l'épargne brute se réduit."
    else if (sd == "hausse" && sr == "baisse") "Les dépenses progressant et les recettes reculant, l'épargne brute se réduit."
    else "Cet écart défavorable réduit l'épargne brute."
  }
  paste(constat, conclusion)
}

#' Tuile : taux d'épargne nette
sf_carte_epargne_nette <- function(ind, st, nom, reperes = NULL, unite = "M€") {
  sf_carte_ratio(
    "taux_epargne_nette", ind, st, nom,
    titre = "Taux d'épargne nette",
    question = "La part des recettes de fonctionnement qui reste pour investir, une fois la dette remboursée.",
    aide = paste("L'épargne nette est l'épargne brute moins le capital de la dette remboursé dans l'année (hors gestion",
                 "active de la dette), rapportée aux recettes de fonctionnement. Négative, elle signifie que",
                 "l'épargne ne suffit pas à rembourser la dette et que la collectivité emprunte pour rembourser."),
    dirfi = dirfi(
      analyse = sf_analyse_ratio(ind, "taux_epargne_nette", "son épargne nette représente", "de ses recettes de fonctionnement"),
      precautions = "Sous zéro (zone rouge), l'épargne ne couvre plus le remboursement de la dette, financé alors en partie par l'emprunt.",
      a_voir = voir("Les emprunts et remboursements de l'année", "dette")),
    zones = list(list(de = -1000, a = 0, couleur = "rgba(201, 73, 59, 0.09)",
                      libelle = "Zone d'alerte, où l'épargne ne couvre pas le remboursement de la dette")),
    haut_min = 10,
    detail_collectivite = sprintf("Épargne nette %s", format_montant(colonne(ind, "epargne_nette"), unite)),
    reperes = reperes,
    legende_zones = shiny::div(class = "sf-legende-item sf-legende-zones",
                               shiny::span(class = "sf-zone sf-zone--alerte"), "alerte")
  )
}

#' Tuile : fonctionnement et remboursement de la dette, rapportés aux recettes (R7)
sf_carte_marge <- function(ind, st, nom, reperes = NULL, unite = "M€") {
  sf_carte_ratio(
    "marge_autofinancement", ind, st, nom,
    titre = "Dépenses obligatoires rapportées aux recettes",
    question = "La part des recettes de fonctionnement absorbée par le fonctionnement et le remboursement de la dette.",
    aide = paste("Dépenses de fonctionnement et capital de la dette remboursé, en % des recettes de",
                 "fonctionnement (ratio réglementaire R7, « marge d'autofinancement courant »). Plus il est",
                 "bas, plus il reste de marge pour investir. Au-delà de 100 %, les recettes ne suffisent plus."),
    dirfi = dirfi(
      analyse = sf_analyse_ratio(ind, "marge_autofinancement", "le fonctionnement et le remboursement de la dette absorbent",
                                 "de ses recettes de fonctionnement"),
      precautions = "Au-delà de 100 % (zone rouge), les recettes de fonctionnement ne suffisent plus à couvrir ces deux postes.",
      a_voir = voir("Le coût et le poids de la dette", "dette")),
    zones = list(list(de = 100, a = 10000, couleur = "rgba(201, 73, 59, 0.09)",
                      libelle = "Zone d'alerte, où dépenses et remboursement dépassent les recettes")),
    haut_min = 102, depuis_zero = FALSE,
    detail_collectivite = sprintf("Dépenses %s + capital %s, sur recettes %s",
                                  format_montant(colonne(ind, "drf"), unite),
                                  format_montant(colonne(ind, "capital_rembourse"), unite),
                                  format_montant(colonne(ind, "rrf"), unite)),
    reperes = reperes,
    legende_zones = shiny::div(class = "sf-legende-item sf-legende-zones",
                               shiny::span(class = "sf-zone sf-zone--alerte"), "alerte")
  )
}

#' Tuile : rigidité des dépenses
sf_carte_rigidite <- function(ind, st, nom, reperes = NULL, unite = "M€") {
  sf_carte_ratio(
    "rigidite", ind, st, nom,
    titre = "Rigidité des dépenses",
    question = "La part des dépenses de fonctionnement difficiles à réduire rapidement, comme les salaires et les intérêts de la dette.",
    aide = paste("Le ratio rapporte les dépenses de personnel et les intérêts de la dette",
                 "aux dépenses de fonctionnement. Plus il est élevé, moins la collectivité a de marge pour",
                 "réduire ses dépenses à court terme. Il ne compte pas toutes les dépenses contraintes (contributions",
                 "obligatoires, aides sociales) et dépend des modes de gestion (régie ou délégation)."),
    dirfi = dirfi(
      analyse = sf_analyse_ratio(ind, "rigidite", "les dépenses de personnel et les intérêts de la dette représentent",
                                 "de ses dépenses de fonctionnement"),
      precautions = "Aucun seuil de référence n'existe pour ce ratio. Il se lit dans le temps et par comparaison aux collectivités de même taille.",
      hypotheses = paste("Une collectivité qui délègue ses services (eau, transports, cantine) verse moins de salaires.",
                         "Son ratio est alors plus faible, sans que ses dépenses soient plus faciles à réduire."),
      a_voir = voir("Les frais de personnel comparés", "comparer")),
    haut_min = 0, depuis_zero = FALSE,
    detail_collectivite = sprintf("Personnel %s + intérêts %s, sur dépenses %s",
                                  format_montant(colonne(ind, "personnel"), unite),
                                  format_montant(colonne(ind, "interets"), unite),
                                  format_montant(colonne(ind, "drf"), unite)),
    reperes = reperes
  )
}

#' Tuile : évolution des dépenses et des recettes de fonctionnement (effet de ciseaux)
sf_carte_evolution <- function(ind, st, nom, reperes = NULL) {
  ex <- ind$exercice
  drf <- colonne(ind, "evolution_drf")
  rrf <- colonne(ind, "evolution_rrf")
  ecart <- drf - rrf
  series <- list(
    list(nom = "Dépenses de fonctionnement", valeurs = drf, couleur = COULEURS_SANTE[["collectivite"]],
         detail = sprintf("Dépenses de fonctionnement %s : %s%s sur un an", ex, ifelse(drf > 0, "+", ""), format_pct(drf))),
    list(nom = "Recettes de fonctionnement", valeurs = rrf, couleur = COULEURS_SANTE[["autofinancement"]],
         detail = sprintf("Recettes de fonctionnement %s : %s%s sur un an", ex, ifelse(rrf > 0, "+", ""), format_pct(rrf)))
  )
  drf_strate <- if (!is.null(st)) colonne(st, "evolution_drf")
  a_strate <- !is.null(drf_strate) && any(!is.na(drf_strate))
  if (a_strate) series[[3]] <- list(
    nom = nom_groupe(st), valeurs = drf_strate, couleur = COULEURS_SANTE[["strate"]], tirets = TRUE, classe = CLASSE_STRATE,
    detail = sprintf("%s %s : dépenses de fonctionnement %s%s sur un an", moyenne_groupe(st), ex,
                     ifelse(drf_strate > 0, "+", ""), format_pct(drf_strate))
  )
  zone <- list(series = c(1, 2), seuil = 0, couleur = "rgba(201, 73, 59, 0.16)", couleur_forte = "rgba(201, 73, 59, 0.16)",
               couleur_negative = "rgba(90, 110, 58, 0.22)",
               detail = sprintf("%s : %s", ex, ifelse(is.na(ecart), "",
                 ifelse(ecart > 0, sprintf("dépenses en hausse plus rapide que les recettes, écart de %s point%s",
                                           format_nombre(ecart, 1), ifelse(abs(ecart) >= 2, "s", "")),
                        "recettes en hausse plus rapide que les dépenses"))))
  dernier <- utils::tail(which(!is.na(drf) & !is.na(rrf)), 1)
  signe <- function(x) paste0(if (isTRUE(x > 0)) "+" else "", format_pct(x))
  dt_carte(
    "Évolution des dépenses et des recettes",
    "De combien les dépenses et les recettes de fonctionnement augmentent chaque année. Si les dépenses vont plus vite, l'épargne fond.",
    paste("Variation sur un an des dépenses et des recettes réelles de fonctionnement (définitions OFGL), en euros",
          "courants. Quand les dépenses progressent plus vite que les recettes (zone rouge), l'épargne brute se",
          "réduit. On parle d'« effet de ciseaux ». Les lois de programmation des finances publiques ont fixé des",
          "objectifs d'évolution des dépenses (+1,2 % par an en valeur de 2018 à 2022 pour les plus grandes",
          "collectivités, puis un objectif en volume, inférieur de 0,5 point à l'inflation)."),
    dt_legende(c(
      list(list(nom = "Dépenses de fonctionnement", couleur = COULEURS_SANTE[["collectivite"]],
                valeur = if (length(dernier) == 1) sprintf("%s en %s", signe(drf[dernier]), ex[dernier]) else "–"),
           list(nom = "Recettes de fonctionnement", couleur = COULEURS_SANTE[["autofinancement"]],
                valeur = if (length(dernier) == 1) signe(rrf[dernier]) else "–")),
      if (a_strate) list(list(nom = paste0("Dépenses, ", moyenne_groupe(st, FALSE)), couleur = COULEURS_SANTE[["strate"]], tirets = TRUE,
                              famille = "strate", valeur = signe(utils::tail(drf_strate[!is.na(drf_strate)], 1))))
    ), strate = a_strate),
    graphique_taux(ex, series, titre = "Évolution annuelle des dépenses et des recettes de fonctionnement",
                   haut_min = 5, ecart = zone, reperes = reperes),
    NULL,
    classe = if (a_strate) "sf-masque-strate",
    dirfi = dirfi(
      analyse = if (length(dernier) == 1) sf_phrase_ciseaux(ex[dernier], drf[dernier], rrf[dernier]),
      precautions = c("La zone rouge marque les années où les dépenses progressent plus vite que les recettes, la zone verte les années inverses.",
                      "Les évolutions sont exprimées en euros courants, inflation comprise."),
      a_voir = "La tuile « Épargne brute », qui en montre l'effet sur l'épargne."
    )
  )
}

#' Tuile : fonds de roulement (agrégat OFGL), en montant et en jours de dépenses
#'
#' Retirée du mode citoyen, conservée pour le futur mode pro. À revoir avant
#' réemploi : l'aide décrit le fonds de roulement « par le haut » (résultats
#' cumulés) alors que la formule OFGL le calcule « par le bas » (soldes des
#' classes 3, 4 et 5) ; le stock publié ne se raccorde pas toujours à la
#' variation de l'année (Marseille 2024 : écart d'environ 36 M€).
sf_carte_fonds_roulement <- function(ind, st, nom, reperes = NULL, unite = "M€") {
  titre <- "Réserves (fonds de roulement)"
  question <- "Les excédents accumulés au fil des exercices, exprimés aussi en jours de dépenses de fonctionnement."
  aide <- paste("Le fonds de roulement en fin d'année, selon l'OFGL, cumule les excédents de fonctionnement et d'investissement",
                "accumulés (résultats reportés et excédents capitalisés). Il sert de trésorerie de précaution et",
                "peut financer une partie de l'investissement sans emprunter. Exprimé aussi en jours de dépenses de",
                "fonctionnement (fonds de roulement ÷ dépenses de fonctionnement × 365).")
  ex <- ind$exercice
  fdr <- colonne(ind, "ofgl_fonds_roulement")
  if (!any(!is.na(fdr))) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ex-vide", "Le fonds de roulement n'est pas disponible pour cette collectivité (agrégats OFGL)."),
                    NULL))
  }
  jours <- ifelse(!is.na(ind$drf) & ind$drf > 0, round(365 * fdr / ind$drf), NA_real_)
  series <- list(
    list(nom = "Fonds de roulement", valeurs = fdr, forme = "barres", echelle = 1, couleur = COULEURS_DETTE[["barre_collectivite"]],
         detail = sprintf("Fonds de roulement fin %s : %s\n%s jours de dépenses de fonctionnement · agrégats OFGL", ex,
                          format_montant(fdr, unite), format_nombre(jours))),
    list(nom = "En jours de dépenses", valeurs = jours, forme = "courbe", echelle = 2, couleur = COULEURS_SANTE[["collectivite"]],
         detail = sprintf("Fonds de roulement fin %s : %s jours de dépenses de fonctionnement", ex, format_nombre(jours)))
  )
  jours_strate <- if (!is.null(st)) ifelse(!is.na(st$drf) & st$drf > 0, round(365 * colonne(st, "ofgl_fonds_roulement") / st$drf), NA_real_)
  a_strate <- !is.null(jours_strate) && any(!is.na(jours_strate))
  if (a_strate) series[[3]] <- list(
    nom = nom_groupe(st), valeurs = jours_strate, forme = "courbe", echelle = 2, couleur = COULEURS_SANTE[["strate"]], tirets = TRUE,
    classe = CLASSE_STRATE, detail = sprintf("%s fin %s : %s jours de dépenses de fonctionnement", moyenne_groupe(st), ex,
                                             format_nombre(jours_strate))
  )
  dernier <- utils::tail(which(!is.na(fdr)), 1)
  dt_carte(
    titre, question, aide,
    dt_legende(c(
      list(list(nom = "Fonds de roulement", couleur = COULEURS_DETTE[["barre_collectivite"]], barre = TRUE,
                couleur_valeur = COULEURS_SANTE[["collectivite"]],
                valeur = sprintf("%s fin %s", format_montant(fdr[dernier], unite), ex[dernier])),
           list(nom = "En jours de dépenses de fonctionnement", couleur = COULEURS_SANTE[["collectivite"]], figure = "rond",
                valeur = sprintf("%s jours", format_nombre(jours[dernier])))),
      if (a_strate) list(list(nom = paste0("Jours, ", moyenne_groupe(st, FALSE)), couleur = COULEURS_SANTE[["strate"]], tirets = TRUE,
                              famille = "strate", valeur = sprintf("%s jours", format_nombre(utils::tail(jours_strate[!is.na(jours_strate)], 1)))))
    ), strate = a_strate),
    graphique_explorer(ex, series, list(list(unite = "€", unite_montant = unite, couleur = "#8c7d6e"),
                                        list(unite = "jours", couleur = COULEURS_SANTE[["collectivite"]])),
                       titre = "Fonds de roulement, en montant et en jours de dépenses", reperes = reperes, hauteur = 250),
    paste("L'échelle de gauche donne le montant du fonds de roulement, celle de droite son équivalent en jours de dépenses de",
          "fonctionnement. Les années affichées sont celles que publie l'OFGL."),
    classe = if (a_strate) "sf-masque-strate"
  )
}

#' Tuile : financement de l'investissement (montants et part autofinancée)
sf_carte_financement <- function(ind, st, reperes = NULL, unite = "M€", large = FALSE) {
  ind <- ind[order(ind$exercice), ]
  dernier <- utils::tail(which(!is.na(colonne(ind, "investissement")) & colonne(ind, "investissement") > 0), 1)
  titre <- "Financement de l'investissement"
  question <- "Sur 100 € investis, combien viennent de l'épargne, des subventions, de l'emprunt ou des réserves ?"
  aide <- paste(
    "L'investissement comprend les dépenses et subventions d'équipement versées, hors remboursement de la dette.",
    "L'épargne retenue est l'épargne nette (épargne brute moins capital remboursé). Quand elle est négative, une part",
    "de l'emprunt a d'abord servi à rembourser la dette. Les subventions et dotations regroupent le FCTVA et les autres",
    "dotations et subventions d'investissement, les autres recettes les cessions et recettes diverses (agrégats OFGL).",
    "Le reste vient des réserves, puisé dans le fonds de roulement (ou mis en réserve quand il est négatif).")
  if (length(dernier) == 0 || !"recettes_investissement" %in% names(ind)) {
    return(dt_carte(titre, question, aide, NULL,
                    shiny::tags$p(class = "ex-vide", "Le détail du financement n'est pas disponible pour cette période."),
                    NULL))
  }
  an <- ind$exercice[dernier]
  periode <- ind[!is.na(colonne(ind, "recettes_investissement")) & !is.na(colonne(ind, "investissement")), ]
  annee <- financement_sur_100(ind[dernier, ])
  cumul <- if (nrow(periode) > 1) financement_sur_100(periode)
  barre <- function(f, libelle) {
    shiny::div(
      class = "sf-cent",
      shiny::div(class = "sf-cent-libelle", libelle),
      shiny::div(
        class = "sf-cent-barre", role = "img",
        `aria-label` = paste(sprintf("%s : %s €", f$libelle, format_nombre(f$part)), collapse = " ; "),
        lapply(seq_len(nrow(f)), function(i) {
          if (f$part[i] <= 0) return(NULL)
          shiny::span(class = "sf-cent-part", style = sprintf("width:%.2f%%;background:%s", f$part[i], f$couleur[i]),
                      `data-info` = sprintf("%s : %s € sur 100 €\n%s", f$libelle[i], format_nombre(f$part[i]),
                                            format_montant(f$montant[i], unite)),
                      if (f$part[i] >= 8) shiny::span(sprintf("%s €", format_nombre(f$part[i]))))
        })
      )
    )
  }
  legende <- dt_legende(lapply(seq_len(nrow(annee)), function(i) list(
    nom = annee$libelle[i], couleur = annee$couleur[i], barre = TRUE, couleur_valeur = "#2b2420",
    valeur = sprintf("%s € en %s", format_nombre(annee$part[i]), an))))
  principal <- annee$libelle[which.max(annee$part)]
  en_reserve <- attr(annee, "mis_en_reserve")
  avis <- dirfi(
    analyse = sf_phrase_financement(annee, an),
    precautions = c(
      if (isTRUE(attr(annee, "epargne_negative"))) "L'épargne ne suffisait pas à rembourser la dette ; une partie de l'emprunt a financé ce remboursement.",
      "Un emprunt ou une subvention exceptionnels peuvent modifier fortement la répartition d'une année. La barre de la période atténue ces effets."),
    hypotheses = if (isTRUE(en_reserve > 0)) sprintf("Elle a par ailleurs augmenté ses réserves de %s (fonds de roulement).", format_montant(en_reserve, unite)),
    a_voir = voir("Les emprunts et remboursements", "dette")
  )
  tableau <- do.call(rbind, c(
    lapply(seq_len(nrow(periode)), function(i) {
      f <- financement_sur_100(periode[i, ])
      data.frame(`Période` = as.character(periode$exercice[i]), Source = f$libelle,
                 `Montant (€)` = round(f$montant, 2), `Sur 100 € investis` = round(f$part, 2), check.names = FALSE)
    }),
    if (!is.null(cumul)) list(data.frame(`Période` = sprintf("%s-%s", min(periode$exercice), max(periode$exercice)),
                                         Source = cumul$libelle, `Montant (€)` = round(cumul$montant, 2),
                                         `Sur 100 € investis` = round(cumul$part, 2), check.names = FALSE))))
  dt_carte(
    titre, question, aide, legende,
    shiny::tagList(
      shiny::div(class = "sf-cents",
                 barre(annee, as.character(an)),
                 if (!is.null(cumul)) barre(cumul, sprintf("%s-%s", min(periode$exercice), max(periode$exercice)))),
      donnees_tableau(tableau)),
    NULL,
    classe = if (large) "sf-carte--large",
    dirfi = avis
  )
}

#' Sur 100 € investis : part de l'épargne nette, des subventions et
#' dotations, des autres recettes, de l'emprunt et des réserves
#'
#' Sur une ou plusieurs années (sommes). Une épargne nette négative réduit
#' d'abord l'emprunt disponible pour investir ; des réserves négatives (mise
#' en réserve) ne comptent pas dans les 100 € (attribut mis_en_reserve).
#' @param x lignes d'indicateurs (investissement, epargne_nette ou
#'   epargne_brute et capital_rembourse, fctva, dotations_investissement,
#'   recettes_investissement, emprunts)
#' @return data.frame : id, libelle, couleur, montant, part (en € sur 100)
financement_sur_100 <- function(x) {
  somme <- function(n) sum(colonne(x, n), na.rm = TRUE)
  inv <- somme("investissement")
  epargne <- if ("epargne_nette" %in% names(x)) somme("epargne_nette") else somme("epargne_brute") - somme("capital_rembourse")
  subventions <- somme("fctva") + somme("dotations_investissement")
  autres <- somme("recettes_investissement") - subventions
  emprunt <- somme("emprunts") + min(epargne, 0)
  epargne <- max(epargne, 0)
  reserves <- inv - epargne - subventions - autres - emprunt
  montants <- c(epargne = epargne, subventions = subventions, autres = max(autres, 0), emprunt = max(emprunt, 0),
                reserves = max(reserves, 0))
  total <- sum(montants)
  res <- data.frame(
    id = names(montants),
    libelle = c("Épargne", "Subventions et dotations", "Cessions et autres recettes", "Emprunt", "Réserves"),
    couleur = c("#5a6e3a", "#c5d1a8", "#d6cdc2", "#b5542d", "#c08a2e"),
    montant = unname(montants),
    part = if (total > 0) round(100 * unname(montants) / total, 1) else 0
  )
  attr(res, "mis_en_reserve") <- max(-reserves, 0)
  attr(res, "epargne_negative") <- (if ("epargne_nette" %in% names(x)) somme("epargne_nette") else somme("epargne_brute") - somme("capital_rembourse")) < 0
  res
}
