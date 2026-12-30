# Rubrique « Vue d'ensemble » du mode citoyen : les grands chiffres d'un
# exercice, d'où l'on rejoint les rubriques détaillées. Données : balance
# DGFiP (définitions OFGL, voir R/vue_ensemble.R) et balance par fonction
# pour la répartition des investissements.
#
# Navigation (année, liens vers les rubriques) par Shiny.setInputValue :
# tout le contenu est rendu par renderUI sans perdre d'état.

#' Interface de la vue d'ensemble
#' @param id identifiant du module
mod_vue_ensemble_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "ve", shiny::uiOutput(ns("contenu")))
}

#' Logique de la vue d'ensemble
#'
#' @param id identifiant du module
#' @param collectivite_rv reactiveVal de la collectivité sélectionnée
#' @param charger_historique,charger_balance_fonction,charger_strate,reference
#'   chargeurs de données et référentiel des collectivités (remplaçables
#'   dans les tests) ; charger_strate(siren, famille, exercice) renvoie
#'   list(libelle, nombre, indicateurs) ou NULL
#' @return list(aller_a = reactiveVal(list(rubrique, jeton))) : demande
#'   d'ouverture d'une autre rubrique du mode
mod_vue_ensemble_server <- function(id, collectivite_rv,
                                    charger_historique = historique_vue_ensemble,
                                    charger_balance_fonction = balance_fonction_dgfip,
                                    charger_strate = strate_vue_ensemble,
                                    reference = collectivites_reference) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    annee <- shiny::reactiveVal(NULL)
    unite <- shiny::reactiveVal("M€")
    aller_a <- shiny::reactiveVal(NULL)
    demandes <- 0

    collectivite <- shiny::reactive({
      selection <- collectivite_rv()
      if (is.null(selection)) return(NULL)
      ref <- reference()
      ligne <- ref[ref$siren == selection$siren, ]
      c(selection, list(
        famille = ligne$famille_dgfip[1],
        population = ligne$population[1]
      ))
    })

    donnees <- shiny::reactive({
      col <- collectivite()
      dependre_reessai()
      shiny::req(col)
      # Tous les exercices publiés, téléchargés simultanément (balances_dgfip),
      # complétés par l'OFGL pour les années antérieures
      shiny::withProgress(message = "Chargement des comptes", detail = col$nom, value = 0.3, {
        charger_historique(col$siren, col$famille)
      })
    })

    shiny::observeEvent(donnees(), {
      ind <- donnees()
      annee(if (is.null(ind)) NULL else max(ind$exercice))
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$nav, {
      ind <- donnees()
      shiny::req(ind, annee())
      cible <- annee() + input$nav
      if (cible %in% ind$exercice) annee(cible)
    })

    shiny::observeEvent(input$choix, {
      ind <- donnees()
      shiny::req(ind)
      if (input$choix %in% ind$exercice) annee(as.integer(input$choix))
    })

    shiny::observeEvent(input$unite, {
      if (input$unite %in% names(UNITES_MONTANT)) unite(input$unite)
    })

    shiny::observeEvent(input$aller, {
      demandes <<- demandes + 1
      aller_a(list(rubrique = input$aller, jeton = demandes))
    })

    fonctions <- shiny::reactive({
      col <- collectivite()
      shiny::req(col, annee())
      dependre_reessai()
      tryCatch({
        bf <- charger_balance_fonction(col$siren, annee())
        if (nrow(bf) == 0) NULL else top_fonctions_equipement(equipement_par_fonction(bf), annee())
      }, error = function(e) NULL)
    })

    strate <- shiny::reactive({
      col <- collectivite()
      shiny::req(col, annee())
      dependre_reessai()
      tryCatch(charger_strate(col$siren, col$famille, annee()), error = function(e) NULL)
    })

    # Intercommunalité (BANATIC) : ne dépend pas de l'exercice
    interco <- shiny::reactive({
      col <- collectivite()
      shiny::req(col)
      tryCatch(intercommunalite(col$siren, col$strate), error = function(e) NULL)
    })

    output$contenu <- shiny::renderUI({
      col <- collectivite()
      if (is.null(col)) {
        return(ve_message("Choisissez une collectivité dans la barre ci-dessus pour afficher ses grands chiffres."))
      }
      ind <- donnees()
      if (is.null(ind)) {
        return(ve_message(texte_indisponible(sprintf("Les comptes de %s ne sont pas disponibles pour le moment.", col$nom))))
      }
      an <- annee()
      shiny::req(an)
      ve_page(ind, an, col, fonctions(), strate(), ns, unite(), interco())
    })

    list(aller_a = aller_a)
  })
}

#' Strate OFGL d'une collectivité et ses indicateurs moyens pour un exercice
#' @return list(libelle, nombre, indicateurs) ou NULL
strate_vue_ensemble <- function(siren, famille, exercice) {
  s <- strate_ofgl(siren, famille, exercice)
  if (is.null(s)) return(NULL)
  m <- moyennes_strate_ofgl(famille, s, exercice)
  if (is.null(m)) return(NULL)
  list(libelle = s$libelle, nombre = m$nombre, indicateurs = indicateurs_strate(m))
}

# Explications au survol (sans jargon, puis comptes et source)
# Détail du calcul : seulement les comptes et les conventions, la définition
# (R/definitions_tuiles.R) dit déjà ce que mesure l'indicateur
AIDES_VUE_ENSEMBLE <- list(
  rrf = "Comptes de la classe 7, nets des atténuations de produits, hors cessions (définition OFGL).",
  drf = "Comptes de la classe 6, nets des atténuations de charges (définition OFGL).",
  epargne = paste(
    "Recettes moins dépenses de fonctionnement, intérêts de la dette compris (définitions OFGL).",
    "Le taux rapporte l'épargne brute aux recettes de fonctionnement."),
  investissement = "Comptes 20, 21, 23 et 204, moins les avances remboursées.",
  dette = paste(
    "Comptes 16, hors intérêts courus. La durée divise la dette au 31 décembre par l'épargne brute",
    "de l'année."),
  impots = "Comptes 73, moins les reversements (739), selon la définition OFGL.",
  fonctions = paste(
    "Les domaines viennent de la présentation des comptes par fonction. Les opérations non",
    "ventilables sont exclues du classement.")
)

# Rendu ----------------------------------------------------------------------

ve_message <- function(texte) {
  shiny::div(class = "mbl-section-placeholder",
             shiny::tags$h2("Vue d'ensemble"),
             shiny::tags$p(class = "mbl-section-contexte", texte))
}

#' Appel JavaScript qui envoie une valeur au serveur du module
#' @keywords internal
ve_js <- function(ns, champ, valeur) {
  sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns(champ), valeur)
}

#' Carte cliquable menant à une rubrique
#'
#' Disposition pédagogique : la notion en titre (« Recettes de
#' fonctionnement »…), sa traduction en langage courant en gris, puis le
#' chiffre et sa courbe, le détail, et le bloc complémentaire (moyenne de
#' strate, jauge, liste) calé en bas pour que les cartes d'une ligne
#' s'alignent.
#' @keywords internal
ve_carte <- function(ns, question, chiffre, sous_titre, extra = NULL, cible, titre_cible,
                     classe = NULL, aide = NULL, courbe = NULL, titre = NULL, cote = NULL,
                     notion = NULL, valeurs = list()) {
  lien <- sprintf("En savoir plus dans %s", titre_cible)
  # Définition, notion technique et détail du calcul passent dans le panneau
  # « Comprendre » : la tuile ne garde que le titre, le chiffre et une ligne
  # secondaire.
  avec_panneau <- !is.null(question) || !is.null(aide)
  principal <- shiny::tagList(
    if (!is.null(chiffre)) {
      shiny::div(class = "ve-chiffre-ligne", shiny::tags$p(class = "ve-chiffre", chiffre))
    },
    if (!is.null(sous_titre)) shiny::tags$p(class = "ve-sous-titre", sous_titre),
    if (!is.null(extra)) shiny::div(class = "ve-carte-bas", extra),
    # La courbe d'évolution, sous le texte, occupe la place restante
    if (!is.null(courbe)) shiny::div(class = "ve-courbe-bas", courbe)
  )
  # Sans rubrique cible (cible = NULL) : tuile d'information, ni lien ni flèche
  avec_lien <- !is.null(cible)
  shiny::div(
    class = paste("ve-carte", classe, if (!avec_lien) "ve-carte--fixe"),
    role = if (avec_lien) "link", tabindex = if (avec_lien) "0",
    onclick = if (avec_lien) ve_js(ns, "aller", sprintf("'%s'", cible)),
    onkeydown = if (avec_lien) sprintf("if (event.key === 'Enter') { %s }", ve_js(ns, "aller", sprintf("'%s'", cible))),
    shiny::div(
      class = "ve-carte-actions",
      # Panneau « Comprendre » seul (la tuile est un lien : pas de zoom)
      if (avec_panneau) {
        entree <- definition_tuile(titre, valeurs)
        definition <- entree$definition %||% question
        comprendre(if (is.null(notion)) definition else shiny::tagList(shiny::tags$b(notion), " — ", definition),
                   precautions = entree$precautions, calcul = aide, zoom = FALSE)
      },
      # Flèche vers la rubrique, avec la même bulle noire que le « ? »
      if (avec_lien) shiny::span(class = "ve-aller", `aria-hidden` = "true", "→",
                  shiny::span(class = "ve-bulle ve-bulle--courte", paste0(lien, " →")))
    ),
    # La question en langage courant sert de titre ; la notion technique
    # (« Dépenses de fonctionnement ») reste dans la rubrique et la bulle.
    if (!is.null(titre)) shiny::tags$h3(class = "ve-titre", espaces_insecables(titre)),
    # Tuile large : chiffre à gauche, complément (domaines, jauge) à droite
    if (is.null(cote)) principal else shiny::div(
      class = "ve-carte-corps",
      shiny::div(class = "ve-carte-principal", principal),
      shiny::div(class = "ve-carte-cote", cote)),
    if (avec_lien) shiny::span(class = "ve-lien", paste0(lien, " →"))
  )
}

#' Bulle d'explication : « ? » au survol ou au focus, sans ouvrir la rubrique
#' @keywords internal
ve_aide <- function(texte) {
  shiny::span(
    class = "ve-aide", tabindex = "0", role = "button", `aria-label` = "Explication",
    onclick = "event.stopPropagation(); event.preventDefault()",
    onkeydown = "event.stopPropagation()",
    "?",
    shiny::span(class = "ve-bulle", role = "tooltip", texte)
  )
}

#' Pastille d'écart à la moyenne de strate (« 20 % sous la moyenne de la strate »)
#'
#' Le montant moyen reste lisible au survol (attribut title). Couleur
#' neutre : être au-dessus ou au-dessous de la strate n'est ni bien ni mal
#' en soi ; les jauges portent, elles, les seuils d'alerte.
#' @param valeur,moyenne valeur de la collectivité et moyenne de strate
#' @param detail texte du survol (« Moyenne de la strate : … »)
#' @param mesure "relatif" (écart en %), "points" (taux) ou "ans"
#' @param groupe groupe de comparaison (groupe_meme_taille())
#' @keywords internal
ve_pastille_strate <- function(valeur, moyenne, detail, mesure = "relatif",
                               groupe = "des collectivités de même taille") {
  if (is.null(moyenne) || length(moyenne) == 0 || is.na(moyenne) || is.na(valeur)) return(NULL)
  ecart <- switch(mesure,
                  relatif = if (moyenne == 0) NA else 100 * (valeur / moyenne - 1),
                  valeur - moyenne)
  if (is.na(ecart)) return(NULL)
  seuil_proche <- switch(mesure, relatif = 2, points = 0.5, ans = 0.25)
  # Accord sur la valeur affichée (1,97 s'écrit « 2,0 ans »)
  pluriel <- round(abs(ecart), 1) >= 2
  ampleur <- switch(mesure,
                    relatif = paste0(format_nombre(abs(ecart)), "\u00a0%"),
                    points = paste(format_nombre(abs(ecart), 1), if (pluriel) "pts" else "pt"),
                    ans = paste(format_nombre(abs(ecart), 1), if (pluriel) "ans" else "an"))
  moyenne_de <- paste("la moyenne", groupe)
  texte <- if (abs(ecart) < seuil_proche) paste("Proche de", moyenne_de) else if (mesure == "ans") {
    sprintf("%s %s que %s", ampleur, if (ecart > 0) "de plus" else "de moins", moyenne_de)
  } else if (mesure == "relatif") {
    sprintf("%s %s que %s", ampleur, if (ecart > 0) "de plus" else "de moins", moyenne_de)
  } else {
    sprintf("%s %s %s", ampleur, if (ecart > 0) "au-dessus de" else "sous", moyenne_de)
  }
  sens <- if (abs(ecart) < seuil_proche) "proche" else if (ecart > 0) "dessus" else "sous"
  shiny::span(class = paste0("ve-pastille ve-pastille--", sens), title = detail, texte)
}

#' Courbe d'évolution (SVG), point sur l'exercice affiché
#' @keywords internal
ve_courbe <- function(valeurs, exercices, an) {
  garde <- !is.na(valeurs)
  valeurs <- valeurs[garde]
  exercices <- exercices[garde]
  if (length(valeurs) < 2) return(NULL)
  mn <- min(valeurs); mx <- max(valeurs); ecart <- if (mx > mn) mx - mn else 1
  x <- (seq_along(valeurs) - 1) * 120 / (length(valeurs) - 1)
  y <- 19 - 15 * (valeurs - mn) / ecart
  k <- match(an, exercices)
  # Le point est un élément HTML : dans le SVG étiré, il deviendrait ovale.
  shiny::div(
    class = "ve-courbe",
    shiny::HTML(sprintf(
      '<svg viewBox="0 0 120 22" preserveAspectRatio="none" aria-hidden="true"><polyline points="%s"/></svg>',
      paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
    )),
    if (!is.na(k)) shiny::span(class = "ve-courbe-point",
                               style = sprintf("left:%.1f%%;top:%.1f%%", 100 * x[k] / 120, 100 * y[k] / 22))
  )
}

#' Jauge à trois zones, repère sur la valeur
#' @param position position du repère, en % de la largeur
#' @param zones classe CSS du fond ("ve-jauge--taux" ou "ve-jauge--dette")
#' @param graduations libellés nommés par leur position (en % de la largeur)
#' @param position_strate position de la moyenne de strate (ou NULL)
#' @keywords internal
ve_jauge <- function(position, zones, graduations, position_strate = NULL) {
  borner <- function(x) min(98, max(1, x))
  shiny::tagList(
    shiny::div(class = paste("ve-jauge", zones),
               if (!is.null(position_strate) && !is.na(position_strate)) {
                 shiny::span(class = "ve-repere-strate", title = "Moyenne des collectivités de même taille",
                             style = sprintf("left:%.1f%%", borner(position_strate)))
               },
               shiny::span(class = "ve-repere",
                           style = sprintf("left:%.1f%%", borner(position)))),
    shiny::div(class = "ve-graduations",
               lapply(seq_along(graduations), function(i) {
                 shiny::span(style = sprintf("left:%s%%", names(graduations)[i]), graduations[[i]])
               }))
  )
}

#' Sources de l'exercice affiché : titre court (« Source : balance DGFiP »,
#' « Source : OFGL » ou « Sources : balance DGFiP et OFGL ») et détail
#' @param source_chiffres "balance DGFiP" ou "OFGL" (colonne source)
#' @param avec_fonctions,avec_strate éléments affichés pour cet exercice
#' @keywords internal
ve_sources <- function(source_chiffres, avec_fonctions, avec_strate, an, date_banatic = NULL) {
  utilisees <- unique(c(source_chiffres,
                        if (avec_fonctions) "balance DGFiP",
                        if (avec_strate) "OFGL"))
  utilisees <- intersect(c("balance DGFiP", "OFGL"), utilisees)
  titre <- if (length(utilisees) == 1) paste("Source :", utilisees) else
    paste("Sources :", paste(utilisees, collapse = " et "))
  detail <- paste0(
    paste(c(
      sprintf("chiffres %s : %s (budget principal, réalisé, définitions OFGL)", an,
              if (source_chiffres == "OFGL") "agrégats OFGL" else "balance comptable DGFiP"),
      if (avec_fonctions) sprintf("investissements par fonction : balance DGFiP par fonction %s", an),
      if (avec_strate) sprintf("moyennes des collectivités de même taille : bases consolidées OFGL %s", an),
      "population de chaque année : OFGL (comptes individuels DGFiP avant 2018)",
      if (!is.null(date_banatic)) sprintf(
        "intercommunalité : base nationale sur l'intercommunalité BANATIC (DGCL), export du %s",
        format(date_banatic, "%d/%m/%Y"))
    ), collapse = " ; "),
    "."
  )
  list(titre = titre, detail = detail,
       organismes = c("DGFiP", "OFGL", "DGCL")[c("balance DGFiP" %in% utilisees, TRUE, !is.null(date_banatic))])
}

ve_page <- function(ind, an, col, top_fonctions, strate, ns, unite = "M€", interco = NULL) {
  format_meuros <- function(x) format_montant(x, unite)
  d <- ind[ind$exercice == an, ]
  pop <- population_de(d, col)
  par_hab <- function(x) if (is.na(pop) || pop <= 0) "" else paste0(format_euros(x / pop), "/hab")
  courbe <- function(champ) ve_courbe(ind[[champ]], ind$exercice, an)
  niveau_taux <- niveau_alerte(d$taux_epargne, "taux_epargne")
  niveau_dette <- niveau_alerte(d$capacite_desendettement, "desendettement", col$strate)
  seuils <- SEUILS_DESENDETTEMENT[[col$strate]] %||% SEUILS_DESENDETTEMENT$Commune
  echelle_dette <- 1.5 * seuils[2]
  sources <- ve_sources(d$source, !is.null(top_fonctions) && nrow(top_fonctions) > 0,
                        !is.null(strate), an, interco$date_export)
  s <- if (is.null(strate)) NULL else strate$indicateurs
  g_taille <- groupe_meme_taille(strate$libelle)
  # Écart par habitant à la moyenne de strate
  pastille_hab <- function(champ) {
    if (is.null(s) || is.null(s[[champ]]) || is.na(pop) || pop <= 0) return(NULL)
    ve_pastille_strate(groupe = g_taille, d[[champ]] / pop, s[[champ]],
                       paste0(moyenne_groupe(strate), " : ", format_euros(s[[champ]]), "/hab"))
  }

  # Barre de contexte (R/barre_contexte.R) : l'exercice en pastille à côté
  # du titre, les unités dans le menu « Affichage », l'export en icône
  entete <- shiny::div(
    class = "ve-entete mbl-contexte",
    shiny::div(
      class = "mbl-contexte-titre",
      shiny::tags$h2(class = "ve-nom",
                     col$nom,
                     shiny::span(class = "ve-rubrique-sep", "·"),
                     shiny::span(class = "ve-rubrique", "Vue d'ensemble du budget"),
                     pastille_annee(ns, an, ind$exercice)),
      shiny::tags$p(class = "ve-question", sprintf(
        "%s · %s habitants", col$strate, format_nombre(pop)),
        if (!is.null(strate)) shiny::span(class = "ve-sous-titre mbl-strate", mention_strate(
          data.frame(exercice = an, libelle = strate$libelle, nombre = strate$nombre))))
    ),
    shiny::div(
      class = "mbl-contexte-actions",
      menu_affichage(ligne_affichage("Unités", choix_unite(ns, unite)),
                     actifs = as.integer(unite != "M€")),
      bouton_export()
    ),
    shiny::tags$p(class = "ve-imprime", paste("Exercice", an)),
    feuille_annee(ns, an, ind$exercice)
  )

  ligne1 <- shiny::tagList(
    ve_carte(ns, sprintf("Ce que la collectivité percevait en %s pour financer ses services publics", an),
             format_meuros(d$rrf), par_hab(d$rrf),
             pastille_hab("rrf"),
             "recettes_depenses", "Recettes & dépenses", courbe = courbe("rrf"),
             aide = AIDES_VUE_ENSEMBLE$rrf, titre = "Combien perçoit-elle pour fonctionner ?", notion = "Recettes de fonctionnement"),
    ve_carte(ns, sprintf("Ce que coûtait en %s le fonctionnement des services publics", an),
             format_meuros(d$drf),
             par_hab(d$drf),
             pastille_hab("drf"),
             "recettes_depenses", "Recettes & dépenses", courbe = courbe("drf"),
             aide = AIDES_VUE_ENSEMBLE$drf, titre = "Combien coûte son fonctionnement ?", notion = "Dépenses de fonctionnement"),
    ve_carte(ns, sprintf("Ce qui restait en %s, services publics financés, pour rembourser la dette et investir", an),
             format_meuros(d$epargne_brute),
             # Le taux et ce qu'il mesure, côte à côte
             shiny::tagList(shiny::span(class = paste0("ve-niveau ve-niveau--", niveau_taux),
                                        format_pct(d$taux_epargne)),
                            " des recettes mises de côté"),
             shiny::tagList(
               if (!is.null(s)) ve_pastille_strate(groupe = g_taille, 
                 d$taux_epargne, s$taux_epargne,
                 paste0(moyenne_groupe(strate), " : ", format_pct(s$taux_epargne)), "points"),
               ve_jauge(100 * d$taux_epargne / 30, "ve-jauge--taux",
                        c(`33.3` = "10 %", `50` = "15 %", `100` = "30 %"),
                        if (!is.null(s)) 100 * s$taux_epargne / 30)),
             "sante_financiere", "Santé financière", aide = AIDES_VUE_ENSEMBLE$epargne,
             titre = "Combien épargne-t-elle ?", notion = "Épargne brute"),
    ve_carte(ns, sprintf("Ce que les impôts et taxes rapportaient en %s", an),
             format_meuros(d$impots_taxes),
             par_hab(d$impots_taxes),
             pastille_hab("impots_taxes"),
             "impots_locaux", "Impôts locaux", courbe = courbe("impots_taxes"),
             aide = AIDES_VUE_ENSEMBLE$impots, titre = "Que rapportent les impôts et taxes ?", notion = "Impôts et taxes")
  )

  ligne2 <- shiny::tagList(
    ve_carte(ns, sprintf("Ce qu'elle investissait en %s dans les écoles, la voirie, les bâtiments…", an),
             format_meuros(d$investissement),
             par_hab(d$investissement),
             pastille_hab("investissement"),
             "investissement", "Investissement", classe = "ve-carte--large ve-carte--investissement",
             courbe = courbe("investissement"),
             aide = paste(AIDES_VUE_ENSEMBLE$investissement, AIDES_VUE_ENSEMBLE$fonctions), titre = "Combien investit-elle, et dans quoi ?", notion = "Investissement",
             cote = ve_fonctions(top_fonctions, an, unite)),
    ve_carte(ns, sprintf("Dette levée pour investir, restant à rembourser fin %s", an),
             format_meuros(d$encours_dette),
             par_hab(d$encours_dette),
             if (!is.null(s)) ve_pastille_strate(groupe = g_taille, 
               d$encours_dette / pop, s$encours_dette,
               paste0(moyenne_groupe(strate), " : ", format_euros(s$encours_dette), "/hab")),
             "dette", "Dette", classe = "ve-carte--large ve-carte--dette",
             courbe = courbe("encours_dette"),
             aide = AIDES_VUE_ENSEMBLE$dette,
             valeurs = list(vigilance = seuils[1], alerte = seuils[2]),
             titre = "Quelle est sa dette ?", notion = "Dette",
             cote = shiny::tagList(
               shiny::tags$p(class = "ve-cote-titre", "Années d'épargne pour tout rembourser"),
               shiny::tags$p(class = paste0("ve-chiffre ve-niveau--", niveau_dette),
                             sprintf("%s ans", format_nombre(d$capacite_desendettement, 1))),
               if (!is.null(s)) ve_pastille_strate(groupe = g_taille, 
                 d$capacite_desendettement, s$capacite_desendettement,
                 sprintf("%s : %s ans", moyenne_groupe(strate),
                         format_nombre(s$capacite_desendettement, 1)), "ans"),
               ve_jauge(100 * d$capacite_desendettement / echelle_dette, "ve-jauge--dette",
                        stats::setNames(
                          # Seule la dernière graduation porte l'unité : la
                          # tuile, plus étroite depuis l'ajout de
                          # l'intercommunalité, garde ses repères lisibles
                          c("0", seuils[1], seuils[2], sprintf("%s ans", echelle_dette)),
                          c(0, round(100 * seuils / echelle_dette, 1), 100)),
                        if (!is.null(s)) 100 * s$capacite_desendettement / echelle_dette))),
    ve_carte_intercommunalite(ns, interco, col)
  )

  pied <- pied_sources(sources$detail, sources$organismes)

  # Une seule grille : 4 chiffres clés, puis investissement et dette en
  # tuiles larges, et l'intercommunalité
  shiny::tagList(entete,
                 shiny::div(class = "ve-tableau", ligne1, ligne2), pied)
}

#' Les cinq premiers domaines d'investissement (côté droit de la tuile)
#' @keywords internal
ve_fonctions <- function(top, an, unite = "M€") {
  format_meuros <- function(x) format_montant(x, unite)
  titre <- shiny::tags$p(class = "ve-cote-titre", "Les 5 premiers domaines")
  if (is.null(top) || nrow(top) == 0) {
    return(shiny::tagList(
      titre,
      shiny::tags$p(class = "ve-sous-titre", shiny::span(class = "ve-indisponible", "Non disponible"),
                    shiny::tags$br(),
                    if (an < min(annees_balances_fonction())) {
                      sprintf("La répartition par fonction n'est publiée qu'à partir de %s.", min(annees_balances_fonction()))
                    } else {
                      "La répartition par fonction n'est publiée que pour les collectivités de 3 500 habitants et plus."
                    })))
  }
  plus_grand <- max(top$montant)
  shiny::tagList(
    titre,
    shiny::div(
      class = "ve-fonctions",
      lapply(seq_len(nrow(top)), function(i) {
        shiny::div(
          class = "ve-fonction",
          shiny::span(class = "ve-fonction-libelle", title = top$libelle[i], top$libelle[i]),
          shiny::div(class = "ve-fonction-barre",
                     shiny::span(style = sprintf("width:%.0f%%", 100 * top$montant[i] / plus_grand))),
          shiny::span(class = "ve-fonction-montant",
                      sprintf("%s · %s", format_meuros(top$montant[i]), format_pct(top$part[i])))
        )
      })
    )
  )
}

# Intercommunalité --------------------------------------------------------------

AIDES_VUE_ENSEMBLE$interco <- paste(
  "Adhésions déclarées dans la base BANATIC de la DGCL. L'intercommunalité est celle à fiscalité",
  "propre (communauté de communes, d'agglomération, urbaine ou métropole). Les syndicats,",
  "intercommunaux ou mixtes, n'ont pas de fiscalité propre.")

AIDES_VUE_ENSEMBLE$cooperations <- paste(
  "Adhésions déclarées dans la base BANATIC de la DGCL. Départements et régions siègent dans des",
  "syndicats mixtes (parcs naturels régionaux, aménagement des rivières, ports, transports…).")

#' Tuile « Intercommunalité » (« Coopérations » pour un département ou une
#' région) de la vue d'ensemble
#'
#' Commune : son EPCI à fiscalité propre et les syndicats dont elle est
#' membre ; EPCI : ses communes et ses syndicats ; département, région : les
#' syndicats mixtes dont ils sont membres, sans lien vers la rubrique
#' Intercommunalité (sans objet pour eux).
#' @param interco résultat d'intercommunalite(), ou NULL
#' @keywords internal
ve_carte_intercommunalite <- function(ns, interco, col) {
  if (is.null(interco)) return(NULL)
  strate <- interco$strate
  avec_rubrique <- !strate %in% STRATES_SANS_INTERCOMMUNALITE
  syn <- interco$syndicats
  n <- nrow(syn)
  pluriel <- function(k, mot) sprintf("%s %s%s", format_nombre(k), mot, if (k > 1) "s" else "")
  # « syndicats », ou « syndicats ou groupements » quand la liste compte un
  # établissement territorial (Grand Paris) ou un pôle
  quoi <- function(k) {
    if (any(syn$nature %in% NATURES_NON_SYNDICATS)) {
      sprintf("%s ou groupement%s", pluriel(k, "syndicat"), if (k > 1) "s" else "")
    } else pluriel(k, "syndicat")
  }
  majuscule <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
  sujet <- switch(strate, Commune = "la commune", Intercommunalité = "l'intercommunalité",
                  Département = "le département", Région = "la région", "la collectivité")

  # Liste des syndicats : les quatre premiers, puis « et N autres »
  liste <- function(titre) {
    if (n == 0) return(shiny::tags$p(class = "ve-interco-vide",
                                     sprintf("%s n'est membre d'aucun syndicat en direct.", majuscule(sujet))))
    max_noms <- 4
    shiny::div(
      class = "ve-interco-syndicats",
      shiny::tags$p(class = "ve-cote-titre", titre),
      shiny::tags$ul(
        class = "ve-interco-liste",
        lapply(utils::head(seq_len(n), max_noms), function(i) shiny::tags$li(
          title = sprintf("%s — %s", syn$nom[i], syn$libelle[i]), syn$nom[i]))),
      if (n > max_noms) shiny::tags$p(
        class = "ve-interco-suite",
        sprintf("et %s", pluriel(n - max_noms, "autre")))
    )
  }

  if (identical(strate, "Commune")) {
    e <- interco$epci
    if (is.null(e)) {
      chiffre <- "Aucune"
      sous_titre <- "Cette commune n'appartient à aucune intercommunalité, comme la loi le permet aux îles d'une seule commune."
    } else {
      chiffre <- e$nom
      sous_titre <- paste(c(e$libelle, pluriel(e$nb_membres, "commune"),
                            financement_fp(e$financement)), collapse = " · ")
    }
    extra <- shiny::tagList(
      liste(sprintf("Membre de %s", quoi(n))),
      if (!is.null(e) && isTRUE(interco$via_epci > 0)) shiny::tags$p(
        class = "ve-interco-via",
        sprintf("Son intercommunalité adhère aussi pour elle à %s.", pluriel(interco$via_epci, "syndicat"))))
  } else if (identical(strate, "Intercommunalité")) {
    g <- interco$groupement
    chiffre <- pluriel(interco$nb_communes, "commune")
    sous_titre <- if (is.null(g)) "membres" else paste(c("membres", g$libelle,
      financement_fp(g$financement)), collapse = " · ")
    extra <- liste(sprintf("Membre de %s", quoi(n)))
  } else {
    chiffre <- quoi(n)
    sous_titre <- sprintf("dont %s est membre", sujet)
    extra <- if (n > 0) liste("Les syndicats") else liste("")
  }

  ve_carte(ns, NULL, chiffre, sous_titre, extra,
           cible = if (avec_rubrique) "intercommunalite",
           titre_cible = "Intercommunalité",
           classe = "ve-carte--interco",
           aide = if (avec_rubrique) AIDES_VUE_ENSEMBLE$interco else AIDES_VUE_ENSEMBLE$cooperations,
           # Département, région : ils coopèrent au sein de syndicats mixtes
           titre = if (avec_rubrique) "Intercommunalité" else "Coopérations")
}
