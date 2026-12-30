# Pages d'information (« À propos et méthode », « Mentions légales »),
# bandeau de la version bêta et pied de page. Les liens sont de simples
# ancres (#methode, #mentions), lues par app.R comme les autres pages.
# Une règle de calcul modifiée dans R/ se corrige aussi ici.

LIBELLES_INFORMATION <- c(methode = "À propos et méthode", mentions = "Mentions légales")

#' Liens vers les pages d'information
liens_information <- function(classe = NULL) {
  lapply(names(LIBELLES_INFORMATION), function(p) {
    shiny::tags$a(class = classe, href = paste0("#", p), LIBELLES_INFORMATION[[p]])
  })
}

#' Bandeau de la version bêta, en haut de chaque page (se ferme jusqu'au
#' prochain chargement, sans rien enregistrer sur l'appareil)
bandeau_beta <- function(beta = beta_active()) {
  shiny::div(
    class = "mbl-beta", role = "note",
    shiny::tags$p(
      shiny::span(class = "mbl-beta-etiquette", "Version bêta"),
      "Des erreurs peuvent subsister. ",
      # Le panneau du bêta test remplace le courriel tant qu'il est ouvert
      if (beta) {
        shiny::tags$button(type = "button", class = "mbl-beta-lien bt-ouvrir", "Laisser une remarque")
      } else lien_retour("Signaler une erreur ou donner un avis")
    ),
    shiny::tags$button(type = "button", class = "mbl-beta-fermer", `aria-label` = "Masquer ce bandeau",
                       title = "Masquer", onclick = "this.parentElement.remove()", "×")
  )
}

#' Pied de page commun ; « Donner un avis » ouvre le panneau du bêta test
#' tant qu'il est actif, comme le lien du bandeau, puis redevient un courriel
#' @param beta bêta test ouvert
pied_de_page <- function(beta = beta_active()) {
  avis <- if (beta) shiny::tags$button(type = "button", class = "mbl-pied-avis bt-ouvrir", "Donner un avis")
          else lien_retour("Donner un avis")
  shiny::tags$footer(
    class = "mbl-pied",
    shiny::tags$nav(`aria-label` = "Informations sur le site", liens_information(), avis),
    shiny::tags$p("Données publiques de la DGFiP, de l'OFGL et de la DGCL. Site indépendant de ces administrations.")
  )
}

#' Cadre d'une page d'information
#' @keywords internal
page_information <- function(id, chapeau, ...) {
  shiny::div(
    class = "mbl-info",
    shiny::tags$a(class = "mbl-info-retour", href = "#accueil", mbl_icon("home"), "Accueil"),
    shiny::tags$h1(LIBELLES_INFORMATION[[id]]),
    shiny::tags$p(class = "mbl-info-chapeau", chapeau),
    ...
  )
}

info_section <- function(titre, ...) {
  shiny::tags$section(
    shiny::tags$h2(titre),
    lapply(list(...), function(x) if (is.character(x)) shiny::tags$p(x) else x)
  )
}
info_liste <- function(...) shiny::tags$ul(lapply(list(...), shiny::tags$li))
info_lien <- function(libelle, url) shiny::tags$a(href = url, target = "_blank", rel = "noopener", libelle)

#' Première année du détail par compte, par type de collectivité
#' @keywords internal
debut_balances <- function(famille) min(annees_balances_dgfip(famille))

#' Page « À propos et méthode »
#' @param id_sources identifiant de la sortie qui porte le tableau des sources
page_methode <- function(id_sources) {
  repere <- function(strate) sprintf("%d et %d ans", SEUILS_DESENDETTEMENT[[strate]][1], SEUILS_DESENDETTEMENT[[strate]][2])
  page_information(
    "methode",
    paste("Mon budget local présente les comptes des communes, des intercommunalités, des départements et",
          "des régions à partir de données publiques. Cette page explique d'où viennent les chiffres et comment ils sont calculés."),
    info_section(
      "Le projet",
      paste("L'outil s'adresse aux habitants qui veulent comprendre le budget de leur collectivité. Il est indépendant",
            "des collectivités et des administrations dont il réutilise les données."),
      paste("Il s'agit d'une version bêta. Les textes et les calculs sont encore en cours de relecture.",
            "Les documents budgétaires votés par la collectivité font seuls foi."),
      shiny::tags$p("Le code de l'application est public, sous licence libre EUPL 1.2. ",
                    info_lien("Consulter le code sur GitHub", DEPOT_CODE))
    ),
    info_section(
      "Ce que montrent les chiffres",
      info_liste(
        "Les montants sont ceux réellement exécutés, tels que le comptable public les a enregistrés. Les prévisions votées en début d'année n'apparaissent pas.",
        paste("Ils portent en général sur le budget principal. L'eau, l'assainissement ou les transports relèvent souvent de budgets annexes,",
              "qui ne sont pas comptés. La part de l'intercommunalité dans les dépenses du territoire les inclut."),
        "Seules les opérations réelles sont retenues. Les écritures comptables sans mouvement d'argent, comme les amortissements, sont écartées.",
        "Les montants sont en euros courants, inflation comprise.",
        "Les montants par habitant rapportent chaque année à la population de cette même année."
      )
    ),
    info_section(
      "Les principaux calculs",
      shiny::tags$dl(
        shiny::tags$dt("Recettes et dépenses de fonctionnement"),
        shiny::tags$dd("Les comptes sont regroupés selon les définitions de l'Observatoire des finances et de la gestion publique locales (OFGL). Les ventes de biens sont exclues des recettes."),
        shiny::tags$dt("Épargne brute"),
        shiny::tags$dd("Recettes de fonctionnement moins dépenses de fonctionnement, intérêts de la dette compris. Le taux d'épargne brute la rapporte aux recettes de fonctionnement."),
        shiny::tags$dt("Épargne nette"),
        shiny::tags$dd("Épargne brute moins le capital des emprunts remboursé dans l'année."),
        shiny::tags$dt("Capacité de désendettement"),
        shiny::tags$dd("Dette au 31 décembre divisée par l'épargne brute de l'année. Le résultat est un nombre d'années.")
      )
    ),
    info_section(
      "Les repères de couleur",
      sprintf("Le taux d'épargne brute appelle la vigilance sous %d %% des recettes et l'alerte sous %d %%.",
              SEUILS_TAUX_EPARGNE[["vigilance"]], SEUILS_TAUX_EPARGNE[["alerte"]]),
      sprintf("La capacité de désendettement a deux repères, de vigilance puis d'alerte. Ils sont de %s pour les communes, les intercommunalités et les régions. Ils sont de %s pour les départements.",
              repere("Commune"), repere("Département")),
      "Ces repères sont d'usage courant dans l'analyse financière locale. Leur franchissement ne suffit pas à juger une gestion."
    ),
    info_section(
      "Les comparaisons",
      paste("Une commune est comparée aux communes de la même tranche de population, une intercommunalité à celles de même nature et de même taille.",
            "Les départements et les régions sont comparés à l'ensemble de leur catégorie."),
      "La moyenne d'un groupe divise le total de ses montants par le total de ses habitants. Les grandes collectivités y pèsent donc davantage.",
      "Deux collectivités de même taille peuvent exercer des compétences différentes. Une dépense plus élevée peut correspondre à un service rendu en plus."
    ),
    info_section(
      "Les limites à connaître",
      info_liste(
        sprintf("Le détail par compte commence en %d pour les communes, en %d pour les intercommunalités et les départements, en %d pour les régions.",
                debut_balances("communes"), debut_balances("gfp"), debut_balances("regions")),
        "La répartition par politique publique n'est pas publiée pour les communes de moins de 3 500 habitants.",
        "Les règles comptables ont changé avec la nomenclature M57, adoptée à des dates différentes selon les collectivités. Certaines séries présentent une rupture cette année-là.",
        "La conversion des anciennes politiques publiques vers la M57 est une estimation établie par Mon budget local. Elle n'est utilisée que si vous la demandez.",
        "La base BANATIC ne décrit pas les compétences des communes. Une compétence qu'aucun groupement ne déclare est présentée comme restée à la commune."
      )
    ),
    info_section(
      "Vérifier un chiffre",
      paste("Le bouton « ? » de chaque tuile donne la définition de l'indicateur, son calcul et ses précautions de lecture.",
            "La ligne « Sources » en bas de chaque rubrique précise l'origine des données. L'export en CSV ou Excel donne les valeurs affichées."),
      paste("Les recettes, les dépenses et l'épargne brute de Marseille ont été rapprochées de ses comptes officiels de 2024 et 2025.",
            "Les montants concordent au centime, une fois neutralisées les différences de définition.")
    ),
    info_section(
      "Les sources",
      "La date est celle de la dernière mise à jour publiée par le producteur. L'application garde une copie des données consultées, qui peut être un peu plus ancienne.",
      shiny::uiOutput(id_sources),
      shiny::tags$p("Les données sous Licence Ouverte sont réutilisables à condition de citer leur source et leur date. ",
                    info_lien("Lire la Licence Ouverte 2.0", "https://www.data.gouv.fr/pages/legal/licences/etalab-2.0"))
    )
  )
}

#' Tableau des sources, avec les dates demandées aux portails
tableau_sources <- function() {
  shiny::div(
    class = "mbl-info-tableau",
    shiny::tags$table(
      shiny::tags$thead(shiny::tags$tr(lapply(c("Source", "Usage", "Mise à jour", "Licence"),
                                             function(t) shiny::tags$th(scope = "col", t)))),
      shiny::tags$tbody(lapply(sources_donnees(), function(s) {
        shiny::tags$tr(
          shiny::tags$td(info_lien(s$nom, s$lien), shiny::tags$small(s$producteur)),
          shiny::tags$td(`data-titre` = "Usage", s$usage),
          shiny::tags$td(`data-titre` = "Mise à jour", date_source(s)),
          shiny::tags$td(`data-titre` = "Licence", s$licence)
        )
      }))
    )
  )
}

#' Identité de l'éditeur (R/editeur.R) ; ce qui manque est signalé en clair
#' @keywords internal
mentions_editeur <- function(editeur = EDITEUR) {
  a_completer <- champs_editeur_manquants(editeur)
  if (length(a_completer) > 0) {
    return(shiny::tags$p(class = "mbl-info-a-completer",
                         "À compléter avant la mise en ligne dans R/editeur.R (", paste(a_completer, collapse = ", "), ")"))
  }
  contact <- shiny::tags$li("Contact ", lien_retour(if (contact_formulaire(editeur$contact)) "formulaire en ligne" else editeur$contact,
                                                   contact = editeur$contact))
  if (isTRUE(editeur$non_professionnel)) {
    loi <- "Comme le permet l'article 1-1 de la loi n° 2004-575 du 21 juin 2004,"
    return(shiny::tagList(
      shiny::tags$p(if (is.null(editeur$nom)) {
        paste("Ce site est édité à titre non professionnel par une personne physique.", loi,
              "son identité est connue de l'hébergeur et n'est pas publiée ici.")
      } else {
        paste0("Ce site est édité à titre non professionnel par ", editeur$nom, ", responsable de la publication. ", loi,
               " ses coordonnées personnelles sont connues de l'hébergeur et ne sont pas publiées ici.")
      }),
      shiny::tags$ul(contact)))
  }
  shiny::tagList(
    shiny::tags$p(sprintf("%s, éditeur du site et responsable de la publication.", editeur$nom)),
    shiny::tags$ul(shiny::tags$li(editeur$adresse), shiny::tags$li(editeur$telephone), contact))
}

#' Page « Mentions légales »
page_mentions <- function(editeur = EDITEUR, beta = beta_active()) {
  page_information(
    "mentions",
    "Qui publie ce site, où il est hébergé, ce qu'il fait de vos données et comment réutiliser son contenu.",
    info_section("Éditeur", mentions_editeur(editeur)),
    info_section(
      "Hébergeur",
      HEBERGEUR$nom,
      info_liste(HEBERGEUR$adresse, HEBERGEUR$telephone, info_lien("shinyapps.io", HEBERGEUR$site)),
      "Les serveurs se trouvent aux États-Unis, chez Amazon Web Services."
    ),
    info_section(
      "Données personnelles",
      "Le site ne demande ni compte ni inscription. Il ne mesure pas l'audience, n'affiche pas de publicité et n'enregistre rien sur votre appareil.",
      shiny::tags$h3("Hébergement"),
      shiny::tags$p("Comme tout hébergeur, Posit peut traiter des données techniques de connexion (adresse IP notamment) et déposer un cookie nécessaire au fonctionnement du service. ",
                    info_lien("Politique de confidentialité de Posit (en anglais)", "https://posit.co/about/privacy-policy/")),
      shiny::tags$h3("Collectivités autour de moi"),
      "Ce bouton est facultatif. Votre navigateur vous demande l'autorisation, puis transmet votre position directement à geo.api.gouv.fr, un service de l'État, qui indique votre commune. Mon budget local ne reçoit que le code de cette commune et ne conserve pas votre position.",
      shiny::tags$h3("Messages des lecteurs"),
      "Si vous écrivez, votre adresse et votre message servent uniquement à vous répondre et à corriger le site. Ils sont conservés le temps de traiter votre demande.",
      if (beta) shiny::tagList(
        shiny::tags$h3("Bêta test"),
        shiny::tags$p(sprintf("Jusqu'au %s, le bouton « Bêta test » permet de laisser une remarque. ", beta_date_fin()),
                      "Sont enregistrés votre message, la date, la page et la collectivité affichées, l'élément désigné et la largeur de votre écran. Votre nom et votre adresse électronique ne sont pas demandés. N'écrivez pas d'information personnelle dans le message."),
        shiny::tags$p("Les remarques sont conservées aux États-Unis par Grist Labs, dans un tableau accessible au seul éditeur, le temps de corriger le site. ",
                      info_lien("Politique de confidentialité de Grist (en anglais)", "https://www.getgrist.com/privacy/"))
      ),
      shiny::tags$p("Vous pouvez demander l'accès à ces données, leur rectification ou leur effacement par la même voie. En cas de désaccord, vous pouvez saisir la ",
                    info_lien("CNIL", "https://www.cnil.fr/fr/plaintes"), ".")
    ),
    info_section(
      "Réutilisation",
      shiny::tags$p("Les données publiques affichées restent soumises aux conditions de leurs producteurs, présentées dans ",
                    shiny::tags$a(href = "#methode", "À propos et méthode"), "."),
      "Pour citer un graphique ou un tableau, indiquez « Mon budget local, d'après » suivi de la source et de l'année des données.",
      "La réutilisation de ces données n'implique aucune approbation de la part des administrations qui les publient."
    ),
    info_section(
      "Responsabilité",
      "Les informations sont fournies pour comprendre les finances locales. Elles peuvent comporter des erreurs et ne remplacent ni les documents officiels ni un conseil professionnel."
    ),
    info_section(
      "Accessibilité",
      "Le site n'a pas encore fait l'objet d'un audit d'accessibilité. Si un contenu vous est inaccessible, signalez-le et il vous sera transmis sous une autre forme."
    ),
    info_section(
      "Logiciels utilisés",
      "L'application est construite avec R et Shiny. Les images sont produites par html-to-image, sous licence MIT."
    )
  )
}
