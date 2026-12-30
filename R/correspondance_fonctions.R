# Table de correspondance des fonctions M14 (communes), M52 (départements)
# et M71 (régions) vers les fonctions de premier niveau de la M57.
#
# Table établie par Mon budget local, non officielle : à notre connaissance,
# la DGCL ne publie pas de correspondance des fonctions (contrairement aux
# comptes de nature). Elle sert au mode « Converti en M57 (estimation) » de
# la rubrique Investissement et de l'explorateur ; par défaut, chaque année
# reste dans sa nomenclature d'origine.
#
# Règle : le préfixe le plus long l'emporte (« 252 » avant « 2 »). Un code
# qu'aucune ligne ne couvre va dans « Non réparti ». Fiabilité :
#   - exacte : même périmètre ;
#   - regroupement : fonctions entières fusionnées, sans perte ;
#   - approximative : fonction répartie selon ses sous-fonctions, ou
#     périmètre voisin sans être identique.
# Codes relevés sur les balances de Marseille (M14, 2012-2023) et des
# Bouches-du-Rhône (M52, 2012-2023) ; M71 non vérifiée sur données.

ligne_correspondance <- function(nomenclature, prefixe, libelle, cible, fiabilite) {
  data.frame(nomenclature = nomenclature, prefixe = prefixe, libelle = libelle, cible = cible,
             fiabilite = fiabilite, stringsAsFactors = FALSE)
}

CORRESPONDANCE_FONCTIONS_M57 <- rbind(
  # Communes : M14 → M57
  ligne_correspondance("M14", "01", "Opérations non ventilables", "01", "exacte"),
  ligne_correspondance("M14", "0", "Services généraux des administrations publiques locales", "0", "exacte"),
  ligne_correspondance("M14", "1", "Sécurité et salubrité publiques (police, pompiers, hygiène)", "1", "exacte"),
  ligne_correspondance("M14", "2", "Enseignement et formation (écoles, restauration et sport scolaires)", "2", "exacte"),
  ligne_correspondance("M14", "252", "Transports scolaires", "8", "approximative"),
  ligne_correspondance("M14", "3", "Culture", "3", "regroupement"),
  ligne_correspondance("M14", "4", "Sport et jeunesse", "3", "regroupement"),
  ligne_correspondance("M14", "5", "Interventions sociales et santé", "4", "regroupement"),
  ligne_correspondance("M14", "6", "Famille (personnes âgées, crèches et garderies)", "4", "regroupement"),
  ligne_correspondance("M14", "7", "Logement", "5", "regroupement"),
  ligne_correspondance("M14", "81", "Services urbains : services communs", "5", "approximative"),
  ligne_correspondance("M14", "811", "Eau et assainissement", "7", "approximative"),
  ligne_correspondance("M14", "812", "Collecte et traitement des ordures ménagères", "7", "approximative"),
  ligne_correspondance("M14", "813", "Propreté urbaine", "7", "approximative"),
  ligne_correspondance("M14", "814", "Éclairage public", "5", "approximative"),
  ligne_correspondance("M14", "815", "Transports urbains", "8", "approximative"),
  ligne_correspondance("M14", "816", "Autres réseaux et services divers", "5", "approximative"),
  ligne_correspondance("M14", "82", "Aménagement urbain (services communs, espaces verts, autres opérations)", "5", "approximative"),
  ligne_correspondance("M14", "821", "Équipements de voirie", "8", "approximative"),
  ligne_correspondance("M14", "822", "Voirie communale et routes", "8", "approximative"),
  ligne_correspondance("M14", "83", "Environnement (eaux, milieu naturel)", "7", "approximative"),
  ligne_correspondance("M14", "9", "Action économique (marchés, commerce, tourisme)", "6", "exacte"),
  # Départements : M52 → M57
  ligne_correspondance("M52", "01", "Opérations non ventilables", "01", "exacte"),
  ligne_correspondance("M52", "0", "Services généraux", "0", "exacte"),
  ligne_correspondance("M52", "1", "Sécurité (dont incendie et secours)", "1", "exacte"),
  ligne_correspondance("M52", "2", "Enseignement (collèges, enseignement supérieur)", "2", "exacte"),
  ligne_correspondance("M52", "3", "Culture, vie sociale, jeunesse, sports et loisirs", "3", "exacte"),
  ligne_correspondance("M52", "4", "Prévention médico-sociale", "4", "regroupement"),
  ligne_correspondance("M52", "5", "Action sociale", "4", "regroupement"),
  ligne_correspondance("M52", "6", "Réseaux et infrastructures (routes et voirie)", "8", "approximative"),
  ligne_correspondance("M52", "68", "Autres réseaux (dont numérique)", "5", "approximative"),
  ligne_correspondance("M52", "7", "Aménagement et environnement (aménagement, logement, aides aux communes)", "5", "approximative"),
  ligne_correspondance("M52", "73", "Environnement", "7", "approximative"),
  ligne_correspondance("M52", "8", "Transports", "8", "exacte"),
  ligne_correspondance("M52", "9", "Développement économique", "6", "exacte"),
  # Régions : M71 → M57
  ligne_correspondance("M71", "01", "Opérations non ventilables", "01", "exacte"),
  ligne_correspondance("M71", "0", "Services généraux", "0", "exacte"),
  ligne_correspondance("M71", "1", "Formation professionnelle et apprentissage", "2", "regroupement"),
  ligne_correspondance("M71", "2", "Enseignement", "2", "regroupement"),
  ligne_correspondance("M71", "3", "Culture, sports et loisirs", "3", "exacte"),
  ligne_correspondance("M71", "4", "Santé et action sociale", "4", "exacte"),
  ligne_correspondance("M71", "5", "Aménagement des territoires", "5", "exacte"),
  ligne_correspondance("M71", "6", "Gestion des fonds européens", "0", "regroupement"),
  ligne_correspondance("M71", "7", "Environnement", "7", "exacte"),
  ligne_correspondance("M71", "8", "Transports", "8", "exacte"),
  ligne_correspondance("M71", "9", "Action économique", "6", "exacte")
)

# Code de la ligne « Non réparti » (montants qu'aucune règle ne couvre)
FONCTION_NON_REPARTIE <- "NR"

#' Fonction M57 de chaque code d'origine (préfixe le plus long)
#'
#' @param fonction codes fonction tels que publiés (« 822 », « 0202 »…)
#' @param nomenclature nomenclature de chaque ligne (« M14 », « M52 »…)
#' @return data.frame cible, fiabilite, prefixe (NA si non couvert)
correspondance_m57 <- function(fonction, nomenclature) {
  famille <- substr(nomenclature, 1, 3)
  table <- CORRESPONDANCE_FONCTIONS_M57
  res <- data.frame(cible = rep(FONCTION_NON_REPARTIE, length(fonction)), fiabilite = "non répartie",
                    prefixe = NA_character_, stringsAsFactors = FALSE)
  for (i in seq_along(fonction)) {
    code <- fonction[i]
    if (is.na(code) || !nzchar(code)) {
      res[i, ] <- list("01", "exacte", "01")   # sans fonction : avec le non ventilable, comme en M57
      next
    }
    t <- table[table$nomenclature == famille[i] & startsWith(code, table$prefixe), ]
    if (nrow(t) == 0) next
    t <- t[which.max(nchar(t$prefixe)), ]
    res[i, ] <- list(t$cible, t$fiabilite, t$prefixe)
  }
  res
}

#' Convertit en M57 les lignes d'une balance par fonction tenue dans une
#' autre nomenclature (les lignes M57 sont inchangées)
#'
#' @param balance table normalisée avec colonne fonction
#' @return la balance, fonction et nomenclature converties, avec les
#'   colonnes origine_nomenclature, origine_fonction, fiabilite
convertir_balance_m57 <- function(balance) {
  balance$origine_nomenclature <- balance$nomenclature
  balance$origine_fonction <- balance$fonction
  balance$fiabilite <- "M57"
  a_convertir <- !startsWith(balance$nomenclature, "M57") & substr(balance$nomenclature, 1, 3) %in%
    unique(CORRESPONDANCE_FONCTIONS_M57$nomenclature)
  if (any(a_convertir)) {
    # Codes distincts seulement : la recherche de préfixe se fait une fois par code
    cles <- unique(data.frame(f = balance$fonction[a_convertir], n = balance$nomenclature[a_convertir]))
    corr <- correspondance_m57(cles$f, cles$n)
    idx <- match(paste(balance$fonction, balance$nomenclature), paste(cles$f, cles$n))
    balance$fonction[a_convertir] <- corr$cible[idx[a_convertir]]
    balance$fiabilite[a_convertir] <- corr$fiabilite[idx[a_convertir]]
    balance$nomenclature[a_convertir] <- "M57"
  }
  balance
}

#' Part des dépenses d'équipement converties selon la fiabilité de la règle
#'
#' @param balance_convertie résultat de convertir_balance_m57()
#' @return data.frame exercice, fiabilite, montant, part (en % de l'exercice)
bilan_conversion <- function(balance_convertie) {
  e <- lignes_equipement_fonction(balance_convertie)
  e <- e[e$fiabilite != "M57", ]
  if (nrow(e) == 0) return(data.frame(exercice = integer(), fiabilite = character(), montant = numeric(), part = numeric()))
  res <- aggregate(montant ~ exercice + fiabilite, data = e, FUN = sum)
  res$part <- round(100 * res$montant / ave(res$montant, res$exercice, FUN = sum), 1)
  res[order(res$exercice, res$fiabilite), ]
}

#' Table de correspondance à afficher (fenêtre ouverte depuis les tuiles)
#' @param id identifiant HTML de la fenêtre
table_correspondance_dialogue <- function(id) {
  m57 <- FONCTIONS$M57
  libelle_cible <- function(c) ifelse(c == "01", "Opérations non ventilables", paste(c, unname(m57[c])))
  titres <- c(M14 = "Communes : M14 → M57", M52 = "Départements : M52 → M57", M71 = "Régions : M71 → M57")
  shiny::tags$dialog(
    id = id, class = "mbl-dialogue",
    shiny::tags$button(type = "button", class = "mbl-dialogue-fermer", `aria-label` = "Fermer",
                       onclick = sprintf("document.getElementById('%s').close()", id), "×"),
    shiny::tags$h3("Correspondance des fonctions avec la M57"),
    shiny::tags$p(class = "mbl-dialogue-note", paste(
      "Table établie par Mon budget local, non officielle, qui sert seulement à l'option « Convertir les",
      "fonctions en M57 (estimation) ». Le préfixe le plus long l'emporte (252 avant 2) et un code non couvert va dans",
      "« Non réparti ». « Exacte » signale un même périmètre, « regroupement » des fonctions entières fusionnées,",
      "« approximative » une fonction répartie selon ses sous-fonctions ou un périmètre voisin.")),
    lapply(names(titres), function(n) {
      t <- CORRESPONDANCE_FONCTIONS_M57[CORRESPONDANCE_FONCTIONS_M57$nomenclature == n, ]
      shiny::tagList(
        shiny::tags$h4(titres[[n]]),
        shiny::tags$table(
          class = "mbl-dialogue-table",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Code"), shiny::tags$th(sprintf("Fonction %s", n)),
                                           shiny::tags$th("Fonction M57"), shiny::tags$th("Fiabilité"))),
          shiny::tags$tbody(lapply(seq_len(nrow(t)), function(i) shiny::tags$tr(
            shiny::tags$td(t$prefixe[i]), shiny::tags$td(t$libelle[i]), shiny::tags$td(libelle_cible(t$cible[i])),
            shiny::tags$td(shiny::span(class = paste0("mbl-fiabilite mbl-fiabilite--", t$fiabilite[i]), t$fiabilite[i]))
          )))
        )
      )
    }),
    shiny::tags$p(class = "mbl-dialogue-note", paste(
      "Codes relevés sur les balances de Marseille (M14) et des Bouches-du-Rhône (M52). La partie M71 n'a pas",
      "encore été vérifiée sur données. Les fonctions viennent des balances comptables DGFiP par fonction."))
  )
}

#' Lien « Voir la table de correspondance » qui ouvre la fenêtre
lien_table_correspondance <- function(id) {
  mbl_lien_texte("Voir la table de correspondance",
                 "Comment les fonctions M14, M52 et M71 sont reclassées en M57, et avec quelle fiabilité",
                 sprintf("document.getElementById('%s').showModal()", id))
}
