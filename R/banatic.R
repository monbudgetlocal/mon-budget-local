# Intercommunalité d'une collectivité, d'après BANATIC (data-raw/banatic.rds,
# préparé par data-raw/08_banatic.R) : EPCI à fiscalité propre d'une
# commune, communes membres d'un EPCI, syndicats et autres groupements sans
# fiscalité propre dont la collectivité est membre.

#' Natures juridiques des groupements (codes BANATIC)
NATURES_GROUPEMENT <- c(
  CC = "Communauté de communes",
  CA = "Communauté d'agglomération",
  CU = "Communauté urbaine",
  METRO = "Métropole",
  MET69 = "Métropole de Lyon",
  EPT = "Établissement public territorial",
  SIVU = "Syndicat intercommunal à vocation unique",
  SIVOM = "Syndicat intercommunal à vocation multiple",
  SMF = "Syndicat mixte fermé",
  SMO = "Syndicat mixte ouvert",
  PETR = "Pôle d'équilibre territorial et rural",
  POLEM = "Pôle métropolitain"
)

#' Natures des EPCI à fiscalité propre (la Métropole de Lyon, collectivité à
#' statut particulier, en tient lieu pour ses communes)
NATURES_FP <- c("CC", "CA", "CU", "METRO", "MET69")

#' Groupements sans fiscalité propre qui ne sont pas des syndicats
NATURES_NON_SYNDICATS <- c("EPT", "POLEM", "PETR")

#' Modes de financement (fiscalité) des EPCI à fiscalité propre
FINANCEMENTS_FP <- c(
  FPU = "fiscalité professionnelle unique",
  FISCADD = "fiscalité additionnelle"
)

#' Libellé du mode de financement d'un groupement, rien s'il est inconnu
#' (établissements publics territoriaux du Grand Paris, donnée absente)
#' @keywords internal
financement_fp <- function(code) {
  x <- unname(FINANCEMENTS_FP[code])
  x[!is.na(x)]
}

#' Données BANATIC préparées, en cache
#' @keywords internal
banatic_donnees <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      chemin <- file.path("data-raw", "banatic.rds")
      if (!file.exists(chemin)) return(NULL)
      cache <<- readRDS(chemin)
    }
    cache
  }
})

#' Libellé d'une nature de groupement
#' @keywords internal
libelle_nature <- function(nature) {
  l <- unname(NATURES_GROUPEMENT[nature])
  ifelse(is.na(l), nature, l)
}

#' Intercommunalité d'une collectivité
#'
#' @param siren SIREN de la collectivité
#' @param strate "Commune", "Intercommunalité", "Département" ou "Région"
#' @param donnees données BANATIC (banatic_donnees(), remplaçable en test)
#' @return NULL si BANATIC n'est pas disponible ; sinon une liste :
#'   - strate, date_export
#'   - epci : pour une commune, son EPCI à fiscalité propre (data.frame d'une
#'     ligne : siren, nom, nature, libelle, financement, nb_membres) ou NULL
#'   - groupement : pour un EPCI, sa propre fiche (même forme), ou NULL
#'   - nb_communes : pour un EPCI, nombre de communes membres
#'   - syndicats : groupements sans fiscalité propre dont la collectivité est
#'     membre directement (siren, nom, nature, libelle), triés par nom
#'   - via_epci : pour une commune, nombre de syndicats auxquels son EPCI
#'     adhère pour elle (représentation-substitution)
intercommunalite <- function(siren, strate, donnees = banatic_donnees()) {
  if (is.null(donnees)) return(NULL)
  g <- donnees$groupements
  a <- donnees$adhesions
  fiche <- function(sirens) {
    x <- g[g$siren %in% sirens, c("siren", "nom", "nature", "financement", "nb_membres")]
    x$libelle <- libelle_nature(x$nature)
    x[order(x$nom), , drop = FALSE]
  }
  sans_fp <- function(membre) {
    x <- fiche(a$groupement[a$membre == membre])
    x <- x[!x$nature %in% NATURES_FP, c("siren", "nom", "nature", "libelle"), drop = FALSE]
    # Établissements territoriaux et pôles d'abord, puis les syndicats
    x <- x[order(!x$nature %in% NATURES_NON_SYNDICATS, x$nom), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  res <- list(strate = strate, date_export = donnees$date_export,
              epci = NULL, groupement = NULL, nb_communes = NA_integer_,
              syndicats = sans_fp(siren), via_epci = NA_integer_)
  if (identical(strate, "Commune")) {
    e <- fiche(a$groupement[a$membre == siren])
    e <- e[e$nature %in% NATURES_FP, , drop = FALSE]
    if (nrow(e) > 0) {
      res$epci <- e[1, , drop = FALSE]
      res$via_epci <- nrow(sans_fp(e$siren[1]))
    }
  } else if (identical(strate, "Intercommunalité")) {
    f <- fiche(siren)
    if (nrow(f) > 0) res$groupement <- f[1, , drop = FALSE]
    res$nb_communes <- sum(a$groupement == siren & a$categorie == "commune")
  }
  res
}

#' Sans objet pour la rubrique Intercommunalité (régions, départements)
#' @keywords internal
STRATES_SANS_INTERCOMMUNALITE <- c("Région", "Département")
