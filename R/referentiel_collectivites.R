# Référentiel des collectivités : construction (à partir des listes OFGL),
# chargement dans l'app, normalisation et recherche par nom.
#
# Chaque collectivité y figure une seule fois, identifiée par son SIREN,
# qui est aussi la clé des balances comptables DGFiP.

#' Numéros de territoire des EPT de la Métropole du Grand Paris
#'
#' Absents des listes OFGL. Vérifiés par recoupement (Apur, DRIEAT, et les
#' libellés des budgets dans les balances DGFiP : "PLAINE COMMUNE T6",
#' "EST ENSEMBLE T8", "T10 ASSAINISSEMENT…"). Paris (T1) est la commune.
NUMEROS_EPT <- c(
  "200057966" = "T2",  # Vallée Sud Grand Paris
  "200057974" = "T3",  # Grand Paris Seine Ouest
  "200057982" = "T4",  # Paris Ouest La Défense
  "200057990" = "T5",  # Boucle Nord de Seine
  "200057867" = "T6",  # Plaine Commune
  "200058097" = "T7",  # Paris Terres d'Envol
  "200057875" = "T8",  # Est Ensemble
  "200058790" = "T9",  # Grand Paris - Grand Est
  "200057941" = "T10", # Paris-Est-Marne et Bois
  "200058006" = "T11", # Grand Paris Sud Est Avenir
  "200058014" = "T12"  # Grand-Orly Seine Bièvre
)

#' Construit le référentiel à partir des listes OFGL
#'
#' Règles (choix du projet) :
#' - Collectivité unique (même SIREN en région et en département : Corse,
#'   Guyane, Martinique, Mayotte) : gardée une fois, côté Région, avec la
#'   mention "collectivité unique".
#' - Ville de Paris (même SIREN en commune, en département et en EPT) :
#'   gardée une fois, côté Commune.
#' - Métropole de Lyon (même SIREN en intercommunalité et en département,
#'   puisqu'elle exerce les compétences départementales) : gardée une fois,
#'   côté Intercommunalité, avec la mention "statut particulier".
#' - Collectivité européenne d'Alsace : côté Département, sous son nom complet.
#' - Intercommunalités : EPCI à fiscalité propre et EPT (avec leur numéro de
#'   territoire) ; les "communes isolées" (CI, îles mono-communales) sont des
#'   communes, pas des intercommunalités.
#' - Communes : une ligne par SIREN, avec les SIREN de rattachement
#'   (intercommunalité, EPT, département, région). Les communes de la
#'   Métropole du Grand Paris figurent deux fois dans la liste OFGL (au titre
#'   de la Métropole et de leur EPT) : elles sont fusionnées.
#'
#' @param regions,departements,gfps,communes listes OFGL carto_liste_*
#'   (toutes colonnes en caractères)
#' @param populations data.frame(siren, ptot) toutes strates confondues
#' @return data.frame : siren, nom, strate, famille_dgfip, code_insee,
#'   complement, population, siren_gfp, siren_ept, siren_dep, siren_reg ;
#'   trié par strate puis population décroissante. famille_dgfip indique
#'   dans quelle famille de balances DGFiP chercher la collectivité
#'   (communes, gfp, departements, regions) : une collectivité unique,
#'   affichée en Région, est publiée avec les départements.
construire_referentiel_collectivites <- function(regions, departements, gfps, communes, populations) {
  sirens_communes <- unique(communes$siren_com)
  sirens_uniques <- intersect(regions$siren_reg, departements$siren_dep)
  sirens_metropoles_dep <- intersect(gfps$siren_gfp, departements$siren_dep)

  lignes <- function(siren, nom, strate, code_insee = NA_character_, complement = NA_character_,
                     siren_gfp = NA_character_, siren_ept = NA_character_,
                     siren_dep = NA_character_, siren_reg = NA_character_) {
    data.frame(
      siren = siren, nom = nom, strate = strate, code_insee = code_insee,
      complement = complement, siren_gfp = siren_gfp, siren_ept = siren_ept,
      siren_dep = siren_dep, siren_reg = siren_reg, stringsAsFactors = FALSE
    )
  }

  reg <- lignes(
    regions$siren_reg, regions$nom_reg, "Région", regions$insee_reg,
    ifelse(regions$siren_reg %in% sirens_uniques, "collectivité unique", NA_character_)
  )

  departements <- departements[!(departements$siren_dep %in%
                                   c(sirens_uniques, sirens_communes, sirens_metropoles_dep)), ]
  dep <- lignes(
    departements$siren_dep, departements$nom_dep, "Département", departements$insee_dep,
    siren_reg = departements$siren_reg
  )
  alsace <- dep$code_insee == "67A"
  dep$nom[alsace] <- "Collectivité européenne d'Alsace"
  dep$complement[alsace] <- "ex-Bas-Rhin et Haut-Rhin"

  gfps <- gfps[gfps$categ_gfp %in% c("GFP", "EPT") & !(gfps$siren_gfp %in% sirens_communes), ]
  ept_sans_numero <- gfps$nom_gfp[gfps$categ_gfp == "EPT" & !(gfps$siren_gfp %in% names(NUMEROS_EPT))]
  if (length(ept_sans_numero) > 0) {
    stop("EPT sans numéro de territoire (compléter NUMEROS_EPT) : ",
         paste(ept_sans_numero, collapse = ", "))
  }
  interco <- lignes(
    gfps$siren_gfp, gfps$nom_gfp, "Intercommunalité",
    complement = unname(NUMEROS_EPT[gfps$siren_gfp]),
    siren_dep = gfps$siren_dep, siren_reg = gfps$siren_reg
  )
  interco$complement[interco$siren %in% sirens_metropoles_dep] <- "statut particulier"

  # Ligne de référence d'une commune : son rattachement à l'EPCI (ou CI)
  # plutôt qu'à l'EPT ; le rattachement à l'EPT est repris à part.
  communes <- communes[order(communes$categ_gfp == "EPT"), ]
  ept <- communes[communes$categ_gfp == "EPT" & communes$siren_gfp != communes$siren_com, ]
  communes <- communes[!duplicated(communes$siren_com), ]
  com <- lignes(
    communes$siren_com, communes$nom_com, "Commune", communes$insee_com,
    complement = code_departement_insee(communes$insee_com),
    siren_gfp = ifelse(communes$categ_gfp == "GFP", communes$siren_gfp, NA_character_),
    siren_ept = ept$siren_gfp[match(communes$siren_com, ept$siren_com)],
    siren_dep = communes$siren_dep, siren_reg = communes$siren_reg
  )

  reg$famille_dgfip <- ifelse(reg$siren %in% sirens_uniques, "departements", "regions")
  dep$famille_dgfip <- "departements"
  interco$famille_dgfip <- "gfp"
  com$famille_dgfip <- "communes"

  ref <- rbind(reg, dep, interco, com)
  if (anyDuplicated(ref$siren)) {
    stop("SIREN en double dans le référentiel : ",
         paste(unique(ref$siren[duplicated(ref$siren)]), collapse = ", "))
  }

  ref$population <- as.numeric(populations$ptot)[match(ref$siren, populations$siren)]
  ref <- ref[order(ref$strate, -ref$population), ]
  row.names(ref) <- NULL
  ref
}

#' Département d'une commune, tiré de son code INSEE (2A/2B, 971…976)
#' @keywords internal
code_departement_insee <- function(insee_com) {
  ifelse(startsWith(insee_com, "97"), substr(insee_com, 1, 3), substr(insee_com, 1, 2))
}

#' Normalise un texte pour une recherche tolérante
#'
#' Insensible à la casse, aux accents, aux ligatures (œ, æ) et à la
#' ponctuation : traits d'union, apostrophes, points deviennent des espaces.
#' Les abréviations "St"/"Ste" sont développées en "saint"/"sainte".
#' Ex. "L'Île-Saint-Denis" et "ile st denis" donnent tous deux
#' "l ile saint denis" / "ile saint denis".
#' @keywords internal
normaliser_texte <- function(x) {
  x <- tolower(x)
  x <- gsub("œ", "oe", x, fixed = TRUE)
  x <- gsub("æ", "ae", x, fixed = TRUE)
  accents <- "àâäáãåèéêëìíîïòóôöõùúûüÿçñ"
  sans_accents <- "aaaaaaeeeeiiiiooooouuuuycn"
  x <- chartr(accents, sans_accents, x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- gsub("\\bste\\b", "sainte", x, perl = TRUE)
  x <- gsub("\\bst\\b", "saint", x, perl = TRUE)
  trimws(x)
}

#' Filtre et classe les collectivités correspondant à une recherche
#'
#' Chaque mot de la recherche doit correspondre au début d'un mot du nom,
#' dans n'importe quel ordre ("ile" trouve "L'Île-…" mais pas "…-de-Pile").
#' Classement : correspondance exacte, puis nom commençant par la
#' recherche, puis le reste — à égalité, les plus peuplées d'abord, toutes
#' strates confondues.
#' @keywords internal
rechercher_collectivites <- function(reference, texte) {
  requete <- normaliser_texte(texte)
  if (!nzchar(requete)) {
    return(reference[0, , drop = FALSE])
  }
  mots <- strsplit(requete, " ", fixed = TRUE)[[1]]
  garde <- rep(TRUE, nrow(reference))
  for (mot in mots) {
    # Après normalisation, `mot` ne contient que [a-z0-9] : sûr en regex.
    garde <- garde & grepl(paste0("(^| )", mot), reference$nom_normalise)
  }
  candidats <- reference[garde, , drop = FALSE]
  exact <- candidats$nom_normalise == requete
  prefixe <- startsWith(candidats$nom_normalise, requete)
  # Toutes strates confondues : les plus peuplées d'abord, à pertinence égale
  population <- if (is.null(candidats$population)) rep(0, nrow(candidats)) else as.numeric(candidats$population)
  population[is.na(population)] <- 0
  candidats[order(!exact, !prefixe, -population), , drop = FALSE]
}

#' Numéros de département des départements et des intercommunalités,
#' placés en tête de leur complément (affiché entre parenthèses après le nom,
#' comme pour les communes) : « Nord (59) », « CA du Grand Annecy (74) »,
#' « Boucle Nord de Seine (92 · T5) ». Déduits des communes rattachées
#' (siren_dep, siren_gfp, siren_ept), dans l'ordre des numéros : un
#' groupement à cheval sur plusieurs départements les reçoit tous (au-delà
#' de max_numeros, les plus représentés, suivis de « … »).
#' @param reference référentiel (siren, strate, complement, siren_gfp,
#'   siren_ept, siren_dep)
#' @param max_numeros numéros affichés au plus
#' @keywords internal
completer_numeros_departement <- function(reference, max_numeros = 4) {
  com <- reference[reference$strate == "Commune" & !is.na(reference$complement), , drop = FALSE]
  numeros <- function(rattachement) {
    liens <- data.frame(parent = c(com$siren_dep, com$siren_gfp, if (!is.null(com$siren_ept)) com$siren_ept),
                        numero = com$complement, stringsAsFactors = FALSE)
    liens <- liens[!is.na(liens$parent) & liens$parent %in% rattachement, , drop = FALSE]
    if (nrow(liens) == 0) return(stats::setNames(character(), character()))
    vapply(split(liens$numero, liens$parent), function(x) {
      t <- sort(table(x), decreasing = TRUE)
      garde <- sort(utils::head(names(t), max_numeros))
      paste0(paste(garde, collapse = ", "), if (length(t) > max_numeros) ", …" else "")
    }, "")
  }
  cibles <- reference$strate %in% c("Département", "Intercommunalité")
  n <- numeros(reference$siren[cibles])
  num <- unname(n[reference$siren])
  a_num <- cibles & !is.na(num) & nzchar(num)
  reference$complement[a_num] <- ifelse(is.na(reference$complement[a_num]), num[a_num],
                                        paste(num[a_num], reference$complement[a_num], sep = " · "))
  reference
}

#' Nom affiché d'une collectivité, suivi de son complément entre
#' parenthèses (numéro de département, numéro d'EPT…) : « Annecy (74) »,
#' « CA du Grand Annecy (74) »
#' @param nom,complement vecteurs de même longueur
#' @keywords internal
nom_avec_complement <- function(nom, complement) {
  if (length(complement) == 0) return(nom)
  complement <- as.character(complement)
  ifelse(is.na(complement) | !nzchar(complement), nom, paste0(nom, " (", complement, ")"))
}

# Chargé une seule fois par processus R (pas par session utilisateur) :
# les ~36 000 collectivités tiennent en mémoire, inutile de relire le
# fichier à chaque connexion.
.collectivites_reference_cache <- NULL

#' Référentiel des collectivités, tel que chargé par l'app
#'
#' Construit par data-raw/01_collectivites_reference.R ; on y ajoute la
#' forme normalisée des noms (nom_normalise) utilisée par la recherche.
#' @keywords internal
collectivites_reference <- function() {
  if (is.null(.collectivites_reference_cache)) {
    chemin <- file.path("data-raw", "collectivites_reference.rds")
    if (!file.exists(chemin)) {
      stop(
        "Référentiel des collectivités introuvable. Exécutez : ",
        "Rscript data-raw/01_collectivites_reference.R"
      )
    }
    reference <- completer_numeros_departement(readRDS(chemin))
    reference$nom_normalise <- normaliser_texte(reference$nom)
    .collectivites_reference_cache <<- reference
  }
  .collectivites_reference_cache
}
