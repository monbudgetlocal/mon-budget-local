# Rubrique Intercommunalité : qui exerce quoi (compétences BANATIC rangées
# par domaine, data-raw/banatic_domaines.csv) et intégration de
# l'intercommunalité (flux financiers avec les communes, part des dépenses du
# bloc communal qu'elle porte), d'après les balances DGFiP.

#' Thématiques de la rubrique : domaines du bloc communal regroupés, avec
#' leur pictogramme (R/icones.R)
THEMES_BLOC <- list(
  list(id = "environnement", titre = "Eau, déchets et environnement", icone = "droplet",
       domaines = c("Eau et assainissement", "Déchets",
                    "Gestion des milieux aquatiques et prévention des inondations (GEMAPI)",
                    "Énergie et climat", "Nature, littoral et cadre de vie")),
  list(id = "deplacements", titre = "Déplacements et voirie", icone = "bus",
       domaines = c("Mobilité et transports", "Voirie, stationnement, éclairage")),
  list(id = "amenagement", titre = "Aménagement, habitat et économie", icone = "building",
       domaines = c("Urbanisme et aménagement", "Habitat et gens du voyage", "Économie, commerce et tourisme",
                    "Politique de la ville")),
  list(id = "population", titre = "Services à la population", icone = "hand-heart",
       domaines = c("Écoles et périscolaire", "Petite enfance", "Action sociale et santé", "Culture, sport et loisirs")),
  list(id = "proximite", titre = "Sécurité et services de proximité", icone = "shield",
       domaines = c("Secours et sécurité", "Cimetières et funéraire", "Numérique et services aux habitants"))
)

#' Domaines du bloc communal, dans l'ordre d'affichage (celui des thématiques)
DOMAINES_BLOC <- unlist(lapply(THEMES_BLOC, `[[`, "domaines"), use.names = FALSE)

#' Domaine des compétences des départements et régions (syndicats mixtes)
DOMAINE_HORS_BLOC <- "Hors bloc communal (département, région)"

#' Groupements qui exercent des compétences pour une commune ou un EPCI
#'
#' Commune : groupements dont elle est membre (son EPCI, ses syndicats, son
#' établissement public territorial) et syndicats auxquels son EPCI adhère
#' (« via l'intercommunalité »). EPCI : lui-même et les syndicats auxquels
#' il adhère.
#' @return data.frame(siren, nom, nature, libelle, lien, a_la_carte) ;
#'   lien = "epci", "syndicat" ou "via_epci" (commune) ; "epci" ou
#'   "syndicat" (EPCI)
#' @keywords internal
acteurs_competences <- function(siren, strate, donnees = banatic_donnees()) {
  g <- donnees$groupements
  a <- donnees$adhesions
  membres_de <- function(s) unique(a$groupement[a$membre %in% s])
  if (identical(strate, "Commune")) {
    directs <- membres_de(siren)
    epci <- directs[directs %in% g$siren[g$nature %in% NATURES_FP]]
    via <- setdiff(membres_de(epci), directs)
    sirens <- c(directs, via)
    lien <- ifelse(sirens %in% epci, "epci", ifelse(sirens %in% via, "via_epci", "syndicat"))
  } else {
    via <- membres_de(siren)
    sirens <- c(siren, via)
    lien <- c("epci", rep("syndicat", length(via)))
  }
  x <- g[match(sirens, g$siren), c("siren", "nom", "nature")]
  x$libelle <- libelle_nature(x$nature)
  x$lien <- lien
  x$a_la_carte <- isTRUE_vec(g$a_la_carte[match(sirens, g$siren)])
  x <- x[!is.na(x$siren), , drop = FALSE]
  rownames(x) <- NULL
  x
}

isTRUE_vec <- function(x) !is.na(x) & x

#' Qui exerce quoi, domaine par domaine
#'
#' @param siren,strate collectivité ("Commune" ou "Intercommunalité")
#' @return list(domaines, acteurs) :
#'   - domaines : data.frame(domaine, nb_competences) des domaines du bloc
#'     communal, dans l'ordre de DOMAINES_BLOC ;
#'   - acteurs : data.frame(domaine, siren, nom, libelle, lien, a_la_carte,
#'     competences) ; competences = libellés séparés par « ; ». Un domaine
#'     absent de acteurs reste à la commune (ou aux communes, pour un EPCI).
#'   Les compétences « hors bloc » (syndicats mixtes avec un département ou
#'   une région) ne sont pas reprises.
qui_fait_quoi <- function(siren, strate, donnees = banatic_donnees()) {
  dom <- donnees$domaines
  domaines <- data.frame(domaine = DOMAINES_BLOC,
                         nb_competences = as.integer(table(factor(dom$domaine, DOMAINES_BLOC))))
  act <- acteurs_competences(siren, strate, donnees)
  comp <- donnees$competences[donnees$competences$groupement %in% act$siren, ]
  comp$domaine <- dom$domaine[match(comp$competence, dom$competence)]
  comp <- comp[comp$domaine %in% DOMAINES_BLOC, ]
  vide <- data.frame(domaine = character(), siren = character(), nom = character(), libelle = character(),
                     lien = character(), a_la_carte = logical(), competences = character())
  if (nrow(comp) == 0) return(list(domaines = domaines, acteurs = vide))
  # Ordre officiel des compétences dans le domaine
  comp <- comp[order(match(comp$competence, dom$competence)), ]
  cle <- paste(comp$domaine, comp$groupement, sep = "\r")
  liste <- tapply(comp$competence, factor(cle, unique(cle)), function(x) paste(x, collapse = " ; "))
  parties <- do.call(rbind, strsplit(names(liste), "\r", fixed = TRUE))
  acteurs <- data.frame(domaine = parties[, 1], siren = parties[, 2], competences = as.character(liste),
                        stringsAsFactors = FALSE)
  i <- match(acteurs$siren, act$siren)
  acteurs <- cbind(acteurs[, c("domaine", "siren")], act[i, c("nom", "libelle", "lien", "a_la_carte")],
                   competences = acteurs$competences)
  # L'EPCI d'abord, puis les syndicats directs, puis ceux de l'EPCI
  ordre_lien <- c(epci = 1, syndicat = 2, via_epci = 3)
  acteurs <- acteurs[order(match(acteurs$domaine, DOMAINES_BLOC), ordre_lien[acteurs$lien], acteurs$nom), ]
  rownames(acteurs) <- NULL
  list(domaines = domaines, acteurs = acteurs)
}

#' Gestionnaires possibles d'une compétence, du plus intégré au moins
#' intégré : intercommunalité, intercommunalité et syndicat, syndicat,
#' syndicat dont l'intervention pour la commune n'est pas certaine, commune
GESTIONS <- c("epci", "mixte", "mixte_incertain", "syndicat", "incertain", "commune")

#' Qui gère chaque compétence du bloc communal
#'
#' BANATIC ne recense que les groupements et les compétences qu'ils
#' déclarent : une compétence qu'aucun groupement de la collectivité ne
#' déclare est réputée restée à la commune (clause générale de compétence),
#' ou n'est pas exercée sur le territoire.
#'
#' Transfert incertain : syndicat à la carte (chaque membre choisit ses
#' compétences, l'export ne dit pas lesquelles) ou, pour une commune,
#' syndicat auquel son intercommunalité adhère (peut-être pour d'autres
#' communes seulement).
#' @return data.frame(domaine, competence, libelle_court, gestion, detail),
#'   une ligne par compétence des domaines du bloc communal ; gestion parmi
#'   GESTIONS ; detail = gestionnaires nommés, séparés par « ; »
gestion_competences <- function(siren, strate, donnees = banatic_donnees()) {
  dom <- donnees$domaines
  dom <- dom[dom$domaine %in% DOMAINES_BLOC, ]
  dom <- dom[order(match(dom$domaine, DOMAINES_BLOC)), ]
  if (is.null(dom$libelle_court)) dom$libelle_court <- dom$competence
  act <- acteurs_competences(siren, strate, donnees)
  act$incertain <- act$lien == "via_epci" | act$a_la_carte
  comp <- donnees$competences[donnees$competences$groupement %in% act$siren, ]
  res <- lapply(seq_len(nrow(dom)), function(i) {
    g <- act[act$siren %in% comp$groupement[comp$competence == dom$competence[i]], , drop = FALSE]
    epci <- any(g$lien == "epci")
    synd <- g[g$lien != "epci", , drop = FALSE]
    certain <- any(!synd$incertain)
    gestion <- if (epci && nrow(synd) > 0) { if (certain) "mixte" else "mixte_incertain" }
               else if (epci) "epci" else if (certain) "syndicat" else if (nrow(synd) > 0) "incertain" else "commune"
    g <- g[order(g$lien != "epci", g$incertain, g$nom), , drop = FALSE]
    precision <- ifelse(g$lien == "via_epci", " (adhésion de l'intercommunalité)",
                        ifelse(g$a_la_carte, " (syndicat à la carte)", ""))
    data.frame(domaine = dom$domaine[i], competence = dom$competence[i], libelle_court = dom$libelle_court[i],
               gestion = gestion, detail = paste0(g$nom, precision, collapse = " ; "), stringsAsFactors = FALSE)
  })
  do.call(rbind, res)
}

#' Domaines exercés hors de la commune (par son EPCI ou un syndicat dont
#' elle est membre en direct), pour la comparaison entre communes
#' @return vecteur de domaines (DOMAINES_BLOC)
#' @keywords internal
domaines_transferes <- function(siren, donnees = banatic_donnees()) {
  q <- qui_fait_quoi(siren, "Commune", donnees)
  intersect(DOMAINES_BLOC, unique(q$acteurs$domaine[q$acteurs$lien != "via_epci"]))
}

#' Domaines où des communes comparées n'ont pas fait les mêmes choix
#'
#' @param sirens communes comparées, la collectivité sélectionnée d'abord
#' @return data.frame(domaine, avec, sans) : avec = SIREN des communes qui
#'   ont confié le domaine (au moins en partie) à leur EPCI ou à un syndicat,
#'   sans = celles qui l'exercent seules ; seulement les domaines où la
#'   première commune diffère d'au moins une autre
ecarts_competences <- function(sirens, donnees = banatic_donnees()) {
  vide <- data.frame(domaine = character(), avec = I(list()), sans = I(list()))
  if (is.null(donnees) || is.null(donnees$competences) || length(sirens) < 2) return(vide)
  tr <- lapply(sirens, domaines_transferes, donnees = donnees)
  lignes <- lapply(DOMAINES_BLOC, function(d) {
    oui <- vapply(tr, function(x) d %in% x, TRUE)
    if (all(oui == oui[1])) return(NULL)
    data.frame(domaine = d, avec = I(list(sirens[oui])), sans = I(list(sirens[!oui])))
  })
  x <- do.call(rbind, lignes)
  if (is.null(x)) vide else x
}

# ---- Flux financiers entre une intercommunalité et ses communes ----

#' Comptes des flux entre l'EPCI et ses communes membres (M57 ; mêmes
#' numéros en M14 depuis 2016), vus de chaque côté. sens = "credit"
#' (recette) ou "debit" (dépense) ; vers = qui reçoit l'argent.
FLUX_INTERCO <- data.frame(
  poste = c("ac", "ac_negative", "dsc", "fonds_concours", "fonds_concours_inverse", "services", "services_inverse"),
  libelle = c("Attribution de compensation", "Attribution de compensation négative",
              "Dotation de solidarité communautaire", "Fonds de concours", "Fonds de concours",
              "Services mis en commun", "Services mis en commun"),
  vers = c("commune", "epci", "commune", "commune", "epci", "epci", "commune"),
  section = c("fonctionnement", "fonctionnement", "fonctionnement", "investissement", "investissement",
              "fonctionnement", "fonctionnement"),
  # Côté commune
  commune_comptes = c("73211", "739211", "73212", "13151 13251", "204151", "62876", "70846 70876"),
  commune_sens = c("credit", "debit", "credit", "credit", "debit", "debit", "credit"),
  # Côté EPCI
  epci_comptes = c("739211", "73211", "739212", "204141", "13141 13241", "70845 70875", "62875"),
  epci_sens = c("debit", "credit", "debit", "debit", "credit", "credit", "debit"),
  stringsAsFactors = FALSE
)

#' Somme des montants réels d'une balance agrégée sur des préfixes de comptes
#' @param bruts data.frame(compte, debit, credit) (montants_echantillon_bruts)
#' @keywords internal
somme_comptes <- function(bruts, prefixes, sens) {
  if (is.null(bruts) || nrow(bruts) == 0) return(0)
  p <- strsplit(prefixes, " ", fixed = TRUE)[[1]]
  garde <- Reduce(`|`, lapply(p, function(x) startsWith(bruts$compte, x)))
  sum(bruts[[sens]][garde])
}

#' Flux d'une collectivité avec son intercommunalité (ou d'un EPCI avec ses
#' communes), lus dans ses propres comptes
#' @param bruts balance agrégée (fonctionnement et investissement réunis)
#' @param cote "commune" ou "epci"
#' @return data.frame(poste, libelle, vers, montant)
flux_interco <- function(bruts, cote = c("commune", "epci")) {
  cote <- match.arg(cote)
  f <- FLUX_INTERCO
  montant <- mapply(function(comptes, sens) somme_comptes(bruts, comptes, sens),
                    f[[paste0(cote, "_comptes")]], f[[paste0(cote, "_sens")]], USE.NAMES = FALSE)
  data.frame(poste = f$poste, libelle = f$libelle, vers = f$vers, montant = montant)
}

#' Dépenses réelles de fonctionnement (débits 6 − crédits 6) et
#' d'équipement, tous budgets, hors flux avec l'autre côté du bloc et hors
#' subventions aux budgets annexes (pour additionner communes et EPCI sans
#' double compte)
#' @param cote "commune" ou "epci"
#' @return c(fonctionnement, equipement)
#' @keywords internal
depenses_hors_flux <- function(bruts, cote) {
  if (is.null(bruts) || nrow(bruts) == 0) return(c(fonctionnement = NA_real_, equipement = NA_real_))
  f6 <- startsWith(bruts$compte, "6")
  # Subventions du budget principal à ses budgets annexes : dépensées une
  # seconde fois par le budget annexe
  interne <- startsWith(bruts$compte, "657363") | startsWith(bruts$compte, "657364")
  drf <- sum(bruts$debit[f6 & !interne]) - sum(bruts$credit[f6 & !interne])
  flux <- flux_interco(bruts, cote)
  # Ce que la collectivité verse à l'autre côté du bloc et qu'elle compte
  # en dépense (classe 6 : services remboursés), dépensé une seconde fois par
  # celui qui le reçoit. Les attributions de compensation et la dotation de
  # solidarité versées (739211, 739212) sont des atténuations de produits
  # (classe 7) : elles ne figurent pas dans les dépenses.
  verses <- flux$vers != cote
  en_charge <- startsWith(FLUX_INTERCO[[paste0(cote, "_comptes")]], "6")
  drf <- drf - sum(flux$montant[verses & FLUX_INTERCO$section == "fonctionnement" & en_charge])
  inv <- substr(bruts$compte, 1, 1) %in% c("1", "2", "4")
  eq <- if (any(inv)) {
    b <- bruts[inv, ]
    sum(b$debit * signe_investissement(b$compte, "debit", "equipement") +
          b$credit * signe_investissement(b$compte, "credit", "equipement"))
  } else 0
  eq <- eq - sum(flux$montant[verses & FLUX_INTERCO$section == "investissement"])
  c(fonctionnement = drf, equipement = eq)
}

#' Intégration d'une intercommunalité : flux avec ses communes et part des
#' dépenses du bloc communal qu'elle porte, pour un exercice
#'
#' @param epci SIREN de l'EPCI ; communes SIREN des communes membres
#' @param famille_epci famille DGFiP de l'EPCI ("gfp")
#' @param charger montants_echantillon_bruts (remplaçable en test)
#' @return NULL si l'EPCI n'a pas de comptes cet exercice ; sinon une liste :
#'   exercice, flux (flux_interco côté EPCI), part (c(fonctionnement,
#'   equipement), en %), depenses (data.frame acteur × fonctionnement,
#'   equipement), nb_communes_comptes, flux_communes (flux_interco côté
#'   commune, par SIREN, colonnes siren + postes)
integration_interco <- function(epci, communes, exercice, famille_epci = "gfp",
                                charger = montants_echantillon_bruts) {
  lire <- function(sirens, famille) {
    rbind(charger(sirens, famille, exercice, budgets = "tous"),
          charger(sirens, famille, exercice, section = "investissement", budgets = "tous"))
  }
  be <- lire(epci, famille_epci)
  if (is.null(be) || nrow(be) == 0) return(NULL)
  bc <- if (length(communes) > 0) lire(communes, "communes") else NULL
  dep_epci <- depenses_hors_flux(be, "epci")
  par_commune <- if (!is.null(bc) && nrow(bc) > 0) split(bc, bc$siren) else list()
  dep_communes <- vapply(par_commune, function(b) depenses_hors_flux(b, "commune"), numeric(2))
  dep_com <- if (length(par_commune) > 0) rowSums(dep_communes) else c(fonctionnement = NA, equipement = NA)
  part <- 100 * dep_epci / (dep_epci + dep_com)
  flux_communes <- do.call(rbind, lapply(names(par_commune), function(s) {
    f <- flux_interco(par_commune[[s]], "commune")
    data.frame(siren = s, poste = f$poste, montant = f$montant)
  }))
  list(exercice = exercice, flux = flux_interco(be, "epci"), part = part,
       depenses = data.frame(acteur = c("epci", "communes"),
                             fonctionnement = c(dep_epci[["fonctionnement"]], dep_com[["fonctionnement"]]),
                             equipement = c(dep_epci[["equipement"]], dep_com[["equipement"]])),
       nb_communes = length(communes), nb_communes_comptes = length(par_commune),
       flux_communes = flux_communes)
}

#' integration_interco(), avec cache disque du résultat
#'
#' Le calcul lit les comptes de toutes les communes membres (jusqu'à
#' plusieurs centaines) : seul le résultat est gardé. Il est refait si la
#' liste des communes change ; il n'est pas gardé si un portail n'a pas
#' répondu, car des communes pourraient manquer.
#' @inheritParams integration_interco
integration_interco_gardee <- function(epci, communes, exercice, famille_epci = "gfp",
                                       charger = montants_echantillon_bruts,
                                       dossier_cache = file.path("cache", "interco")) {
  communes <- sort(communes)
  fichier <- file.path(dossier_cache, sprintf("%s_%d.rds", epci, exercice))
  if (file.exists(fichier)) {
    garde <- readRDS(fichier)
    if (identical(garde$communes, communes)) return(garde$resultat)
  }
  panne <- .etat_sources$panne
  res <- integration_interco(epci, communes, exercice, famille_epci, charger = charger)
  if (!is.null(res) && identical(.etat_sources$panne, panne)) {
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(communes = communes, resultat = res), fichier)
  }
  res
}

#' Solde des flux d'une commune avec son EPCI : positif si elle reçoit plus
#' qu'elle ne verse
#' @param flux data.frame(poste, montant) côté commune
#' @keywords internal
solde_flux_commune <- function(flux) {
  vers <- FLUX_INTERCO$vers[match(flux$poste, FLUX_INTERCO$poste)]
  sum(flux$montant[vers == "commune"]) - sum(flux$montant[vers == "epci"])
}
