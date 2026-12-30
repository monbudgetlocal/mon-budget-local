# Rubrique « Comparer » du mode citoyen : données. Les indicateurs de toutes
# les collectivités d'un groupe (même strate, même département, même
# intercommunalité, ou une liste choisie), tirés des bases consolidées de
# l'OFGL (budgets principaux, définitions OFGL), pour situer la collectivité
# dans ce groupe.

#' Indicateurs comparés : montants par habitant et ratios (ANAFI)
#'
#' plus / moins : fin de la phrase « Marseille … que 78 % des communes … »
INDICATEURS_COMPARAISON <- data.frame(
  id = c("drf_hab", "personnel_hab", "impots_hab", "investissement_hab", "dette_hab",
         "taux_epargne", "capacite"),
  libelle = c("Dépenses de fonctionnement", "Frais de personnel", "Impôts et taxes",
              "Investissement", "Dette", "Taux d'épargne brute", "Capacité de désendettement"),
  question = c("Ce que coûte le fonctionnement courant, par habitant",
               "Les salaires et charges des agents, par habitant",
               "Les impôts et taxes perçus, par habitant",
               "Les équipements payés ou subventionnés, par habitant",
               "Ce qui reste à rembourser au 31 décembre, par habitant",
               "La part des recettes courantes mise de côté pour investir et rembourser",
               "Le nombre d'années d'épargne qu'il faudrait pour rembourser toute la dette"),
  unite = c("€/hab", "€/hab", "€/hab", "€/hab", "€/hab", "%", "ans"),
  plus = c("dépense plus par habitant", "consacre plus au personnel, par habitant,",
           "perçoit plus d'impôts et taxes par habitant", "investit plus par habitant",
           "est plus endettée par habitant", "épargne une plus grande part de ses recettes",
           "mettrait plus longtemps à rembourser sa dette"),
  moins = c("dépense moins par habitant", "consacre moins au personnel, par habitant,",
            "perçoit moins d'impôts et taxes par habitant", "investit moins par habitant",
            "est moins endettée par habitant", "épargne une plus petite part de ses recettes",
            "mettrait moins longtemps à rembourser sa dette"),
  stringsAsFactors = FALSE
)

# Agrégats OFGL nécessaires (identifiants de AGREGATS_STRATE)
AGREGATS_COMPARAISON <- c("rrf", "drf", "epargne_brute", "personnel", "impots_taxes",
                          "depenses_equipement", "subventions_equipement", "encours_dette")

# Champ du nom de la collectivité dans chaque jeu OFGL
CHAMP_NOM_OFGL <- c(communes = "com_name", gfp = "epci_name", departements = "dep_name", regions = "reg_name")

# Champs décrivant la collectivité (groupes possibles, précautions)
CHAMPS_PROFIL_OFGL <- list(
  communes = c("tranche_population", "dep_code", "dep_name", "epci_code", "epci_name", "outre_mer", "touristique"),
  gfp = c("nat_juridique", "gfp_tranche_population", "dep_code", "dep_name", "reg_code", "reg_name", "outre_mer"),
  departements = c("dep_tranche_population", "reg_code", "reg_name", "outre_mer"),
  regions = c("outre_mer", "reg_is_ctu")
)

# Strates de population des départements (OFGL, champ dep_tranche_population).
# Les régions n'en ont pas : ni l'OFGL ni la DGCL ne les découpent par taille.
TRANCHES_DEPARTEMENTS <- c(
  `0` = "de moins de 250 000 habitants", `1` = "de 250 000 à 500 000 habitants",
  `2` = "de 500 000 à 750 000 habitants", `3` = "de 750 000 à 1 000 000 habitants",
  `4` = "de 1 000 000 habitants et plus"
)

# Champ de la tranche de population, par famille (groupe « Même taille »
# des intercommunalités et des départements)
CHAMP_TRANCHE <- c(gfp = "gfp_tranche_population", departements = "dep_tranche_population")

# Collectivités territoriales uniques publiées avec les régions par l'OFGL
# (Corse, Guyane, Martinique) : elles exercent aussi les compétences d'un
# département. Mayotte, elle, n'est publiée qu'avec les départements.
SIREN_CTU <- c(Corse = "200076958", Guyane = "200052678", Martinique = "200055507")

#' Famille OFGL où chercher une collectivité pour la comparer
#'
#' Les collectivités uniques sont rangées en Région dans le référentiel mais
#' avec les départements pour les balances DGFiP (famille_dgfip) ; l'OFGL
#' publie la Corse, la Guyane et la Martinique avec les régions.
#' @param ligne ligne du référentiel
famille_comparaison <- function(ligne) {
  if (identical(ligne$strate[1], "Région")) "regions" else ligne$famille_dgfip[1]
}

# Famille de repli quand la collectivité est absente de la première (Mayotte)
FAMILLE_REPLI <- c(regions = "departements")

# Paris, Lyon, Marseille : arrondissements dotés d'états spéciaux ; Paris
# exerce aussi les compétences d'un département
SIREN_PLM <- c(Paris = "217500016", Lyon = "216901231", Marseille = "211300553")

#' Groupes de comparaison proposés pour une famille de collectivités
#'
#' Intercommunalités : la strate croise la nature juridique et la tranche de
#' population (comme les moyennes de strate des autres rubriques) ; on peut
#' aussi ne retenir que l'une des deux. La nature compte le plus : elle
#' détermine les compétences exercées (une communauté de communes n'a pas
#' celles d'une métropole).
#' @return liste nommée (id = strate, nature, taille, departement, interco,
#'   region) de libellés ; « Mon choix » s'y ajoute toujours. Les groupes
#'   sans objet pour une collectivité donnée sont écartés par
#'   groupes_disponibles()
groupes_comparaison <- function(famille) {
  switch(famille,
         communes = list(strate = "Même taille", departement = "Même département",
                         interco = "Même intercommunalité"),
         gfp = list(strate = "Même type et même taille", nature = "Même type", taille = "Même taille",
                    departement = "Même département", region = "Même région"),
         departements = list(strate = "Tous les départements", taille = "Même taille", region = "Même région"),
         regions = list(strate = "Toutes les régions", statut = "Hexagone ou outre-mer"),
         list())
}

#' Profil OFGL de la collectivité : exercices publiés et champs de groupe
#'
#' @return data.frame (une ligne par exercice : exercice, nom, champs de
#'   CHAMPS_PROFIL_OFGL), trié par exercice ; 0 ligne si absente de l'OFGL.
#'   Gardé en cache : il donne aussi la strate (series_strate_ofgl())
profil_comparaison <- function(siren, famille, dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def)) return(data.frame())
  champs <- unique(c("exer", CHAMP_NOM_OFGL[[famille]], CHAMPS_PROFIL_OFGL[[famille]]))
  fichier <- file.path(dossier_cache, sprintf("profil_v1_%s_%s.rds", famille, siren))
  if (absence_notee(fichier)) return(data.frame())
  lignes <- table_gardee(fichier, function() {
    x <- ods_csv(PORTAIL_OFGL, def$jeu, select = paste(champs, collapse = ","),
                 where = sprintf("siren='%s' and agregat='Epargne brute' and type_de_budget='Budget principal'", siren))
    if (nrow(x) == 0) noter_absence(fichier)
    x
  })
  if (nrow(lignes) == 0) return(data.frame())
  lignes$exercice <- as.integer(substr(lignes$exer, 1, 4))
  lignes$nom <- lignes[[CHAMP_NOM_OFGL[[famille]]]]
  lignes <- lignes[lignes$exercice %in% ANNEES_OFGL[[famille]], ]
  lignes[order(lignes$exercice), c("exercice", "nom", CHAMPS_PROFIL_OFGL[[famille]])]
}

#' Groupes proposés à une collectivité (ceux qui ont un sens pour elle)
#' @param profil ligne de profil_comparaison() pour l'exercice affiché
groupes_disponibles <- function(famille, profil) {
  g <- groupes_comparaison(famille)
  g <- g[vapply(names(g), function(t) !is.null(definir_groupe(t, famille, profil)), TRUE)]
  # Régions : le bouton nomme le groupe de la région affichée
  if ("statut" %in% names(g)) {
    g$statut <- if (identical(profil$outre_mer[1], "Oui")) "Régions d'outre-mer" else "Régions de l'hexagone"
  }
  g
}

#' Département et région principaux d'une intercommunalité
#'
#' L'OFGL liste tous les départements (et régions) où l'intercommunalité a
#' des communes (« 13,83,84 » pour Aix-Marseille-Provence) ; on retient
#' celui du référentiel (département de rattachement), sinon le premier.
#' @param profil data.frame de profil_comparaison()
#' @param ref référentiel des collectivités
completer_territoire <- function(profil, siren, ref) {
  if (nrow(profil) == 0) return(profil)
  ligne <- ref[ref$siren == siren, ]
  code_ref <- function(siren_cible) {
    cible <- ref[ref$siren %in% siren_cible, ]
    if (nrow(cible) == 0 || is.na(cible$code_insee[1])) return(NA_character_)
    if (cible$strate[1] == "Commune") code_departement_insee(cible$code_insee[1]) else cible$code_insee[1]
  }
  noms <- function(strate) {
    r <- ref[ref$strate == strate & !is.na(ref$code_insee), ]
    stats::setNames(r$nom, r$code_insee)
  }
  for (niveau in list(c("dep_code", "dep_name", "siren_dep", "Département"),
                      c("reg_code", "reg_name", "siren_reg", "Région"))) {
    if (!niveau[1] %in% names(profil)) next
    prefere <- if (nrow(ligne) > 0 && niveau[3] %in% names(ligne)) code_ref(ligne[[niveau[3]]][1]) else NA_character_
    libelles <- noms(niveau[4])
    for (i in seq_len(nrow(profil))) {
      codes <- strsplit(profil[[niveau[1]]][i] %||% "", ",", fixed = TRUE)[[1]]
      if (length(codes) <= 1) next
      code <- if (!is.na(prefere) && prefere %in% codes) prefere else codes[1]
      profil[[niveau[1]]][i] <- code
      profil[[niveau[2]]][i] <- if (!is.na(libelles[code])) libelles[[code]] else code
    }
  }
  profil
}

#' Définition d'un groupe : filtre OFGL, libellé (« des communes de … »)
#'
#' @param type "strate", "nature", "taille", "departement", "interco",
#'   "region" ou "choix"
#' @param profil ligne de profil_comparaison() pour l'exercice affiché
#' @param choix SIREN choisis (type "choix")
#' @return list(filtre = conditions ODSQL, cle = clé de cache, libelle,
#'   court = libellé court), ou NULL si le groupe n'a pas de sens
definir_groupe <- function(type, famille, profil, choix = character()) {
  nature <- c(communes = "communes", gfp = "intercommunalités", departements = "départements",
              regions = "régions")[[famille]]
  champ <- function(nom) {
    v <- profil[[nom]]
    if (is.null(v) || length(v) == 0 || is.na(v[1]) || !nzchar(v[1])) NA_character_ else v[1]
  }
  egal <- function(nom) sprintf("%s='%s'", nom, gsub("'", "\\\\'", champ(nom)))
  switch(type,
    strate = {
      def <- STRATES_OFGL[[famille]]
      valeurs <- vapply(def$champs, champ, "")
      if (anyNA(valeurs)) return(NULL)
      # Métropole de Lyon, Métropole du Grand Paris : seules de leur nature,
      # le croisement se réduit à la taille (groupe « taille »)
      if (famille == "gfp" && !valeurs[["nat_juridique"]] %in% names(NATURES_GFP)) return(NULL)
      strate <- strate_depuis_valeurs(famille, valeurs)
      list(filtre = if (length(strate$valeurs) > 0) sprintf("%s='%s'", names(strate$valeurs), strate$valeurs),
           cle = paste(c("strate", strate$valeurs), collapse = "_"),
           libelle = strate$libelle, court = sub("^des ", "", strate$libelle))
    },
    nature = {
      code <- champ("nat_juridique")
      if (famille != "gfp" || !code %in% names(NATURES_GFP)) return(NULL)
      list(filtre = egal("nat_juridique"), cle = paste0("nature_", code),
           libelle = paste("des", NATURES_GFP[[code]]), court = paste(NATURES_GFP[[code]], "de toutes tailles"))
    },
    taille = {
      champ_tranche <- CHAMP_TRANCHE[famille]
      if (is.na(champ_tranche)) return(NULL)
      tranche <- champ(champ_tranche)
      tranches <- if (famille == "gfp") TRANCHES_GFP else TRANCHES_DEPARTEMENTS
      if (is.na(tranche) || !tranche %in% names(tranches)) return(NULL)
      libelle <- paste("des", nature, tranches[[tranche]])
      if (famille == "gfp") libelle <- paste(libelle, "(tous types)")
      list(filtre = egal(champ_tranche), cle = paste0("taille_", tranche),
           libelle = libelle, court = sub("^des ", "", libelle))
    },
    departement = {
      if (is.na(champ("dep_code"))) return(NULL)
      # Intercommunalités : celles qui ont au moins une commune dans le département
      lieu <- if (famille == "gfp") "présentes dans le même département" else "du même département"
      list(filtre = egal("dep_code"), cle = paste0("dep_", champ("dep_code")),
           libelle = sprintf("des %s %s (%s)", nature, lieu, champ("dep_name")),
           court = sprintf("%s %s (%s)", nature, sub("le même", "le", lieu), champ("dep_name")))
    },
    interco = {
      if (is.na(champ("epci_code"))) return(NULL)
      list(filtre = egal("epci_code"), cle = paste0("epci_", champ("epci_code")),
           libelle = sprintf("des communes de la même intercommunalité (%s)", champ("epci_name")),
           court = sprintf("communes membres de : %s", champ("epci_name")))
    },
    region = {
      if (is.na(champ("reg_code"))) return(NULL)
      list(filtre = egal("reg_code"), cle = paste0("reg_", champ("reg_code")),
           libelle = sprintf("des %s de la même région (%s)", nature, champ("reg_name")),
           court = sprintf("%s de la région (%s)", nature, champ("reg_name")))
    },
    statut = {
      # Régions : l'hexagone (Corse comprise) d'un côté, l'outre-mer de
      # l'autre (champ OFGL outre_mer)
      if (famille != "regions" || is.na(champ("outre_mer"))) return(NULL)
      if (champ("outre_mer") == "Non") {
        list(filtre = "outre_mer='Non'", cle = "statut_hexagone",
             libelle = "des régions de l'hexagone (dont la Corse)", court = "régions de l'hexagone (dont la Corse)")
      } else {
        list(filtre = "outre_mer='Oui'", cle = "statut_outremer",
             libelle = "des régions d'outre-mer", court = "régions d'outre-mer")
      }
    },
    choix = {
      if (length(choix) == 0) return(NULL)
      list(filtre = sprintf("siren in (%s)", paste(sprintf("'%s'", choix), collapse = ",")),
           cle = NULL, libelle = sprintf("des %s choisies", nature), court = sprintf("%s choisies", nature))
    },
    NULL)
}

#' Montants des collectivités d'un groupe, pour un exercice (une ligne par
#' collectivité : siren, nom, population, agrégats de AGREGATS_COMPARAISON)
#'
#' Mis en cache par groupe et par exercice (sauf liste choisie) : la
#' première requête d'une strate de petites communes dure une quinzaine de
#' secondes (des milliers de collectivités).
#' @param groupe résultat de definir_groupe()
donnees_groupe_comparaison <- function(famille, groupe, exercice,
                                       dossier_cache = file.path("cache", "ofgl")) {
  fichier <- if (!is.null(groupe$cle)) {
    file.path(dossier_cache, sprintf("comparaison_v1_%s_%d_%s.rds", famille, exercice,
                                     gsub("[^A-Za-z0-9_]", "", groupe$cle)))
  }
  if (!is.null(fichier) && file.exists(fichier)) return(readRDS(fichier))
  def <- STRATES_OFGL[[famille]]
  agregats <- AGREGATS_STRATE[AGREGATS_COMPARAISON]
  where <- paste(c(ofgl_filtre_exercice(exercice), groupe$filtre,
                   sprintf("agregat in (%s)", paste(sprintf("\"%s\"", agregats), collapse = ","))),
                 collapse = " and ")
  lignes <- ods_csv_reessai(PORTAIL_OFGL, def$jeu, where = where,
                    select = sprintf("siren,%s as nom,agregat,montant,ptot", CHAMP_NOM_OFGL[[famille]]))
  res <- montants_par_collectivite(lignes)
  if (!is.null(fichier) && nrow(res) > 0) {
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    saveRDS(res, fichier)
  }
  res
}

#' ods_csv() avec une seconde tentative : le portail OFGL refuse parfois
#' une requête quand plusieurs rubriques l'interrogent en même temps
#' @keywords internal
ods_csv_reessai <- function(...) {
  tryCatch(ods_csv(...), error = function(e) {
    Sys.sleep(1)
    ods_csv(...)
  })
}

#' Passage au format large : une ligne par collectivité (et par exercice
#' si la colonne exercice est présente)
#' @keywords internal
montants_par_collectivite <- function(lignes) {
  ids <- AGREGATS_COMPARAISON
  if (is.null(lignes) || nrow(lignes) == 0) {
    return(as.data.frame(c(list(siren = character(), nom = character(), population = numeric()),
                           stats::setNames(rep(list(numeric()), length(ids)), ids))))
  }
  lignes$indicateur <- ids[match(lignes$agregat, AGREGATS_STRATE[ids])]
  lignes <- lignes[!is.na(lignes$indicateur), ]
  avec_exercice <- "exercice" %in% names(lignes)
  lignes$cle <- if (avec_exercice) paste(lignes$siren, lignes$exercice) else lignes$siren
  cles <- unique(lignes$cle)
  premiere <- lignes[match(cles, lignes$cle), ]
  res <- data.frame(siren = premiere$siren, nom = premiere$nom,
                    population = suppressWarnings(as.numeric(premiere$ptot)), stringsAsFactors = FALSE)
  if (avec_exercice) res$exercice <- premiere$exercice
  for (id in ids) {
    x <- lignes[lignes$indicateur == id, ]
    # Plusieurs budgets principaux (rare) : on somme
    s <- tapply(suppressWarnings(as.numeric(x$montant)), x$cle, sum)
    res[[id]] <- as.numeric(s[cles])
  }
  res
}

#' Indicateurs comparés (INDICATEURS_COMPARAISON) à partir des montants
#'
#' Montant absent = 0 (l'OFGL n'écrit pas les agrégats nuls). Capacité de
#' désendettement non calculable quand l'épargne brute est nulle ou
#' négative (NA).
indicateurs_comparaison <- function(montants) {
  m <- montants
  z <- function(x) ifelse(is.na(x), 0, x)
  pop <- ifelse(!is.na(m$population) & m$population > 0, m$population, NA_real_)
  res <- m[, intersect(c("siren", "nom", "population", "exercice"), names(m)), drop = FALSE]
  res$drf_hab <- z(m$drf) / pop
  res$personnel_hab <- z(m$personnel) / pop
  res$impots_hab <- z(m$impots_taxes) / pop
  res$investissement_hab <- (z(m$depenses_equipement) + z(m$subventions_equipement)) / pop
  res$dette_hab <- z(m$encours_dette) / pop
  res$taux_epargne <- ifelse(z(m$rrf) > 0, 100 * z(m$epargne_brute) / m$rrf, NA_real_)
  res$capacite <- ifelse(z(m$epargne_brute) > 0, z(m$encours_dette) / m$epargne_brute, NA_real_)
  res
}

#' Position d'une valeur dans la distribution du groupe
#'
#' @param valeurs valeurs des autres collectivités du groupe
#' @param x valeur de la collectivité
#' @return list(n, q1, mediane, q3, bas, haut (5e et 95e centiles), centile
#'   = part des autres collectivités en dessous, en %, ex aequo comptés pour
#'   moitié)
position_dans_groupe <- function(valeurs, x) {
  valeurs <- valeurs[is.finite(valeurs)]
  n <- length(valeurs)
  if (n == 0) return(list(n = 0))
  q <- stats::quantile(valeurs, c(0.05, 0.25, 0.5, 0.75, 0.95), names = FALSE, type = 7)
  centile <- if (is.finite(x)) 100 * (sum(valeurs < x) + 0.5 * sum(valeurs == x)) / n else NA_real_
  list(n = n, bas = q[1], q1 = q[2], mediane = q[3], q3 = q[4], haut = q[5], centile = centile,
       min = min(valeurs), max = max(valeurs))
}

#' Séries annuelles (tous exercices OFGL) de quelques collectivités
#'
#' Montants gardés en cache par collectivité ; les absentes sont demandées en
#' une requête. Une copie de plus de 30 jours est redemandée ; elle sert
#' encore si le portail ne répond pas.
#' @return data.frame : siren, nom, population, exercice, indicateurs
series_comparaison <- function(sirens, famille, dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def) || length(sirens) == 0) return(data.frame())
  agregats <- AGREGATS_STRATE[AGREGATS_COMPARAISON]
  sirens <- unique(sirens)
  fichiers <- file.path(dossier_cache, sprintf("series_v1_%s_%s.rds", famille, sirens))
  age <- as.numeric(difftime(Sys.time(), file.mtime(fichiers), units = "days"))
  a_charger <- is.na(age) | age >= 30
  if (any(a_charger)) {
    recues <- tryCatch(ods_csv(PORTAIL_OFGL, def$jeu, where = paste(
      sprintf("siren in (%s)", paste(sprintf("'%s'", sirens[a_charger]), collapse = ",")),
      "and type_de_budget='Budget principal'",
      sprintf("and agregat in (%s)", paste(sprintf("\"%s\"", agregats), collapse = ","))
    ), select = sprintf("siren,exer,%s as nom,agregat,montant,ptot", CHAMP_NOM_OFGL[[famille]])),
    error = function(e) if (anyNA(age)) stop(e) else NULL)
    dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
    for (i in which(a_charger)) {
      x <- recues[recues$siren == sirens[i], ]
      if (!is.null(x) && nrow(x) > 0) saveRDS(x, fichiers[i])
    }
  }
  lignes <- do.call(rbind, lapply(fichiers[file.exists(fichiers)], readRDS))
  if (is.null(lignes)) return(data.frame())
  lignes$exercice <- as.integer(substr(lignes$exer, 1, 4))
  lignes <- lignes[lignes$exercice %in% ANNEES_OFGL[[famille]], ]
  res <- indicateurs_comparaison(montants_par_collectivite(lignes))
  res[order(res$siren, res$exercice), ]
}

#' Collectivités de taille la plus proche dans le groupe (face-à-face par
#' défaut)
#' @keywords internal
voisins_population <- function(groupe_ind, siren, population, n = 3) {
  autres <- groupe_ind[groupe_ind$siren != siren & !is.na(groupe_ind$population), ]
  if (nrow(autres) == 0 || is.na(population)) return(character())
  ecart <- abs(log(autres$population) - log(population))
  utils::head(autres$siren[order(ecart)], n)
}

#' Précautions de lecture, selon la collectivité et le groupe
#'
#' @param profil ligne de profil_comparaison() de l'exercice affiché
#' @param groupe_ind indicateurs du groupe (avec population)
#' @return vecteur de textes
precautions_comparaison <- function(famille, siren, profil, type, groupe_ind) {
  p <- character()
  oui <- function(champ) identical(profil[[champ]][1], "Oui")
  if (famille == "communes") {
    p <- c(p, paste("Les compétences exercées par la commune dépendent de ce qu'elle a confié à son",
                    "intercommunalité. Une commune très intégrée (métropole, communauté urbaine) porte",
                    "moins de dépenses à son budget, sans être pour autant plus économe."))
  }
  if (famille == "gfp") {
    p <- c(p, paste("Les intercommunalités n'exercent pas toutes les mêmes compétences. Les écarts reflètent",
                    "donc souvent un périmètre d'action différent plutôt qu'une gestion différente."))
  }
  nat <- profil[["nat_juridique"]][1]
  ctu <- names(SIREN_CTU)[SIREN_CTU %in% c(siren, groupe_ind$siren)]
  if (famille == "regions" && length(ctu) > 0) {
    noms <- paste0("la ", ctu)
    sujet <- if (length(noms) == 1) noms else paste(paste(noms[-length(noms)], collapse = ", "), "et", noms[length(noms)])
    sujet <- paste0(toupper(substr(sujet, 1, 1)), substring(sujet, 2))
    p <- c(p, if (length(ctu) == 1) {
      paste(sujet, "est une collectivité unique, qui exerce aussi les compétences d'un département",
            "(action sociale, collèges, routes), ce qui gonfle ses montants par habitant.")
    } else {
      paste(sujet, "sont des collectivités uniques, qui exercent aussi les compétences d'un département",
            "(action sociale, collèges, routes), ce qui gonfle leurs montants par habitant.")
    })
  }
  if (identical(nat, "EPT")) {
    p <- c(p, paste("Les établissements publics territoriaux du Grand Paris sont financés en grande partie",
                    "par leurs communes membres et par la Métropole du Grand Paris. Leurs recettes ne se lisent",
                    "pas comme celles d'une autre intercommunalité."))
  }
  if (identical(nat, "MET69")) {
    p <- c(p, paste("La Métropole de Lyon exerce aussi les compétences d'un département (action sociale,",
                    "collèges, routes). Aucune autre intercommunalité ne lui est vraiment comparable."))
  }
  if (identical(nat, "MET75")) {
    p <- c(p, paste("La Métropole du Grand Paris reverse l'essentiel de ses recettes à ses communes,",
                    "et ses montants par habitant sont sans équivalent ailleurs."))
  }
  if (siren %in% SIREN_PLM || (famille == "communes" && any(groupe_ind$siren %in% SIREN_PLM))) {
    p <- c(p, paste("Paris, Lyon et Marseille ont des arrondissements dotés de budgets propres ;",
                    "Paris exerce en outre les compétences d'un département. Ses montants par habitant",
                    "ne sont pas comparables à ceux d'une autre commune."))
  }
  if (oui("outre_mer")) {
    p <- c(p, paste("Les collectivités d'outre-mer ont des ressources propres (octroi de mer) et des coûts",
                    "plus élevés, ce qui invite à nuancer la comparaison avec la métropole."))
  }
  if (oui("touristique")) {
    p <- c(p, paste("Cette commune touristique accueille une population de passage bien plus nombreuse",
                    "que ses habitants, ce qui gonfle ses montants par habitant."))
  }
  pops <- groupe_ind$population[is.finite(groupe_ind$population) & groupe_ind$population > 0]
  if (type != "strate" && length(pops) > 1 && max(pops) / min(pops) > 20) {
    p <- c(p, sprintf(paste("Ce groupe mêle des collectivités de %s à %s habitants, dont les besoins",
                            "et les charges diffèrent."),
                      format_nombre(min(pops)), format_nombre(max(pops))))
  }
   if (nrow(groupe_ind) > 0 && nrow(groupe_ind) < 6 && type != "choix") {
    p <- c(p, sprintf(paste("Le groupe ne compte que %d collectivités. Un seul cas particulier suffit à",
                            "déplacer la médiane. Un groupe plus large offre un repère plus sûr."),
                      nrow(groupe_ind)))
  }
  p
}
