# Données de la rubrique « Impôts locaux » du mode citoyen.
#
# Deux sources, toutes deux publiées par l'OFGL (data.ofgl.fr) :
#  - les agrégats financiers (comptes, budget principal) : impôts locaux,
#    dont fiscalité reversée, et autres impôts et taxes, avec la population
#    de chaque exercice ;
#  - la « base fiscale simplifiée » (base-fiscale-simplifiee), tirée du
#    fichier REI de la DGFiP, 2012-2025 : bases, taux et produits des taxes
#    foncières (TFPB, TFPNB), de la TEOM et de la CFE, par commune et par
#    collectivité destinataire.
#
# Vérification (Marseille 2025) : l'agrégat OFGL « Impôts locaux »
# (960,6 M€) contient la fiscalité reversée (comptes 732 : 194 M€) ; le
# compte 73111 (764,4 M€) correspond aux lignes REI de la commune (taxe
# foncière, coefficient correcteur, taxe d'habitation sur les résidences
# secondaires et sa majoration : 762,5 M€), à 0,25 % près. Le REI recense
# les impôts mis en recouvrement, les comptes ce qui est encaissé dans l'année.

JEU_REI_OFGL <- "base-fiscale-simplifiee"

# Agrégats OFGL de la rubrique (chemin OFGL : Impôts et taxes > Impôts
# locaux > Fiscalité reversée ; Impôts et taxes > Autres impôts et taxes)
AGREGATS_FISCALITE <- c(
  impots_locaux = "Impôts locaux",
  fiscalite_reversee = "Fiscalité reversée",
  autres_impots = "Autres impôts et taxes",
  rrf = "Recettes de fonctionnement"
)

# Revalorisation forfaitaire annuelle des valeurs locatives des logements et
# des terrains (article 1518 bis du code général des impôts : fixée par la
# loi de finances jusqu'en 2017, puis selon l'inflation constatée). Les
# locaux professionnels suivent leurs propres grilles tarifaires depuis 2017.
REVALORISATION_VALEURS_LOCATIVES <- c(
  `2012` = 1.8, `2013` = 1.8, `2014` = 0.9, `2015` = 0.9, `2016` = 1.0, `2017` = 0.4,
  `2018` = 1.2, `2019` = 2.2, `2020` = 1.2, `2021` = 0.2, `2022` = 3.4, `2023` = 7.1,
  `2024` = 3.9, `2025` = 1.7
)

#' Agrégats fiscaux OFGL d'une collectivité, par exercice
#'
#' @return data.frame(exercice, population, impots_locaux, fiscalite_reversee,
#'   autres_impots, rrf, impots_directs) ou NULL ; impots_directs = impôts
#'   locaux hors fiscalité reversée
fiscalite_ofgl_collectivite <- function(siren, famille, dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def)) return(NULL)
  fichier <- file.path(dossier_cache, sprintf("fiscalite_%s_%s.rds", famille, siren))
  if (file.exists(fichier)) return(readRDS(fichier))
  if (absence_notee(fichier)) return(NULL)
  lignes <- ods_csv(PORTAIL_OFGL, def$jeu, select = "exer,agregat,montant,ptot",
                    where = sprintf("siren='%s' and type_de_budget='Budget principal' and agregat in (%s)", siren,
                                    paste(sprintf("\"%s\"", AGREGATS_FISCALITE), collapse = ",")))
  res <- fiscalite_depuis_lignes(lignes)
  if (is.null(res)) {
    noter_absence(fichier)
    return(NULL)
  }
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Mise en forme des lignes OFGL (exer, agregat, montant, ptot)
#' @keywords internal
fiscalite_depuis_lignes <- function(lignes) {
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  lignes$exercice <- as.integer(substr(lignes$exer, 1, 4))
  res <- data.frame(exercice = sort(unique(lignes$exercice)))
  pop <- tapply(suppressWarnings(as.numeric(lignes$ptot)), lignes$exercice, max, na.rm = TRUE)
  res$population <- as.numeric(pop[as.character(res$exercice)])
  res$population[!is.finite(res$population)] <- NA_real_
  for (id in names(AGREGATS_FISCALITE)) {
    x <- lignes[lignes$agregat == AGREGATS_FISCALITE[[id]], ]
    res[[id]] <- round(as.numeric(x$montant)[match(res$exercice, x$exercice)], 2)
  }
  # Agrégat absent une année (aucune fiscalité reversée, par exemple) : zéro
  # dès lors que l'année est publiée
  for (id in c("fiscalite_reversee", "autres_impots")) res[[id]][is.na(res[[id]]) & !is.na(res$impots_locaux)] <- 0
  res$impots_directs <- res$impots_locaux - res$fiscalite_reversee
  res
}

#' Lignes REI d'une collectivité (base fiscale simplifiée OFGL)
#'
#' Communes : lignes du code Insee (destinataires commune, coefficient
#' correcteur, département jusqu'en 2020). Intercommunalités : somme des
#' communes de son périmètre 2025. Départements : taxe foncière
#' départementale (jusqu'en 2020). Régions : aucune ligne (NULL).
#'
#' @return data.frame(exercice, dispositif, destinataire, base, produit,
#'   taux_vote, taux_net, tranche) ou NULL
rei_collectivite <- function(col, dossier_cache = file.path("cache", "ofgl")) {
  filtre <- filtre_rei(col)
  if (is.null(filtre)) return(NULL)
  fichier <- file.path(dossier_cache, sprintf("rei_v2_%s.rds", col$siren))
  if (file.exists(fichier)) return(readRDS(fichier))
  if (absence_notee(fichier)) return(NULL)
  lignes <- ods_csv(PORTAIL_OFGL, JEU_REI_OFGL,
                    select = paste("exer,dispositif_fiscal,destinataire,sum(base) as base,sum(produit) as produit,",
                                   "max(taux_vote) as taux_vote,max(taux_net) as taux_applique,max(tranche_population) as tranche"),
                    where = filtre, group_by = "exer,dispositif_fiscal,destinataire")
  res <- rei_depuis_lignes(lignes)
  if (is.null(res)) {
    noter_absence(fichier)
    return(NULL)
  }
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Filtre ODSQL des lignes REI d'une collectivité, ou NULL (régions)
#' @keywords internal
filtre_rei <- function(col) {
  famille <- col$famille
  code <- col$code_insee
  if (identical(famille, "communes") && !is.null(code) && !is.na(code)) {
    sprintf(paste("insee_n='%s' and ((dispositif_fiscal in ('TFPB','TFPNB') and destinataire in",
                  "('Commune','Commune (coco)','Département')) or (dispositif_fiscal='CFE' and destinataire='Commune'))"),
            code)
  } else if (identical(famille, "gfp")) {
    sprintf(paste("epci_code='%s' and ((dispositif_fiscal in ('TFPB','TFPNB') and destinataire='GFP') or",
                  "(dispositif_fiscal='CFE' and destinataire='GFP / hors zone'))"), col$siren)
  } else if (identical(famille, "departements") && !is.null(code) && !is.na(code)) {
    sprintf("dep_code='%s' and dispositif_fiscal='TFPB' and destinataire='Département'", code)
  } else {
    NULL
  }
}

#' Mise en forme des lignes REI agrégées
#' @keywords internal
rei_depuis_lignes <- function(lignes) {
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  nombre <- function(x) suppressWarnings(as.numeric(x))
  res <- data.frame(
    exercice = as.integer(substr(lignes$exer, 1, 4)),
    dispositif = lignes$dispositif_fiscal,
    destinataire = lignes$destinataire,
    base = nombre(lignes$base),
    produit = nombre(lignes$produit),
    taux_vote = nombre(lignes$taux_vote),
    tranche = nombre(lignes$tranche),
    stringsAsFactors = FALSE
  )
  # Taux net : celui que fournit le REI (taux appliqué sur le territoire)
  # pour une commune ou un département, le même partout ; pour une
  # intercommunalité, moyenne de ses communes (produit / base), le taux
  # pouvant varier de l'une à l'autre (lissage, zones)
  applique <- if (is.null(lignes$taux_applique)) NA_real_ else nombre(lignes$taux_applique)
  moyen <- ifelse(!is.na(res$base) & res$base > 0, 100 * res$produit / res$base, NA_real_)
  fourni <- res$destinataire %in% c("Commune", "Département") & !is.na(applique)
  res$taux_net <- round(ifelse(fourni, applique, moyen), 2)
  res$taux_vote <- round(res$taux_vote, 2)
  res[order(res$exercice, res$dispositif, res$destinataire), ]
}

#' Taux votés absents de rei_collectivite() : TEOM et REI détaillé
#'
#' - TEOM (base fiscale simplifiée, 2012-2025) : zone à taux plein ; taux
#'   moyen (produit / base) sur les communes de l'intercommunalité. Le
#'   fichier ne dit pas qui vote ce taux (commune, intercommunalité ou
#'   syndicat) : la tuile ne le retient que si la collectivité perçoit la TEOM
#'   dans ses comptes.
#' - REI détaillé publié par l'OFGL (jeu « rei », 2024 et 2025 seulement) :
#'   taux voté de taxe d'habitation sur les résidences secondaires (H12VOTE
#'   commune, H32VOTE intercommunalité), taux de majoration des résidences
#'   secondaires (TXMAJOTHRS, communes), coefficient multiplicateur de la
#'   TASCOM (TASCOMCOEF).
#'
#' @return data.frame(exercice, impot = "teom", "th", "majoration_thrs" ou
#'   "tascom", taux) ou NULL (départements, régions)
taux_complementaires_collectivite <- function(col, dossier_cache = file.path("cache", "ofgl")) {
  communes <- identical(col$famille, "communes") && !is.null(col$code_insee) && !is.na(col$code_insee)
  gfp <- identical(col$famille, "gfp")
  if (!communes && !gfp) return(NULL)
  fichier <- file.path(dossier_cache, sprintf("rei_taux_v1_%s.rds", col$siren))
  if (file.exists(fichier)) return(readRDS(fichier))
  if (absence_notee(fichier)) return(NULL)
  nombre <- function(x) suppressWarnings(as.numeric(x))
  teom <- ods_csv(PORTAIL_OFGL, JEU_REI_OFGL, select = "exer,sum(base) as base,sum(produit) as produit",
                  where = paste(if (communes) sprintf("insee_n='%s'", col$code_insee) else sprintf("epci_code='%s'", col$siren),
                                "and dispositif_fiscal='TEOM' and destinataire='Divers / zone taux plein'"),
                  group_by = "exer")
  variables <- if (communes) c(th = "H12VOTE", majoration_thrs = "TXMAJOTHRS", tascom = "TASCOMCOEF")
               else c(th = "H32VOTE", tascom = "TASCOMCOEF")
  detail <- ods_csv(PORTAIL_OFGL, "rei", select = "annee,var,max(valeur) as valeur",
                    where = sprintf("%s and var in (%s)",
                                    if (communes) sprintf("idcom='%s'", col$code_insee) else sprintf("sirepci='%s'", col$siren),
                                    paste0("'", variables, "'", collapse = ",")),
                    group_by = "annee,var")
  res <- rbind(
    if (!is.null(teom) && nrow(teom) > 0) {
      data.frame(exercice = as.integer(substr(teom$exer, 1, 4)), impot = "teom",
                 taux = round(ifelse(nombre(teom$base) > 0, 100 * nombre(teom$produit) / nombre(teom$base), NA_real_), 2))
    },
    if (!is.null(detail) && nrow(detail) > 0) {
      data.frame(exercice = as.integer(detail$annee), impot = names(variables)[match(detail$var, variables)],
                 taux = nombre(detail$valeur))
    }
  )
  if (is.null(res)) {
    noter_absence(fichier)
    return(NULL)
  }
  res <- res[!is.na(res$taux) & res$taux > 0, ]
  res <- res[order(res$impot, res$exercice), ]
  rownames(res) <- NULL
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Taux moyens d'une famille de collectivités, en France et par strate
#'
#' Moyennes des collectivités qui lèvent l'impôt (produit ou taux positif) :
#'  - taxes foncières, CFE, TEOM (base fiscale simplifiée, 2012-2025) :
#'    produit / base, pondéré par les bases ;
#'  - taxe d'habitation des communes (REI détaillé, 2024-2025) : produit /
#'    base des résidences secondaires, pondéré par les bases ;
#'  - taxe d'habitation des intercommunalités, majoration des résidences
#'    secondaires, coefficient de TASCOM (REI détaillé, 2024-2025) : moyenne
#'    simple des taux appliqués commune par commune.
#' Strates : tranche de population (communes) ; régime fiscal
#' (intercommunalités : fiscalité professionnelle unique, additionnelle ou de
#' zone ; seul découpage du fichier) ; aucune pour les départements.
#'
#' @return data.frame(exercice, impot, groupe : code de strate, "" pour la
#'   France entière, taux) ou NULL (régions)
moyennes_taux_famille <- function(famille, dossier_cache = file.path("cache", "ofgl")) {
  if (!famille %in% c("communes", "gfp", "departements")) return(NULL)
  fichier <- file.path(dossier_cache, sprintf("rei_moyennes_v1_%s.rds", famille))
  if (file.exists(fichier)) return(readRDS(fichier))
  nombre <- function(x) suppressWarnings(as.numeric(x))
  champ <- switch(famille, communes = "tranche_population", gfp = "optepci", departements = NULL)
  dest <- switch(famille,
    communes = "(dispositif_fiscal in ('TFPB','TFPNB','CFE') and destinataire='Commune')",
    gfp = "(dispositif_fiscal in ('TFPB','TFPNB') and destinataire='GFP') or (dispositif_fiscal='CFE' and destinataire='GFP / hors zone')",
    departements = "(dispositif_fiscal='TFPB' and destinataire='Département')")
  if (famille != "departements") {
    dest <- paste(dest, "or (dispositif_fiscal='TEOM' and destinataire='Divers / zone taux plein'",
                  if (famille == "gfp") "and epci_code is not null", ")")
  }
  par <- paste(c("exer", "dispositif_fiscal", champ), collapse = ",")
  s <- ods_csv(PORTAIL_OFGL, JEU_REI_OFGL, select = paste0(par, ",sum(base) as base,sum(produit) as produit"),
               where = sprintf("produit>0 and base>0 and (%s)", dest), group_by = par)
  if (is.null(s) || nrow(s) == 0) return(NULL)
  s <- data.frame(exercice = as.integer(substr(s$exer, 1, 4)), impot = tolower(s$dispositif_fiscal),
                  groupe = if (is.null(champ)) "" else as.character(s[[champ]]),
                  base = nombre(s$base), produit = nombre(s$produit), stringsAsFactors = FALSE)
  ratio <- function(x) {
    a <- stats::aggregate(cbind(base, produit) ~ exercice + impot + groupe, data = x, FUN = sum)
    data.frame(exercice = a$exercice, impot = a$impot, groupe = a$groupe, taux = round(100 * a$produit / a$base, 2))
  }
  res <- ratio(s)
  if (!is.null(champ)) res <- rbind(res, ratio(transform(s, groupe = "")))
  # REI détaillé (2024-2025)
  if (famille != "departements") {
    champ_rei <- if (famille == "communes") "strate" else "optepci"
    vars <- if (famille == "communes") c("H11THS", "H13THS", "TXMAJOTHRS", "TASCOMCOEF") else c("H32VOTE", "TASCOMCOEF")
    d <- tryCatch(ods_csv(PORTAIL_OFGL, "rei",
                          select = sprintf("annee,var,%s,sum(valeur) as somme,avg(valeur) as moyenne,count(*) as n", champ_rei),
                          where = sprintf("valeur>0 and var in (%s)", paste0("'", vars, "'", collapse = ",")),
                          group_by = sprintf("annee,var,%s", champ_rei)),
                  error = function(e) NULL)
    if (!is.null(d) && nrow(d) > 0) {
      d <- data.frame(exercice = as.integer(d$annee), var = d$var, groupe = as.character(d[[champ_rei]]),
                      somme = nombre(d$somme), moyenne = nombre(d$moyenne), n = nombre(d$n), stringsAsFactors = FALSE)
      d <- d[!is.na(d$groupe) & nzchar(d$groupe), ]
      d <- rbind(d, transform(d, groupe = ""))
      cle <- unique(d[c("exercice", "groupe")])
      lignes <- lapply(seq_len(nrow(cle)), function(i) {
        x <- d[d$exercice == cle$exercice[i] & d$groupe == cle$groupe[i], ]
        simple <- function(v) {
          y <- x[x$var == v, ]
          if (nrow(y) == 0) NA_real_ else sum(y$moyenne * y$n) / sum(y$n)
        }
        somme <- function(v) sum(x$somme[x$var == v])
        taux <- if (famille == "communes") {
          c(th = if (somme("H11THS") > 0) 100 * somme("H13THS") / somme("H11THS") else NA_real_,
            majoration_thrs = simple("TXMAJOTHRS"), tascom = simple("TASCOMCOEF"))
        } else {
          c(th = simple("H32VOTE"), tascom = simple("TASCOMCOEF"))
        }
        data.frame(exercice = cle$exercice[i], impot = names(taux), groupe = cle$groupe[i],
                   taux = round(unname(taux), ifelse(names(taux) == "tascom", 3, 2)))
      })
      res <- rbind(res, do.call(rbind, lignes))
    }
  }
  res <- res[!is.na(res$taux), ]
  res <- res[order(res$impot, res$groupe, res$exercice), ]
  rownames(res) <- NULL
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

#' Régime fiscal d'une intercommunalité (FPU, FPA, FPZ), dernier exercice
#' @keywords internal
regime_fiscal_gfp <- function(siren, dossier_cache = file.path("cache", "ofgl")) {
  fichier <- file.path(dossier_cache, sprintf("rei_regime_v1_%s.rds", siren))
  if (file.exists(fichier)) return(readRDS(fichier))
  x <- ods_csv(PORTAIL_OFGL, JEU_REI_OFGL, select = "exer,optepci", where = sprintf("epci_code='%s'", siren),
               group_by = "exer,optepci")
  if (is.null(x) || nrow(x) == 0) return(NULL)
  res <- as.character(x$optepci[which.max(as.integer(substr(x$exer, 1, 4)))])
  dir.create(dossier_cache, recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, fichier)
  res
}

REGIMES_GFP <- c(FPU = "intercommunalités à fiscalité professionnelle unique",
                 FPA = "intercommunalités à fiscalité additionnelle",
                 FPZ = "intercommunalités à fiscalité de zone")

# Impôts à taux (ou tarif) voté ; precision : nature du pouvoir, pour ceux
# dont aucune série n'est disponible. Tous sont encadrés par la loi
# (plafonds, fourchettes, règles de lien entre les taux).
POUVOIRS_TAUX <- data.frame(
  id = c("tfpb", "tfpnb", "th", "majoration_thrs", "cfe", "teom", "tascom",
         "dmto", "amenagement", "sejour", "mobilite", "publicite", "balayage", "funeraires", "electricite",
         "remontees", "eaux_minerales", "cartes_grises", "ticpe", "permis", "octroi_mer"),
  libelle = c("Taxe foncière (bâti)", "Taxe foncière (non bâti)", "Taxe d'habitation (résidences secondaires)",
              "Majoration des résidences secondaires", "Cotisation foncière des entreprises (CFE)",
              "Ordures ménagères (TEOM)", "Surfaces commerciales (TASCOM)",
              "Droits de mutation", "Taxe d'aménagement", "Taxe de séjour", "Versement mobilité",
              "Taxe sur la publicité extérieure", "Taxe de balayage", "Taxes funéraires", "Taxe sur l'électricité",
              "Taxe sur les remontées mécaniques", "Surtaxe sur les eaux minérales", "Taxe sur les cartes grises",
              "Majoration de la taxe sur les carburants", "Taxe sur les permis de conduire", "Octroi de mer"),
  precision = c(rep(NA, 7),
                "taux entre 1,20 % et 4,50 %, jusqu'à 5 % depuis 2025",
                "taux plafonné (5 % pour la part communale, 20 % dans certains secteurs ; 2,5 % pour la part départementale)",
                "tarifs par nuitée, dans un barème national",
                "taux plafonné selon la taille du territoire",
                "tarifs au m², plafonnés",
                "tarif au mètre linéaire",
                "tarifs plafonnés",
                "coefficient voté jusqu'en 2022, tarif national depuis 2023",
                "taux plafonné (3 % pour la commune, 2 % pour le département)",
                "tarif par hectolitre, plafonné",
                "tarif du cheval fiscal",
                "majoration régionale du tarif, plafonnée",
                "tarif voté",
                "taux votés par l'assemblée, produit par produit"),
  stringsAsFactors = FALSE
)

# Règles de lien entre les taux : rappel commun aux tuiles de taux
REGLES_LIEN_TAUX <- paste(
  "Aucun taux n'est libre. Chaque impôt a ses plafonds. Les taux de taxe foncière, de taxe d'habitation sur",
  "les résidences secondaires et de CFE sont en outre liés, une hausse de CFE ou de taxe d'habitation étant",
  "limitée par l'évolution de la taxe foncière."
)

#' Impôts dont la collectivité vote le taux (ou le tarif)
#'
#' Pouvoir de taux d'après la famille de collectivité et les impôts qu'elle
#' perçoit (comptes de la période, palmarès) ou dont le REI la désigne
#' destinataire. La taxe GEMAPI n'a pas de taux voté (l'assemblée en vote le
#' produit) : elle n'est pas retenue.
#'
#' @param ids_percus identifiants des impôts perçus sur la période (palmarès)
#' @param rei lignes REI (rei_collectivite)
#' @param complements résultat de taux_complementaires_collectivite()
#' @return data.frame(id, libelle, donnees : TRUE si une série de taux est
#'   disponible, precision : nature du pouvoir quand il n'y a pas de série)
impots_pouvoir_taux <- function(famille, ids_percus = character(), rei = NULL, complements = NULL) {
  propre <- function(disp) {
    !is.null(rei) && any(rei$dispositif == disp & rei_destinataire_propre(rei$destinataire, famille) &
                           !grepl("coco", rei$destinataire) & rei$produit > 0, na.rm = TRUE)
  }
  serie <- function(impot) !is.null(complements) && any(complements$impot == impot)
  famille <- famille %||% ""
  bloc_communal <- famille %in% c("communes", "gfp")
  avec <- c(
    tfpb = propre("TFPB"),
    tfpnb = bloc_communal && propre("TFPNB"),
    # Taxe d'habitation : toutes les communes ; intercommunalités qui en ont une part
    th = identical(famille, "communes") || serie("th"),
    majoration_thrs = identical(famille, "communes") && serie("majoration_thrs"),
    cfe = bloc_communal && propre("CFE"),
    teom = bloc_communal && "teom" %in% ids_percus,
    tascom = bloc_communal && "tascom" %in% ids_percus,
    dmto = identical(famille, "departements"),
    amenagement = famille %in% c("communes", "gfp", "departements") && "amenagement" %in% ids_percus,
    sejour = bloc_communal && "sejour" %in% ids_percus,
    mobilite = "mobilite" %in% ids_percus,
    publicite = bloc_communal && "publicite" %in% ids_percus,
    balayage = identical(famille, "communes") && "balayage" %in% ids_percus,
    funeraires = identical(famille, "communes") && "funeraires" %in% ids_percus,
    electricite = famille %in% c("communes", "departements") && "electricite" %in% ids_percus,
    remontees = famille %in% c("communes", "gfp", "departements") && "remontees" %in% ids_percus,
    eaux_minerales = identical(famille, "communes") && "eaux_minerales" %in% ids_percus,
    cartes_grises = identical(famille, "regions"),
    ticpe = identical(famille, "regions") && "ticpe" %in% ids_percus,
    permis = identical(famille, "regions") && "permis" %in% ids_percus,
    octroi_mer = "octroi_mer" %in% ids_percus
  )
  res <- POUVOIRS_TAUX[avec[POUVOIRS_TAUX$id], ]
  res$donnees <- res$id %in% c("tfpb", "tfpnb", "cfe") |
    (res$id %in% c("th", "majoration_thrs", "teom", "tascom") & vapply(res$id, serie, TRUE))
  rownames(res) <- NULL
  res
}

#' Impôt principal dont la collectivité vote le taux, d'après ses lignes REI
#'
#' Communes : taxe foncière sur le bâti ; intercommunalités : CFE si elles
#' la perçoivent, sinon taxe foncière ; départements : taxe foncière (jusqu'en
#' 2020).
#' @return list(dispositif, destinataire, libelle) ou NULL
impot_principal <- function(rei, famille) {
  if (is.null(rei) || nrow(rei) == 0) return(NULL)
  a <- function(disp, dest) any(rei$dispositif == disp & rei$destinataire == dest & rei$produit > 0, na.rm = TRUE)
  if (identical(famille, "communes") && a("TFPB", "Commune")) {
    list(dispositif = "TFPB", destinataire = "Commune", libelle = "taxe foncière sur les propriétés bâties")
  } else if (identical(famille, "gfp") && a("CFE", "GFP / hors zone")) {
    list(dispositif = "CFE", destinataire = "GFP / hors zone", libelle = "cotisation foncière des entreprises (CFE)")
  } else if (identical(famille, "gfp") && a("TFPB", "GFP")) {
    list(dispositif = "TFPB", destinataire = "GFP", libelle = "taxe foncière sur les propriétés bâties")
  } else if (identical(famille, "departements") && a("TFPB", "Département")) {
    list(dispositif = "TFPB", destinataire = "Département", libelle = "taxe foncière sur les propriétés bâties")
  } else {
    NULL
  }
}

#' Série d'un impôt (base, taux, produit) par exercice
#' @keywords internal
serie_rei <- function(rei, dispositif, destinataire) {
  x <- rei[rei$dispositif == dispositif & rei$destinataire == destinataire, ]
  x[order(x$exercice), c("exercice", "base", "produit", "taux_vote", "taux_net")]
}

#' Variation annuelle du produit d'un impôt : effet des bases, effet du taux
#'
#' Variation = produit(n) − produit(n−1) ; effet du taux = base(n) ×
#' (taux(n) − taux(n−1)) ; effet des bases = le reste (évolution des bases au
#' taux de l'année précédente). Taux net effectif (produit / base).
#'
#' Communes, 2021 : la part départementale de taxe foncière est transférée
#' aux communes (suppression de la taxe d'habitation). L'année 2020 de
#' référence additionne alors commune et département, pour que ce transfert
#' n'apparaisse pas comme une hausse de taux.
#'
#' @return data.frame(exercice, base, taux, produit, variation, effet_base,
#'   effet_taux, revalorisation, transfert)
decomposer_produit <- function(rei, dispositif, destinataire) {
  s <- serie_rei(rei, dispositif, destinataire)
  if (nrow(s) < 2) return(NULL)
  # Commune : taux voté ; groupements, départements : taux net (moyen pour
  # un groupement, dont les communes peuvent avoir des taux différents)
  s$taux <- if (destinataire == "Commune") ifelse(is.na(s$taux_vote), s$taux_net, s$taux_vote) else s$taux_net
  # Transfert de la taxe foncière départementale en 2021
  dep <- serie_rei(rei, "TFPB", "Département")
  transfert <- dispositif == "TFPB" && destinataire == "Commune" && nrow(dep) > 0
  precedent <- function(i) {
    p <- list(produit = s$produit[i - 1], taux = s$taux[i - 1], transfert = FALSE)
    if (transfert && s$exercice[i] == 2021 && s$exercice[i - 1] == 2020 && 2020 %in% dep$exercice) {
      d <- dep[dep$exercice == 2020, ]
      p <- list(produit = p$produit + d$produit, taux = p$taux + d$taux_net, transfert = TRUE)
    }
    p
  }
  lignes <- lapply(seq_len(nrow(s))[-1], function(i) {
    if (s$exercice[i] != s$exercice[i - 1] + 1) return(NULL)
    p <- precedent(i)
    variation <- s$produit[i] - p$produit
    effet_taux <- s$base[i] * (s$taux[i] - p$taux) / 100
    data.frame(exercice = s$exercice[i], base = s$base[i], taux = s$taux[i], taux_vote = s$taux_vote[i],
               produit = s$produit[i], variation = variation, effet_taux = effet_taux,
               effet_base = variation - effet_taux, taux_precedent = p$taux, transfert = p$transfert)
  })
  res <- do.call(rbind, lignes)
  if (is.null(res)) return(NULL)
  res$revalorisation <- unname(REVALORISATION_VALEURS_LOCATIVES[as.character(res$exercice)])
  res
}
