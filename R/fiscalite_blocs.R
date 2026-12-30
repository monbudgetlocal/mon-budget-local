# Impôts et taxes en quatre blocs (tuile « D'où viennent ses impôts ? »,
# rubrique Impôts locaux du mode citoyen).
#
# Périmètre : agrégats OFGL « Impôts locaux » + « Autres impôts et taxes »
# (= « Impôts et taxes »), recalculés compte par compte sur les balances
# DGFiP (budget principal, opérations réelles) avec le moteur
# R/agregats_ofgl_moteur.R. Le total des quatre blocs reste donc égal au
# total OFGL ; seul le découpage change, selon une question simple : la
# collectivité vote-t-elle cette ressource ?
#   1. impôts levés sur le territoire : impôts directs, base locale (taux voté,
#      sauf CVAE et IFER, à taux national) ;
#   2. fiscalité reversée et péréquation : attributions de compensation,
#      solidarité communautaire, FNGIR, FPIC, fonds de péréquation des droits
#      de mutation… (aucun vote) ;
#   3. part d'impôts nationaux : fractions de TVA, TICPE, TSCA, frais de
#      gestion (aucun vote, sauf modulations marginales) ;
#   4. taxes locales indirectes : droits de mutation, taxe d'aménagement,
#      taxe de séjour, accise sur l'électricité, cartes grises… (taux ou tarif
#      voté, souvent plafonné). La taxe d'enlèvement des ordures ménagères y
#      reste, comme dans l'agrégat OFGL : certains groupements la reversent
#      aussitôt (compte 7398), et la classer avec les impôts directs rendrait
#      ce bloc négatif.
#
# Classement : règles par nomenclature (REGLES_FISCALITE, le préfixe le plus
# long l'emporte) ; à défaut, l'agrégat OFGL d'origine (fiscalité reversée →
# bloc 2, autres impôts locaux → bloc 1, autres impôts et taxes → bloc 4).
# Libellés officiels : data-raw/plans_comptes_73.rds (plans de comptes ODM).

BLOCS_FISCALITE <- data.frame(
  id = c("leves", "reversee", "nationaux", "indirectes"),
  libelle = c("Impôts levés sur le territoire", "Fiscalité reversée et péréquation",
              "Part d'impôts nationaux", "Taxes locales indirectes"),
  vote = c("Elle vote le taux (sauf CVAE et IFER, à taux national)", "Elle ne vote pas",
           "Elle ne vote pas", "Elle vote un taux ou un tarif, souvent plafonné"),
  exemples = c("taxes foncières, taxe d'habitation sur les résidences secondaires, CFE, CVAE (jusqu'en 2022), IFER",
               "attributions de compensation, solidarité communautaire, FNGIR, FPIC, fonds de péréquation des droits de mutation",
               "fractions de TVA, taxe sur les carburants (TICPE), taxe sur les conventions d'assurance",
               "droits de mutation, taxe d'enlèvement des ordures ménagères, taxe de séjour, accise sur l'électricité, cartes grises"),
  couleur = c("#b5542d", "#c08a2e", "#2f6f8f", "#6f8f4e"),
  stringsAsFactors = FALSE
)

# Règles de classement : nomenclature (« * » = toutes), préfixe de compte,
# bloc, motif affiché dans la fenêtre « Nomenclature ». Seuls les comptes
# dont le classement diffère du bloc par défaut, ou qui méritent un mot
# d'explication, figurent ici.
REGLES_FISCALITE <- local({
  r <- function(nomenclature, prefixe, bloc, motif) {
    data.frame(nomenclature = nomenclature, prefixe = prefixe, bloc = bloc, motif = motif, stringsAsFactors = FALSE)
  }
  rbind(
    # Grand Paris : formules OFGL spécifiques
    r("*", "65561", "reversee", "Contribution des communes au fonds de compensation des charges territoriales (Grand Paris)"),
    r("*", "74752", "reversee", "Dotation d'équilibre versée par la Métropole du Grand Paris (établissements publics territoriaux)"),

    # M57 (plan développé)
    r("M57", "7311", "leves", "Impôts directs à base locale"),
    r("M57", "73112", "leves", "Base locale, taux national"),
    r("M57", "73114", "leves", "Base locale, tarif national"),
    r("M57", "73911", "leves", "Restitutions et dégrèvements sur impôts directs"),
    r("M57", "732", "reversee", "Fiscalité reversée (classement OFGL ou péréquation)"),
    r("M57", "7322", "reversee", "Péréquation, que l'OFGL compte dans les impôts locaux"),
    r("M57", "73214", "reversee", "Compensation entre région et département, que l'OFGL compte dans les impôts locaux"),
    r("M57", "73223", "reversee", "Péréquation des droits de mutation, que l'OFGL compte dans les autres impôts et taxes"),
    r("M57", "73225", "reversee", "Péréquation des droits de mutation, que l'OFGL compte dans les autres impôts et taxes"),
    r("M57", "7323", "reversee", "Reversement d'un prélèvement de l'État, que l'OFGL compte dans les autres impôts et taxes"),
    r("M57", "7324", "nationaux", "Frais de gestion perçus par l'État et reversés, sans vote"),
    r("M57", "7333", "reversee", "Péréquation propre à l'Île-de-France"),
    r("M57", "7334", "reversee", "Fiscalité reversée propre au Grand Paris"),
    r("M57", "7392", "reversee", "Prélèvements pour reversements de fiscalité et péréquation"),
    r("M57", "739225", "reversee", "Prélèvement au titre de la péréquation des droits de mutation"),
    r("M57", "7393", "reversee", "Prélèvements de péréquation propres à l'Île-de-France"),
    r("M57", "735", "nationaux", "Fraction de TVA nationale"),
    r("M57", "7395", "nationaux", "Reversement de fraction de TVA"),
    r("M57", "73142", "nationaux", "Fraction de TICPE nationale"),
    r("M57", "731422", "nationaux", "Fraction de TICPE ; la région peut moduler son tarif à la marge"),
    r("M57", "73152", "nationaux", "Taxe à tarif national"),
    r("M57", "73171", "nationaux", "Fraction de la taxe sur les conventions d'assurance nationale"),
    r("M57", "73177", "nationaux", "Fractions de TICPE et frais de gestion pour la formation professionnelle et l'apprentissage"),
    r("M57", "7341", "nationaux", "Droits sur les alcools et tabacs à tarif national (Corse, Outre-mer)"),
    r("M57", "739115", "reversee", "Prélèvement de l'État (contribution au redressement des finances publiques), qui n'est pas un impôt levé"),
    r("M57", "73916", "reversee", "Prélèvement de l'État (contribution au redressement des finances publiques), qui n'est pas un impôt levé"),
    r("M57", "739116", "reversee", "Pénalité prélevée par l'État (article 55 de la loi SRU), qui n'est pas un impôt levé"),
    r("M57", "7345", "nationaux", "Part du produit des amendes attribuée par l'État, sans vote"),
    r("M57", "7375", "nationaux", "Part du produit des amendes attribuée par l'État, sans vote"),
    r("M57", "73471", "leves", "Impôt direct voté par la collectivité d'outre-mer (Saint-Pierre-et-Miquelon, COM)"),
    r("M57", "73472", "leves", "Impôt direct voté par la collectivité d'outre-mer (Saint-Pierre-et-Miquelon, COM)"),
    r("M57", "73771", "leves", "Impôt direct voté par la collectivité d'outre-mer (Saint-Pierre-et-Miquelon, COM)"),
    r("M57", "73772", "leves", "Impôt direct voté par la collectivité d'outre-mer (Saint-Pierre-et-Miquelon, COM)"),

    # M14 (communes et groupements, jusqu'en 2023)
    r("M14", "7311", "leves", "Impôts directs à base locale"),
    r("M14", "73112", "leves", "Base locale, taux national"),
    r("M14", "73114", "leves", "Base locale, tarif national"),
    r("M14", "7318", "leves", "Autres impôts directs"),
    r("M14", "7391", "leves", "Restitutions et dégrèvements sur impôts directs"),
    r("M14", "732", "reversee", "Fiscalité reversée (classement OFGL ou péréquation)"),
    r("M14", "7392", "reversee", "Prélèvements pour reversements de fiscalité et péréquation"),
    r("M14", "7382", "nationaux", "Fraction de TVA nationale"),
    r("M14", "739115", "reversee", "Pénalité prélevée par l'État (article 55 de la loi SRU), qui n'est pas un impôt levé"),
    r("M14", "73916", "reversee", "Prélèvement de l'État (contribution au redressement des finances publiques), qui n'est pas un impôt levé"),

    # M52 (départements, jusqu'en 2023)
    r("M52", "7311", "leves", "Impôts directs à base locale"),
    r("M52", "73112", "leves", "Base locale, taux national"),
    r("M52", "73114", "leves", "Base locale, tarif national"),
    r("M52", "7318", "leves", "Autres impôts directs"),
    r("M52", "7391", "leves", "Restitutions et dégrèvements sur impôts directs"),
    r("M52", "7312", "reversee", "Fiscalité reversée et péréquation, que l'OFGL compte dans les impôts locaux"),
    r("M52", "73125", "nationaux", "Frais de gestion perçus par l'État et reversés, sans vote"),
    r("M52", "73914", "reversee", "Prélèvement de péréquation de la CVAE"),
    r("M52", "7326", "reversee", "Péréquation des droits de mutation, que l'OFGL compte dans les autres impôts et taxes"),
    r("M52", "73926", "reversee", "Prélèvement au titre de la péréquation des droits de mutation"),
    r("M52", "7342", "nationaux", "Fraction de la taxe sur les conventions d'assurance nationale"),
    r("M52", "7343", "nationaux", "Taxe à tarif national"),
    r("M52", "7352", "nationaux", "Fraction de TICPE nationale"),
    r("M52", "7381", "nationaux", "Fraction de TVA nationale"),
    r("M52", "7384", "nationaux", "Ressources nationales pour la formation professionnelle et l'apprentissage"),
    r("M52", "73916", "reversee", "Prélèvement de l'État (contribution au redressement des finances publiques), qui n'est pas un impôt levé"),
    r("M52", "7374", "nationaux", "Part du produit des amendes attribuée par l'État, sans vote"),
    r("M52", "73751", "leves", "Impôt direct voté par la collectivité d'outre-mer (Saint-Pierre-et-Miquelon, COM)"),
    r("M52", "73752", "leves", "Impôt direct voté par la collectivité d'outre-mer (Saint-Pierre-et-Miquelon, COM)"),

    # M71 (régions, jusqu'en 2023)
    r("M71", "7311", "leves", "Impôts directs à base locale (CVAE et IFER à taux national)"),
    r("M71", "7318", "leves", "Autres impôts directs"),
    r("M71", "7312", "reversee", "Fiscalité reversée et péréquation, que l'OFGL compte dans les impôts locaux"),
    r("M71", "7391", "reversee", "Prélèvements de compensation et de péréquation"),
    r("M71", "73911", "leves", "Restitutions et dégrèvements sur impôts directs"),
    r("M71", "73918", "leves", "Autres reversements sur impôts directs"),
    r("M71", "73982", "reversee", "Reversements conventionnels de fiscalité"),
    r("M71", "732", "nationaux", "Fraction de TICPE ; la région peut moduler son tarif à la marge"),
    r("M71", "733", "nationaux", "Fraction de TVA nationale"),
    r("M71", "7343", "nationaux", "Taxe à tarif national"),
    r("M71", "736", "nationaux", "Droits sur les alcools et tabacs à tarif national (Corse)"),
    r("M71", "7382", "nationaux", "Fraction de TICPE pour l'apprentissage"),
    r("M71", "7383", "nationaux", "Fraction de TICPE nationale"),
    r("M71", "7384", "nationaux", "Fractions de TICPE et frais de gestion pour la formation professionnelle et l'apprentissage"),
    r("M71", "7385", "nationaux", "Fraction de TICPE pour l'apprentissage"),
    r("M71", "73916", "reversee", "Prélèvement de l'État (contribution au redressement des finances publiques), qui n'est pas un impôt levé")
  )
})

# Agrégats OFGL du périmètre, et bloc par défaut selon l'agrégat d'origine
AGREGATS_BLOCS <- c(impots_locaux = "Impôts locaux", fiscalite_reversee = "Fiscalité reversée",
                    autres_impots = "Autres impôts et taxes")
BLOC_PAR_DEFAUT <- c(FR = "reversee", IL = "leves", AU = "indirectes")

.plans_comptes_cache <- new.env(parent = emptyenv())

#' Libellés officiels des comptes du chapitre 73 (data-raw/plans_comptes_73.rds)
plans_comptes_73 <- function() {
  if (is.null(.plans_comptes_cache$plans)) {
    chemins <- file.path(c(".", file.path("..", "..")), "data-raw", "plans_comptes_73.rds")
    chemin <- chemins[file.exists(chemins)][1]
    if (is.na(chemin)) stop("Plans de comptes introuvables. Exécutez : Rscript data-raw/03_plans_comptes_73.R")
    .plans_comptes_cache$plans <- readRDS(chemin)$plans
  }
  .plans_comptes_cache$plans
}

#' Plan de comptes d'une nomenclature au plus près d'un exercice
#' @keywords internal
plan_exercice <- function(nomenclature, annee, plans = plans_comptes_73()) {
  p <- plans[plans$nomenclature == sub("A$", "", nomenclature), ]
  if (nrow(p) == 0) return(p)
  annees <- unique(p$annee)
  p[p$annee == annees[which.min(abs(annees - annee))], ]
}

#' Libellé officiel d'un compte ; à défaut, celui du compte parent le plus proche
#'
#' @param compte codes de compte
#' @param nomenclature,annee nomenclature (M57, M57A, M14…) et exercice
libelle_compte_73 <- function(compte, nomenclature, annee, plans = plans_comptes_73()) {
  famille <- sub("A$", "", nomenclature)
  tous <- plans[plans$nomenclature == famille, ]
  p <- plan_exercice(nomenclature, annee, plans)
  # Libellé exact : exercice le plus proche où le compte existe
  exact <- function(c) {
    l <- p$libelle[p$compte == c]
    if (length(l)) return(l[1])
    t <- tous[tous$compte == c, ]
    if (nrow(t)) return(t$libelle[which.min(abs(t$annee - annee))])
    NA_character_
  }
  vapply(as.character(compte), function(c) {
    l <- exact(c)
    if (!is.na(l)) {
      # Libellé générique (« Autres », « Communes »…) : précédé de celui du parent
      if (grepl("^(Autres?|Communes|Départements|Régions|Aux |Fonds$)", l) && nchar(c) > 3) {
        parent <- exact(substr(c, 1, nchar(c) - 1))
        if (!is.na(parent)) l <- paste0(parent, " – ", tolower(substr(l, 1, 1)), substring(l, 2))
      }
      return(l)
    }
    for (n in seq(nchar(c) - 1, 2)) {
      l <- exact(substr(c, 1, n))
      if (!is.na(l)) return(paste0(l, " (", c, ")"))
    }
    paste("Compte", c)
  }, "", USE.NAMES = FALSE)
}

#' Bloc fiscal de comptes
#'
#' @param compte codes de compte
#' @param nomenclature nomenclature de la balance (M57A → règles M57)
#' @param origine agrégat OFGL d'origine de chaque compte : "FR" (fiscalité
#'   reversée), "IL" (autres impôts locaux) ou "AU" (autres impôts et taxes)
#' @return data.frame : bloc, motif (NA quand le bloc par défaut s'applique sans règle)
bloc_fiscalite <- function(compte, nomenclature, origine) {
  famille <- sub("A$", "", nomenclature)
  regles <- REGLES_FISCALITE[REGLES_FISCALITE$nomenclature %in% c("*", famille), ]
  origine <- rep_len(origine, length(compte))
  res <- lapply(seq_along(compte), function(i) {
    ok <- startsWith(compte[i], regles$prefixe)
    if (any(ok)) {
      j <- which(ok)[which.max(nchar(regles$prefixe[ok]))]
      return(c(regles$bloc[j], regles$motif[j]))
    }
    c(unname(BLOC_PAR_DEFAUT[origine[i]]), NA_character_)
  })
  data.frame(bloc = vapply(res, `[`, "", 1), motif = vapply(res, `[`, "", 2), stringsAsFactors = FALSE)
}

#' Impôts et taxes d'une balance, compte par compte, classés en quatre blocs
#'
#' @param balance table normalisée d'un seul exercice (balance_dgfip)
#' @param profil résultat de profil_ofgl()
#' @return data.frame : exercice, nomenclature, compte, origine, montant, bloc
#'   (NULL si les formules OFGL manquent)
fiscalite_blocs_balance <- function(balance, profil) {
  v <- ventiler_ofgl(balance, unname(AGREGATS_BLOCS), profil)
  formules <- attr(v, "formules")
  if (nrow(v) == 0 || is.na(formules[[AGREGATS_BLOCS[["impots_locaux"]]]]) ||
      is.na(formules[[AGREGATS_BLOCS[["autres_impots"]]]])) return(NULL)
  nomenclature <- balance$nomenclature[balance$type_budget == "principal"][1]
  dans_fr <- unique(v$compte[v$agregat == AGREGATS_BLOCS[["fiscalite_reversee"]]])
  # Périmètre : impôts locaux + autres impôts et taxes ; la fiscalité reversée,
  # sous-ensemble des impôts locaux, ne sert qu'à connaître l'origine
  v <- v[v$agregat != AGREGATS_BLOCS[["fiscalite_reversee"]], ]
  v$origine <- ifelse(v$compte %in% dans_fr, "FR", ifelse(v$agregat == AGREGATS_BLOCS[["impots_locaux"]], "IL", "AU"))
  v <- stats::aggregate(montant ~ exercice + compte + origine, data = v, FUN = sum)
  v <- v[round(v$montant, 2) != 0, ]
  if (nrow(v) == 0) return(NULL)
  v$nomenclature <- nomenclature
  v$bloc <- bloc_fiscalite(v$compte, nomenclature, v$origine)$bloc
  v[order(v$compte), c("exercice", "nomenclature", "compte", "origine", "montant", "bloc")]
}

#' Impôts et taxes d'une collectivité en quatre blocs, tous exercices
#'
#' @param famille famille DGFiP (colonne famille_dgfip du référentiel)
#' @return data.frame des lignes (fiscalite_blocs_balance), NULL sans données
fiscalite_blocs_collectivite <- function(siren, famille, reference = collectivites_reference(),
                                         charger_balances = balances_dgfip) {
  profil <- profil_ofgl(siren, famille, reference)
  balances <- charger_balances(siren, famille)
  if (is.null(balances) || nrow(balances) == 0) return(NULL)
  lignes <- lapply(split(balances, balances$exercice), fiscalite_blocs_balance, profil = profil)
  lignes <- do.call(rbind, lignes)
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  rownames(lignes) <- NULL
  lignes
}

#' Totaux par exercice et par bloc
#'
#' @param lignes résultat de fiscalite_blocs_collectivite()
#' @return data.frame : exercice, nomenclature, une colonne par bloc, total
totaux_blocs <- function(lignes) {
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  ex <- sort(unique(lignes$exercice))
  res <- data.frame(exercice = ex, nomenclature = lignes$nomenclature[match(ex, lignes$exercice)],
                    stringsAsFactors = FALSE)
  for (b in BLOCS_FISCALITE$id) {
    res[[b]] <- vapply(ex, function(e) sum(lignes$montant[lignes$exercice == e & lignes$bloc == b]), 0)
  }
  res$total <- rowSums(res[BLOCS_FISCALITE$id])
  res
}

#' Principaux comptes d'un bloc pour un exercice (info-bulles)
#'
#' @param n nombre de comptes ; le reste est regroupé
#' @return vecteur de lignes « libellé : montant »
principaux_comptes_bloc <- function(lignes, exercice, bloc, unite = "M€", n = 3) {
  l <- lignes[lignes$exercice == exercice & lignes$bloc == bloc, ]
  if (nrow(l) == 0) return(character())
  l$libelle <- libelle_compte_73(l$compte, l$nomenclature[1], exercice)
  l <- stats::aggregate(montant ~ libelle, data = l, FUN = sum)
  l <- l[order(-abs(l$montant)), ]
  res <- sprintf("%s : %s", l$libelle[seq_len(min(n, nrow(l)))], format_montant(l$montant[seq_len(min(n, nrow(l)))], unite))
  reste <- if (nrow(l) > n) sum(l$montant[-seq_len(n)]) else 0
  if (abs(reste) >= 5e4) res <- c(res, sprintf("autres : %s", format_montant(reste, unite)))
  res
}

#' Nomenclature complète d'un exercice : chaque compte du plan, son bloc et
#' son montant pour la collectivité
#'
#' Les comptes « feuilles » du plan (sans sous-compte) sont classés selon les
#' formules OFGL du profil ; ceux qu'aucune formule ne retient sont marqués
#' « hors périmètre ». Les comptes de la balance absents du plan s'ajoutent.
#'
#' @param lignes lignes de la collectivité pour cet exercice (ou NULL)
#' @return data.frame : compte, libelle, origine (FR, IL, AU ; NA hors périmètre), bloc (NA hors
#'   périmètre), motif, montant
nomenclature_fiscalite <- function(nomenclature, annee, profil, lignes = NULL, plans = plans_comptes_73()) {
  p <- plan_exercice(nomenclature, annee, plans)
  p <- p[startsWith(p$compte, "73") | p$compte %in% c("65561", "74752"), ]
  feuille <- !vapply(p$compte, function(c) any(startsWith(p$compte, c) & p$compte != c), TRUE)
  comptes <- union(p$compte[feuille], lignes$compte)
  coef <- function(agregat) {
    t <- termes_ofgl(agregat, profil, annee, nomenclature)
    if (is.null(t)) return(rep(0, length(comptes)))
    t <- t[!startsWith(t$code, "MIN"), ]
    vapply(comptes, function(c) sum(t$coef[startsWith(c, t$prefixe)]), 0)
  }
  il <- coef(AGREGATS_BLOCS[["impots_locaux"]])
  fr <- coef(AGREGATS_BLOCS[["fiscalite_reversee"]])
  au <- coef(AGREGATS_BLOCS[["autres_impots"]])
  origine <- ifelse(fr != 0, "FR", ifelse(il != 0, "IL", ifelse(au != 0, "AU", NA)))
  # Comptes de la balance : origine observée
  if (!is.null(lignes) && nrow(lignes) > 0) {
    m <- match(comptes, lignes$compte)
    origine[!is.na(m)] <- lignes$origine[m[!is.na(m)]]
  }
  b <- bloc_fiscalite(comptes, nomenclature, ifelse(is.na(origine), "AU", origine))
  b$bloc[is.na(origine)] <- NA
  b$motif[is.na(origine)] <- NA
  sans_regle <- is.na(b$motif) & !is.na(origine)
  b$motif[sans_regle] <- paste("Comme l'OFGL :", c(FR = "fiscalité reversée", IL = "impôts locaux",
                                                   AU = "autres impôts et taxes")[origine[sans_regle]])
  montant <- if (!is.null(lignes) && nrow(lignes) > 0) {
    vapply(comptes, function(c) sum(lignes$montant[lignes$compte == c]), 0)
  } else rep(0, length(comptes))
  res <- data.frame(compte = comptes, libelle = libelle_compte_73(comptes, nomenclature, annee, plans),
                    origine = unname(origine), bloc = b$bloc, motif = b$motif, montant = unname(montant),
                    stringsAsFactors = FALSE)
  res[order(res$compte), ]
}
