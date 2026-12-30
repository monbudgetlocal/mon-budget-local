# Palmarès des impôts et taxes d'une année (tuile 2 de la rubrique « Impôts
# locaux ») : les comptes du chapitre 73 classés en quatre blocs
# (R/fiscalite_blocs.R) sont regroupés en impôts reconnaissables, chacun avec
# un nom court et un pictogramme.
#
# Regroupement : d'après le libellé officiel du compte (plans de comptes ODM),
# ce qui vaut pour toutes les nomenclatures (M14, M57, M52, M71) : un même
# impôt n'a pas le même numéro de compte d'une nomenclature à l'autre. Les
# reversements et prélèvements (comptes 739…) portent le libellé de l'impôt
# reversé : ils viennent en déduction de celui-ci (montant net).
#
# Le compte 73111 « Impôts directs locaux » (M14, M57 ; « Taxes foncières et
# d'habitation » jusqu'en 2017) réunit taxes foncières,
# taxe d'habitation et CFE : il est ventilé selon les produits du fichier REI
# (impôts mis en recouvrement) ; le reste de la balance (taxe d'habitation,
# rôles supplémentaires, écart entre émis et encaissé) forme une ligne à part.

#' Impôts du palmarès : motif (expression régulière sur le libellé officiel,
#' insensible à la casse), identifiant, nom court, pictogramme. Le premier
#' motif qui correspond l'emporte.
IMPOTS_PALMARES <- local({
  i <- function(motif, id, libelle, icone) {
    data.frame(motif = motif, id = id, libelle = libelle, icone = icone, stringsAsFactors = FALSE)
  }
  rbind(
    # Parts d'impôts nationaux
    i("ticpe|produits énergétiques", "ticpe", "Taxe sur les carburants (TICPE)", "carburant"),
    i("frais de gestion", "frais_gestion", "Frais de gestion des impôts locaux", "landmark"),
    i("fraction|tva", "tva", "Part de TVA", "percent"),
    i("conventions d'assurance", "tsca", "Taxe sur les contrats d'assurance", "shield"),
    i("amendes", "amendes", "Amendes de police", "feu"),
    i("impôt sur les sociétés|impôt sur le revenu", "impots_etat_om", "Impôts sur les sociétés et le revenu (outre-mer)", "landmark"),
    # Fiscalité reversée et péréquation
    i("compensation cvae|compensation de la cvae", "ac_cvae", "Compensation de la CVAE", "echange"),
    i("attributions? de compensation", "ac", "Attribution de compensation", "echange"),
    i("solidarité communautaire", "dsc", "Dotation de solidarité communautaire", "hand-heart"),
    i("f\\.?n\\.?g\\.?i\\.?r", "fngir", "Garantie individuelle de ressources (FNGIR)", "landmark"),
    i("ile-de-france", "fsrif", "Solidarité d'Île-de-France (FSRIF)", "balance"),
    i("ressources (communales et intercommunales|intercommunales et communales)", "fpic",
      "Péréquation intercommunale (FPIC)", "balance"),
    i("(péréquation|solidarité).*(dmto|droits de mutation|départements)|dmto", "perequation_dmto",
      "Péréquation des droits de mutation", "balance"),
    i("péréquation|solidarité", "perequation", "Autres fonds de péréquation", "balance"),
    i("contribution .*fonds de compensation des charges|dotation d'équilibre", "grand_paris",
      "Fiscalité reversée du Grand Paris", "echange"),
    i("restitutions? (au titre|sur)|dégrèvement", "restitutions",
      "Restitutions et dégrèvements", "arrow-out"),
    i("fiscalit(é|és) revers|reversements? (conventionnels|de fiscalité|du prélèvement)", "reversements",
      "Autres reversements de fiscalité", "echange"),
    # Impôts levés sur le territoire
    i("foncière sur les propriétés bâties", "tfpb", "Taxe foncière sur les propriétés bâties", "maison"),
    i("foncière sur les propriétés non bâties", "tfpnb", "Taxe foncière sur les propriétés non bâties", "champ"),
    i("habitation", "th", "Taxe d'habitation", "canape"),
    i("cotisation foncière des entreprises", "cfe", "Cotisation foncière des entreprises (CFE)", "usine"),
    i("valeur ajoutée des entreprises", "cvae", "Cotisation sur la valeur ajoutée des entreprises (CVAE)", "briefcase"),
    i("surfaces commerciales", "tascom", "Taxe sur les surfaces commerciales", "store"),
    i("entreprises de r(é|e)seau", "ifer", "Imposition des entreprises de réseaux (IFER)", "pylone"),
    i("pylônes", "pylones", "Taxe sur les pylônes électriques", "pylone"),
    # Taxes locales indirectes
    i("publicité foncière|droits? (départemental |)d'enregistrement|droits de mutation", "dmto",
      "Droits de mutation (frais de notaire)", "key"),
    i("ordures", "teom", "Taxe d'enlèvement des ordures ménagères", "poubelle"),
    i("balayage", "balayage", "Taxe de balayage", "balai"),
    i("séjour", "sejour", "Taxe de séjour", "valise"),
    i("électricité", "electricite", "Taxe sur l'électricité", "eclair"),
    i("immatriculation|cartes grises", "cartes_grises", "Taxe sur les cartes grises", "voiture"),
    i("stationnement", "stationnement", "Droits de stationnement", "parking"),
    i("droits de place", "droits_place", "Droits de place (marchés)", "tag"),
    i("publicité extérieure|affiches|emplacements publicitaires", "publicite", "Taxe sur la publicité extérieure", "panneau"),
    i("milieux aquatiques|gemapi", "gemapi", "Taxe GEMAPI (inondations)", "vague"),
    i("aménagement", "amenagement", "Taxe d'aménagement", "tools"),
    i("jeux|cercles|casino|paris hippiques", "jeux", "Taxes sur les jeux", "de"),
    i("funéraires", "funeraires", "Taxes funéraires", "stele"),
    i("remontées mécaniques", "remontees", "Taxe sur les remontées mécaniques", "tag"),
    i("eaux minérales", "eaux_minerales", "Surtaxe sur les eaux minérales", "vague"),
    i("octroi de mer", "octroi_mer", "Octroi de mer", "landmark"),
    i("permis de conduire", "permis", "Taxe sur les permis de conduire", "voiture"),
    i("versement (mobilité|transport|destiné)", "mobilite", "Versement mobilité", "bus"),
    i("contributions directes|impôts directs|impôts locaux", "autres_directs", "Autres impôts directs", "building"),
    i("reversements|prélèvements", "reversements_divers", "Reversements et prélèvements divers", "arrow-out")
  )
})

#' Types de contribuables (tuile « Qui paie ses impôts ? ») : qui acquitte
#' l'impôt, pas qui en supporte la charge en dernier ressort
TYPES_CONTRIBUABLES <- data.frame(
  id = c("menages", "entreprises", "mixte", "visiteurs", "collectivites", "autres"),
  libelle = c("Ménages", "Entreprises", "Ménages et entreprises", "Visiteurs",
              "Autres collectivités et État", "Non attribué"),
  couleur = c("#9c4f7a", "#3d5a80", "#8f86b8", "#4f9a94", "#a39a8f", "#d6cdc2"),
  explication = c(
    "Impôts payés par les seuls habitants, comme la taxe d'habitation (résidences secondaires seules depuis 2021) et les taxes funéraires.",
    paste("Impôts payés par les seules entreprises, comme la CFE, la CVAE, les taxes sur les surfaces commerciales, les réseaux et la publicité, le versement",
          "mobilité… et la taxe foncière des établissements industriels (depuis 2024)."),
    paste("Impôts payés à la fois par les ménages et par les entreprises, sans séparation possible dans les sources,",
          "comme la taxe foncière des logements, bureaux et commerces, la taxe d'ordures ménagères, les droits de mutation, la TVA, la taxe sur les carburants…"),
    "Taxe de séjour, payée par les touristes et les personnes de passage.",
    paste("Fiscalité reversée et péréquation, versées par l'intercommunalité, d'autres collectivités ou des fonds",
          "nationaux, sans contribuable direct."),
    "Comptes qu'aucun impôt reconnu ne rattache à un type de contribuable."
  ),
  stringsAsFactors = FALSE
)

#' Type de contribuable de chaque impôt du palmarès (par défaut : ménages et
#' entreprises ; « autres collectivités et État » pour un compte inconnu de la
#' fiscalité reversée)
CONTRIBUABLE_IMPOT <- c(
  th = "menages", funeraires = "menages",
  cfe = "entreprises", cvae = "entreprises", tascom = "entreprises", ifer = "entreprises", pylones = "entreprises",
  publicite = "entreprises", droits_place = "entreprises", mobilite = "entreprises", jeux = "entreprises",
  sejour = "visiteurs",
  ac = "collectivites", ac_cvae = "collectivites", dsc = "collectivites", fngir = "collectivites",
  fsrif = "collectivites", fpic = "collectivites", perequation_dmto = "collectivites", perequation = "collectivites",
  grand_paris = "collectivites", reversements = "collectivites", reversements_divers = "collectivites"
)

#' @param id identifiants d'impôts (palmares_impots)
#' @param bloc bloc de chaque impôt
contribuable_impot <- function(id, bloc) {
  t <- unname(CONTRIBUABLE_IMPOT[id])
  inconnu <- startsWith(id, "autre:")
  t[is.na(t) & inconnu] <- ifelse(bloc[is.na(t) & inconnu] == "reversee", "collectivites", "autres")
  t[is.na(t)] <- "mixte"
  t
}

#' Impôt de chaque compte d'après son libellé officiel
#'
#' @param libelle libellés officiels (libelle_compte_73)
#' @return data.frame : id, libelle, icone (libellé officiel et pictogramme
#'   générique quand aucun motif ne correspond)
impot_du_libelle <- function(libelle) {
  res <- lapply(libelle, function(l) {
    for (k in seq_len(nrow(IMPOTS_PALMARES))) {
      if (grepl(IMPOTS_PALMARES$motif[k], l, ignore.case = TRUE, perl = TRUE)) {
        return(IMPOTS_PALMARES[k, c("id", "libelle", "icone")])
      }
    }
    data.frame(id = paste0("autre:", l), libelle = sub(" \\([0-9]+\\)$", "", l), icone = "coins",
               stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, res)
  rownames(res) <- NULL
  res
}

#' Correspondance dispositifs du REI → impôts du palmarès
#' @keywords internal
IMPOTS_REI <- c(TFPB = "tfpb", TFPNB = "tfpnb", CFE = "cfe", TH = "th", THS = "th", THRS = "th",
                THLV = "th", TAFNB = "tfpnb")

#' Lignes REI dont la collectivité est destinataire
#' @keywords internal
rei_destinataire_propre <- function(destinataire, famille) {
  motif <- switch(famille %||% "", communes = "^Commune", gfp = "^GFP", departements = "^D[ée]partement", NULL)
  if (is.null(motif)) return(rep(TRUE, length(destinataire)))
  grepl(motif, destinataire)
}

#' Ventilation du compte « Impôts directs locaux » selon le REI
#'
#' @param montant montant de la balance (compte 73111)
#' @param rei lignes REI de l'exercice (dispositif, produit)
#' @return data.frame : id, montant, note (NULL sans REI utilisable)
ventiler_impots_directs <- function(montant, rei) {
  if (is.null(rei) || nrow(rei) == 0) return(NULL)
  disp <- sub(" .*$", "", toupper(rei$dispositif))
  id <- unname(IMPOTS_REI[disp])
  ok <- !is.na(id) & !is.na(rei$produit) & rei$produit > 0
  if (!any(ok)) return(NULL)
  p <- tapply(rei$produit[ok], id[ok], sum)
  s <- sum(p)
  if (s > montant) {
    # Émis supérieur à l'encaissé : produits ramenés au montant de la balance
    p <- p * montant / s
    return(data.frame(id = names(p), montant = as.numeric(p),
                      note = "Part du compte 73111 au prorata des produits du REI", stringsAsFactors = FALSE))
  }
  res <- data.frame(id = names(p), montant = as.numeric(p),
                    note = "Produit mis en recouvrement (REI), compté dans le compte 73111", stringsAsFactors = FALSE)
  reste <- montant - s
  if (reste > 0.005 * montant) {
    note_reste <- paste("Reste du compte 73111 après les produits du REI (taxe d'habitation, rôles",
                        "supplémentaires, écart entre émis et encaissé)")
    if ("th" %in% res$id) {
      res <- rbind(res, data.frame(id = "autres_directs", montant = reste, note = note_reste))
    } else {
      res <- rbind(res, data.frame(id = "th", montant = reste, note = note_reste))
    }
  }
  res
}

#' Palmarès des impôts et taxes d'un exercice
#'
#' @param lignes résultat de fiscalite_blocs_collectivite() (tous exercices)
#' @param exercice année
#' @param rei lignes REI de la collectivité (rei_collectivite), ou NULL
#' @param famille famille DGFiP : seules les lignes REI dont elle est
#'   destinataire comptent (avant 2021, le REI d'une commune donne aussi la
#'   part départementale de taxe foncière)
#' @return data.frame trié par montant décroissant : id, libelle, icone, bloc,
#'   montant, comptes (codes séparés par des virgules), note ; NULL sans données
palmares_impots <- function(lignes, exercice, rei = NULL, famille = NULL, plans = plans_comptes_73()) {
  if (is.null(lignes)) return(NULL)
  l <- lignes[lignes$exercice == exercice, ]
  if (nrow(l) == 0) return(NULL)
  nomenclature <- l$nomenclature[1]
  l$libelle_officiel <- libelle_compte_73(l$compte, nomenclature, exercice, plans)
  imp <- impot_du_libelle(l$libelle_officiel)
  l$id <- imp$id
  l$note <- NA_character_
  # Compte « Impôts directs locaux » : ventilé selon le REI
  # (« Taxes foncières et d'habitation » jusqu'en 2017) ; en M52, 73111 est la seule taxe foncière
  generique <- which(l$compte == "73111" & sub("A$", "", nomenclature) %in% c("M14", "M57"))
  for (k in generique) {
    r <- if (!is.null(rei)) rei[rei$exercice == exercice & rei_destinataire_propre(rei$destinataire, famille), ]
    v <- ventiler_impots_directs(l$montant[k], r)
    if (is.null(v)) {
      l$id[k] <- "directs_locaux"
      next
    }
    ajout <- l[rep(k, nrow(v)), ]
    ajout$id <- v$id
    ajout$montant <- v$montant
    ajout$note <- v$note
    l <- rbind(l[-k, ], ajout)
  }
  catalogue <- rbind(
    IMPOTS_PALMARES[c("id", "libelle", "icone")],
    data.frame(id = "directs_locaux", libelle = "Impôts directs locaux (taxes foncières, d'habitation, CFE)",
               icone = "maison"),
    unique(imp[startsWith(imp$id, "autre:"), ])
  )
  catalogue <- catalogue[!duplicated(catalogue$id), ]
  ids <- unique(l$id)
  res <- do.call(rbind, lapply(ids, function(id) {
    x <- l[l$id == id, ]
    # Bloc : celui des comptes qui pèsent le plus
    poids <- tapply(abs(x$montant), x$bloc, sum)
    notes <- unique(stats::na.omit(x$note))
    data.frame(id = id, bloc = names(poids)[which.max(poids)], montant = sum(x$montant),
               comptes = paste(sort(unique(x$compte)), collapse = ", "),
               note = if (length(notes)) paste(notes, collapse = " ; ") else NA_character_,
               stringsAsFactors = FALSE)
  }))
  res <- res[round(res$montant) != 0, ]
  if (nrow(res) == 0) return(NULL)
  k <- match(res$id, catalogue$id)
  res$libelle <- catalogue$libelle[k]
  res$icone <- catalogue$icone[k]
  # Taxe d'habitation : résidences secondaires seules depuis 2021
  th <- res$id == "th"
  if (any(th)) {
    res$libelle[th] <- libelle_taxe_habitation(exercice)
    precision <- precision_taxe_habitation(exercice)
    res$note[th] <- ifelse(is.na(res$note[th]), precision, paste(res$note[th], precision, sep = " ; "))
  }
  res$nomenclature <- nomenclature
  res <- res[order(-res$montant), c("id", "libelle", "icone", "bloc", "montant", "comptes", "note", "nomenclature")]
  rownames(res) <- NULL
  res
}

#' Taxe d'habitation perçue par une collectivité, selon l'exercice
#'
#' Depuis 2021, la taxe d'habitation sur les résidences principales n'est
#' plus versée aux collectivités (affectée à l'État en 2021 et 2022, puis
#' supprimée) : il ne reste que la taxe sur les résidences secondaires (avec
#' sa majoration éventuelle) et, si elle est instituée, la taxe sur les
#' logements vacants, au même taux. Jusqu'en 2020, résidences principales et
#' secondaires sont réunies dans les comptes comme dans les fichiers publics.
#' @keywords internal
libelle_taxe_habitation <- function(exercice) {
  if (exercice >= 2021) "Taxe d'habitation sur les résidences secondaires"
  else "Taxe d'habitation (résidences principales et secondaires)"
}

#' @rdname libelle_taxe_habitation
#' @keywords internal
precision_taxe_habitation <- function(exercice) {
  if (exercice >= 2021) {
    paste("Depuis 2021, la taxe d'habitation sur les résidences principales n'est plus perçue par les collectivités,",
          "qui ne gardent que celle des résidences secondaires, avec leur majoration et la taxe sur les logements vacants le cas échéant")
  } else {
    "Jusqu'en 2020, résidences principales et secondaires réunies (les sources publiques ne les séparent pas)"
  }
}

#' Pictogramme d'un impôt (style trait, comme mbl_icon)
#'
#' @param nom nom du pictogramme : ceux de IMPOTS_PALMARES ; à défaut, mbl_icon()
icone_impot <- function(nom) {
  trace_svg <- switch(
    nom,
    maison = '<path d="M3.5 11 12 4l8.5 7"/><path d="M5.5 9.5V20h13V9.5"/><path d="M10 20v-5.5h4V20"/>',
    champ = '<path d="M3 20h18"/><path d="M12 20v-9"/><path d="M12 13c-3 0-5-2-5-5 3 0 5 2 5 5Z"/><path d="M12 11c0-3 2-5 5-5 0 3-2 5-5 5Z"/><path d="M5 20l1.5-4M19 20l-1.5-4"/>',
    canape = '<path d="M5 11V8a2 2 0 0 1 2-2h10a2 2 0 0 1 2 2v3"/><path d="M3 13a2 2 0 0 1 4 0v1h10v-1a2 2 0 0 1 4 0v4H3Z"/><path d="M5 17v2M19 17v2"/>',
    usine = '<path d="M3 20V10l5 3V10l5 3V10l5 3V4h3v16Z"/><path d="M7 17h2M12 17h2"/>',
    pylone = '<path d="M12 3 7 21M12 3l5 18"/><path d="M5 8h14M7 13h10"/><path d="M8.5 16.5 15 21M15.5 16.5 9 21"/>',
    carburant = '<path d="M5 20V5a1 1 0 0 1 1-1h7a1 1 0 0 1 1 1v15"/><path d="M4 20h11"/><path d="M7 8h5"/><path d="M14 10h2a1.5 1.5 0 0 1 1.5 1.5V16a1.5 1.5 0 0 0 3 0V8l-2.5-2.5"/>',
    feu = '<rect x="8" y="3" width="8" height="15" rx="2"/><circle cx="12" cy="7" r="1.3"/><circle cx="12" cy="10.5" r="1.3"/><circle cx="12" cy="14" r="1.3"/><path d="M12 18v3"/>',
    echange = '<path d="M4 8h14"/><path d="M15 5l3 3-3 3"/><path d="M20 16H6"/><path d="M9 13l-3 3 3 3"/>',
    poubelle = '<path d="M4.5 7h15"/><path d="M9.5 7V4.5h5V7"/><path d="M6.5 7l1 13h9l1-13"/><path d="M10.5 11v5.5M13.5 11v5.5"/>',
    balai = '<path d="M14 3 10 12"/><path d="M6.5 11.5 13 14l-1.5 7c-3-.5-6-2.5-7.5-5Z"/><path d="M8 16l-1 2.5M10.5 17l-.5 3"/>',
    valise = '<rect x="4" y="7" width="16" height="12" rx="2"/><path d="M9 7V5a1 1 0 0 1 1-1h4a1 1 0 0 1 1 1v2"/><path d="M8 7v12M16 7v12"/>',
    eclair = '<path d="M13 3 5 13.5h6L10 21l8-10.5h-6Z"/>',
    voiture = '<path d="M5 16V12l1.8-4.5A2 2 0 0 1 8.7 6h6.6a2 2 0 0 1 1.9 1.5L19 12v4"/><path d="M3.5 16h17v2.5h-17Z"/><path d="M5 12h14"/><circle cx="8" cy="14" r=".6"/><circle cx="16" cy="14" r=".6"/>',
    parking = '<rect x="4" y="4" width="16" height="16" rx="3"/><path d="M10 16.5v-9h2.8a2.6 2.6 0 0 1 0 5.2H10"/>',
    panneau = '<rect x="3" y="4" width="18" height="10" rx="1.5"/><path d="M8 14v7M16 14v7"/><path d="M6.5 8h7M6.5 10.5h4.5"/>',
    vague = '<path d="M3 9c2 0 2-1.5 4.5-1.5S9.5 9 12 9s2-1.5 4.5-1.5S18.5 9 21 9"/><path d="M3 14c2 0 2-1.5 4.5-1.5S9.5 14 12 14s2-1.5 4.5-1.5S18.5 14 21 14"/><path d="M3 19c2 0 2-1.5 4.5-1.5S9.5 19 12 19s2-1.5 4.5-1.5S18.5 19 21 19"/>',
    de = '<rect x="4" y="4" width="16" height="16" rx="3"/><circle cx="8.5" cy="8.5" r="1"/><circle cx="15.5" cy="15.5" r="1"/><circle cx="12" cy="12" r="1"/><circle cx="15.5" cy="8.5" r="1"/><circle cx="8.5" cy="15.5" r="1"/>',
    stele = '<path d="M7 20V9a5 5 0 0 1 10 0v11"/><path d="M5 20h14"/><path d="M12 9v6M9.5 11.5h5"/>',
    NULL
  )
  if (is.null(trace_svg)) return(mbl_icon(nom))
  shiny::HTML(paste0('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" ',
                     'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">', trace_svg, '</svg>'))
}
