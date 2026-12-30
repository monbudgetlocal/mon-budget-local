# Ensemble des agrégats publiés par l'OFGL (bases consolidées
# ofgl-base-communes, -gfp, -departements, -regions), pour le catalogue de
# l'explorateur et les moyennes de strate.
#
# Treize agrégats sont recalculés depuis la balance DGFiP (définitions OFGL
# reproduites au centime, R/agregats_financiers.R) : ils gardent leur
# identifiant historique (rrf, drf…) et leur fiche du catalogue. Les autres
# sont repris tels quels de l'OFGL (source « agrégats OFGL »). Certains ne
# concernent qu'un type de collectivité (DMTO, RSA… pour les départements) :
# sans valeur, ils sont grisés dans l'explorateur.

agregat_ofgl <- function(agregat, id, famille, libelle, aide) {
  data.frame(agregat = agregat, id = id, famille = famille, libelle = libelle, aide = aide, stringsAsFactors = FALSE)
}

AGREGATS_OFGL <- rbind(
  # Recalculés depuis la balance DGFiP (identifiants historiques)
  agregat_ofgl("Recettes de fonctionnement", "rrf", "Fonctionnement", "Recettes de fonctionnement", ""),
  agregat_ofgl("Dépenses de fonctionnement", "drf", "Fonctionnement", "Dépenses de fonctionnement", ""),
  agregat_ofgl("Epargne brute", "epargne_brute", "Fonctionnement", "Épargne brute", ""),
  agregat_ofgl("Epargne de gestion", "epargne_gestion", "Fonctionnement", "Épargne de gestion", ""),
  agregat_ofgl("Frais de personnel", "personnel", "Fonctionnement", "Dépenses de personnel", ""),
  agregat_ofgl("Dotation globale de fonctionnement", "dgf", "Fonctionnement", "Dotation globale de fonctionnement", ""),
  agregat_ofgl("Charges financières", "interets", "Dette", "Intérêts de la dette", ""),
  agregat_ofgl("Emprunts hors GAD", "emprunts", "Dette", "Nouveaux emprunts", ""),
  agregat_ofgl("Impôts et taxes", "impots_taxes", "Fonctionnement", "Impôts et taxes", ""),
  agregat_ofgl("Dépenses d'équipement", "depenses_equipement", "Investissement", "Dépenses d'équipement", ""),
  agregat_ofgl("Subventions d'équipement versées", "subventions_equipement", "Investissement", "Subventions d'équipement versées", ""),
  agregat_ofgl("Encours de dette", "encours_dette", "Dette", "Encours de la dette", ""),
  agregat_ofgl("Remboursements d'emprunts hors GAD", "capital_rembourse", "Dette", "Capital remboursé", ""),
  # Équivalents déjà calculés par l'application (non repris)
  agregat_ofgl("Epargne nette", "epargne_nette", "Fonctionnement", "Épargne nette", ""),
  agregat_ofgl("Annuité de la dette", "annuite", "Dette", "Annuité de la dette", ""),
  agregat_ofgl("Flux net de dette", "flux_net_dette", "Dette", "Endettement net", ""),

  # Fonctionnement
  agregat_ofgl("Achats et charges externes", "ofgl_achats", "Fonctionnement", "Achats et charges externes",
               "Fournitures, énergie, contrats de prestations, locations, entretien (comptes 60 à 62, hors personnel)."),
  agregat_ofgl("Dépenses d'intervention", "ofgl_interventions", "Fonctionnement", "Dépenses d'intervention",
               "Aides, subventions et contributions versées à des tiers (associations, ménages, autres organismes publics)."),
  agregat_ofgl("Subventions aux personnes de droit privé", "ofgl_subventions_privees", "Fonctionnement",
               "Subventions aux associations et personnes de droit privé",
               "Subventions de fonctionnement versées aux associations et autres organismes privés."),
  agregat_ofgl("Contributions aux SDIS", "ofgl_sdis", "Fonctionnement", "Contribution au service d'incendie et de secours (SDIS)",
               "Contribution obligatoire au financement du service départemental d'incendie et de secours."),
  agregat_ofgl("Frais d'hébergement", "ofgl_hebergement", "Action sociale (départements)", "Frais d'hébergement",
               "Hébergement des personnes âgées, des personnes handicapées et des enfants confiés à l'aide sociale."),
  agregat_ofgl("Autres dépenses de fonctionnement", "ofgl_autres_drf", "Fonctionnement", "Autres dépenses de fonctionnement",
               "Dépenses de fonctionnement qui ne relèvent d'aucun autre agrégat de l'OFGL."),
  agregat_ofgl("Ventes de biens et services", "ofgl_ventes", "Fonctionnement", "Ventes de biens et services",
               "Recettes tirées des services rendus aux usagers : cantines, crèches, piscines, stationnement, locations…"),
  agregat_ofgl("Autres recettes de fonctionnement", "ofgl_autres_rrf", "Fonctionnement", "Autres recettes de fonctionnement",
               "Recettes de fonctionnement qui ne relèvent d'aucun autre agrégat de l'OFGL."),
  agregat_ofgl("Travaux en régie", "ofgl_travaux_regie", "Fonctionnement", "Travaux en régie",
               "Travaux réalisés par le personnel de la collectivité pour ses propres équipements."),
  agregat_ofgl("Epargne brute avant travaux en régie", "ofgl_epargne_avant_regie", "Fonctionnement",
               "Épargne brute avant travaux en régie", "Épargne brute calculée sans tenir compte des travaux en régie."),

  # Action sociale (départements)
  agregat_ofgl("Allocations RSA", "ofgl_rsa", "Action sociale (départements)", "Revenu de solidarité active (RSA)",
               "Allocations du RSA versées par le département."),
  agregat_ofgl("Allocations APA", "ofgl_apa", "Action sociale (départements)", "Allocation personnalisée d'autonomie (APA)",
               "Allocations versées aux personnes âgées en perte d'autonomie."),
  agregat_ofgl("Allocations PCH", "ofgl_pch", "Action sociale (départements)", "Prestation de compensation du handicap (PCH)",
               "Allocations versées aux personnes handicapées."),

  # Fiscalité et dotations
  agregat_ofgl("Impôts locaux", "ofgl_impots_locaux", "Fiscalité et dotations", "Impôts locaux",
               "Impôts dont la collectivité vote le taux ou perçoit le produit sur son territoire : taxes foncières, taxe d'habitation sur les résidences secondaires, CFE…"),
  agregat_ofgl("Autres impôts et taxes", "ofgl_autres_impots", "Fiscalité et dotations", "Autres impôts et taxes",
               "Impôts et taxes autres que les impôts locaux et les fractions d'impôts nationaux."),
  agregat_ofgl("Fiscalité reversée", "ofgl_fiscalite_reversee", "Fiscalité et dotations", "Fiscalité reversée",
               "Attributions de compensation et dotations de solidarité versées entre intercommunalité et communes, fonds de péréquation."),
  agregat_ofgl("TVA", "ofgl_tva", "Fiscalité et dotations", "Fraction de TVA",
               "Part de la TVA nationale attribuée en compensation d'impôts supprimés (taxe d'habitation, CVAE…)."),
  agregat_ofgl("TICPE", "ofgl_ticpe", "Fiscalité et dotations", "Taxe sur les carburants (TICPE)",
               "Fraction de la taxe intérieure de consommation sur les produits énergétiques."),
  agregat_ofgl("TSCA", "ofgl_tsca", "Fiscalité et dotations", "Taxe sur les conventions d'assurance (TSCA)",
               "Fraction de la taxe sur les contrats d'assurance."),
  agregat_ofgl("DMTO avant péreq.", "ofgl_dmto_avant", "Fiscalité et dotations", "Droits de mutation (DMTO) avant péréquation",
               "« Frais de notaire » perçus sur les ventes immobilières, avant les fonds de péréquation."),
  agregat_ofgl("DMTO après péreq.", "ofgl_dmto_apres", "Fiscalité et dotations", "Droits de mutation (DMTO) après péréquation",
               "Droits de mutation, une fois déduits les prélèvements et ajoutées les attributions des fonds de péréquation."),
  agregat_ofgl("Prélèvement fonds de péreq. DMTO", "ofgl_dmto_prelevement", "Fiscalité et dotations",
               "Prélèvement au titre de la péréquation des DMTO", "Part des droits de mutation reversée aux fonds de péréquation."),
  agregat_ofgl("Attribution fonds de péreq. DMTO", "ofgl_dmto_attribution", "Fiscalité et dotations",
               "Attribution des fonds de péréquation des DMTO", "Sommes reçues des fonds de péréquation des droits de mutation."),
  agregat_ofgl("Cartes grises", "ofgl_cartes_grises", "Fiscalité et dotations", "Taxe sur les cartes grises",
               "Taxe régionale sur les certificats d'immatriculation des véhicules."),
  agregat_ofgl("Taxe d'enlévement des ordures ménagères", "ofgl_teom", "Fiscalité et dotations",
               "Taxe d'enlèvement des ordures ménagères (TEOM)", "Taxe finançant la collecte et le traitement des déchets."),
  agregat_ofgl("Versement transport", "ofgl_versement_mobilite", "Fiscalité et dotations", "Versement mobilité",
               "Contribution des employeurs au financement des transports en commun."),
  agregat_ofgl("Péréquations et compensations fiscales", "ofgl_perequations", "Fiscalité et dotations",
               "Péréquations et compensations fiscales", "Compensations d'exonérations versées par l'État et fonds de péréquation."),
  agregat_ofgl("Concours de l'Etat", "ofgl_concours_etat", "Fiscalité et dotations", "Concours financiers de l'État",
               "Dotations et compensations versées par l'État."),
  agregat_ofgl("Autres dotations de fonctionnement", "ofgl_autres_dotations", "Fiscalité et dotations",
               "Autres dotations de fonctionnement", "Dotations de fonctionnement autres que la DGF."),
  agregat_ofgl("CNSA", "ofgl_cnsa", "Fiscalité et dotations", "Concours de la CNSA",
               "Concours de la Caisse nationale de solidarité pour l'autonomie (APA, PCH…)."),
  agregat_ofgl("FMDI", "ofgl_fmdi", "Fiscalité et dotations", "Fonds de mobilisation pour l'insertion (FMDI)",
               "Fonds versé par l'État aux départements au titre du RSA."),
  agregat_ofgl("DDEC", "ofgl_ddec", "Fiscalité et dotations", "Dotation d'équipement des collèges (DDEC)",
               "Dotation de l'État aux départements pour l'investissement dans les collèges."),
  agregat_ofgl("DRES", "ofgl_dres", "Fiscalité et dotations", "Dotation d'équipement scolaire (DRES)",
               "Dotation de l'État aux régions pour l'investissement dans les lycées."),

  # Investissement
  agregat_ofgl("Dépenses d'investissement", "ofgl_dri", "Investissement", "Dépenses d'investissement (y compris dette)",
               "Toutes les dépenses d'investissement, remboursement du capital de la dette compris."),
  agregat_ofgl("Dépenses d'investissement hors remb", "ofgl_dri_hors_remb", "Investissement",
               "Dépenses d'investissement hors remboursement de la dette",
               "Équipement, subventions versées et autres dépenses d'investissement, sans le remboursement du capital."),
  agregat_ofgl("Autres dépenses d'investissement", "ofgl_autres_dri", "Investissement", "Autres dépenses d'investissement",
               "Dépenses d'investissement autres que l'équipement, les subventions et la dette (prêts, participations…)."),
  agregat_ofgl("Recettes d'investissement", "ofgl_rri", "Investissement", "Recettes d'investissement (y compris emprunts)",
               "Toutes les recettes d'investissement, emprunts compris."),
  agregat_ofgl("Recettes d'investissement hors emprunts", "ofgl_rri_hors_emprunts", "Investissement",
               "Recettes d'investissement hors emprunts", "Subventions reçues, FCTVA, cessions et autres recettes, sans les emprunts."),
  agregat_ofgl("Subventions reçues et participations", "ofgl_subventions_recues", "Investissement",
               "Subventions d'investissement reçues", "Subventions et participations reçues pour financer des investissements."),
  agregat_ofgl("FCTVA", "ofgl_fctva", "Investissement", "Fonds de compensation de la TVA (FCTVA)",
               "Remboursement par l'État d'une partie de la TVA payée sur les investissements."),
  agregat_ofgl("Autres dotations et subventions", "ofgl_autres_dotations_inv", "Investissement",
               "Autres dotations et subventions d'investissement", "Dotations d'investissement autres que le FCTVA."),
  agregat_ofgl("Produit des cessions d'immobilisations", "ofgl_cessions", "Investissement", "Ventes de biens (cessions)",
               "Produit des ventes de terrains, bâtiments et autres biens de la collectivité."),
  agregat_ofgl("Autres recettes d'investissement", "ofgl_autres_rri", "Investissement", "Autres recettes d'investissement",
               "Recettes d'investissement qui ne relèvent d'aucun autre agrégat de l'OFGL."),

  # Dette
  agregat_ofgl("Encours de dette - Dettes bancaires et assimilées", "ofgl_encours_bancaire", "Dette",
               "Encours de la dette bancaire", "Part de l'encours constituée d'emprunts bancaires et assimilés."),
  agregat_ofgl("Encours de dette - Dépôts et cautionnements reçus", "ofgl_encours_depots", "Dette",
               "Encours des dépôts et cautionnements reçus", "Part de l'encours constituée de dépôts et cautionnements reçus."),
  agregat_ofgl("Crédits de trésorerie", "ofgl_credits_tresorerie", "Dette", "Crédits de trésorerie",
               "Mouvements des lignes de trésorerie et crédits de court terme."),
  agregat_ofgl("Fonds de soutien aux emprunts à risque", "ofgl_fonds_soutien", "Dette", "Fonds de soutien aux emprunts à risque",
               "Aide de l'État pour sortir des emprunts structurés dits « toxiques »."),

  # Équilibre et trésorerie
  agregat_ofgl("Recettes totales", "ofgl_recettes_totales", "Équilibre et trésorerie", "Recettes totales",
               "Recettes de fonctionnement et d'investissement, emprunts compris."),
  agregat_ofgl("Recettes totales hors emprunts", "ofgl_recettes_hors_emprunts", "Équilibre et trésorerie",
               "Recettes totales hors emprunts", "Recettes de fonctionnement et d'investissement, sans les emprunts."),
  agregat_ofgl("Dépenses totales", "ofgl_depenses_totales", "Équilibre et trésorerie", "Dépenses totales",
               "Dépenses de fonctionnement et d'investissement, remboursement de la dette compris."),
  agregat_ofgl("Dépenses totales hors remb", "ofgl_depenses_hors_remb", "Équilibre et trésorerie",
               "Dépenses totales hors remboursement de la dette", "Dépenses de fonctionnement et d'investissement, sans le remboursement du capital."),
  agregat_ofgl("Capacité ou besoin de financement", "ofgl_capacite_financement", "Équilibre et trésorerie",
               "Capacité ou besoin de financement",
               "Recettes hors emprunts moins dépenses hors remboursement : positif, la collectivité peut se désendetter ; négatif, elle doit emprunter ou puiser dans ses réserves."),
  agregat_ofgl("Variation du fonds de roulement", "ofgl_variation_fdr", "Équilibre et trésorerie", "Variation du fonds de roulement",
               "Résultat de l'année, toutes sections confondues : il augmente ou diminue les réserves."),
  agregat_ofgl("Fonds de roulement", "ofgl_fonds_roulement", "Équilibre et trésorerie", "Fonds de roulement",
               "Réserves accumulées au fil des exercices."),
  agregat_ofgl("Dépôts au Trésor", "ofgl_depots_tresor", "Équilibre et trésorerie", "Trésorerie déposée au Trésor",
               "Disponibilités de la collectivité sur son compte au Trésor public, en fin d'année.")
)

# Agrégats repris tels quels de l'OFGL (les autres sont recalculés ou déjà calculés)
AGREGATS_OFGL_SEULS <- AGREGATS_OFGL[startsWith(AGREGATS_OFGL$id, "ofgl_"), ]

#' Agrégats OFGL d'une collectivité, tous exercices (budget principal),
#' tirés des montants publiés gardés en cache (agregats_publies_ofgl())
#'
#' @return data.frame exercice, puis une colonne par identifiant de
#'   AGREGATS_OFGL_SEULS (montants en euros) ; NULL sans données
agregats_ofgl_collectivite <- function(siren, famille, dossier_cache = file.path("cache", "ofgl")) {
  def <- STRATES_OFGL[[famille]]
  if (is.null(def)) return(NULL)
  lignes <- agregats_publies_ofgl(siren, list(base = famille), dossier_cache)
  if (is.null(lignes) || nrow(lignes) == 0) return(NULL)
  res <- data.frame(exercice = sort(unique(lignes$exercice)))
  for (i in seq_len(nrow(AGREGATS_OFGL_SEULS))) {
    x <- lignes[lignes$agregat == AGREGATS_OFGL_SEULS$agregat[i], ]
    res[[AGREGATS_OFGL_SEULS$id[i]]] <- x$montant[match(res$exercice, x$exercice)]
  }
  res
}

#' Ajoute aux indicateurs de la collectivité les agrégats repris de l'OFGL
ajouter_agregats_ofgl <- function(ind, agregats) {
  if (is.null(ind) || is.null(agregats) || nrow(agregats) == 0) return(ind)
  for (id in setdiff(names(agregats), "exercice")) {
    ind[[id]] <- agregats[[id]][match(ind$exercice, agregats$exercice)]
  }
  ind
}

#' Fiches de catalogue des agrégats repris de l'OFGL
variables_ofgl <- function() {
  fiches <- lapply(seq_len(nrow(AGREGATS_OFGL_SEULS)), function(i) {
    a <- AGREGATS_OFGL_SEULS[i, ]
    f <- variable_catalogue(a$id, a$famille, a$libelle, paste(a$aide, sprintf("Agrégat OFGL « %s ».", a$agregat)))
    f$source <- "OFGL"
    f
  })
  stats::setNames(fiches, AGREGATS_OFGL_SEULS$id)
}
