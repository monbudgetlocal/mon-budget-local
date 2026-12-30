# Sous-fonctions (deux premiers chiffres du code fonction), par nomenclature.
#
# Chaque code porte deux libellés :
#   - officiel : celui de l'instruction budgétaire et comptable (traçabilité,
#     info-bulles, mode pro) ;
#   - citoyen  : formulation sans jargon pour le mode citoyen (identique à
#     l'officiel quand celui-ci est déjà clair).
#
# Sources (DGCL, collectivites-locales.gouv.fr) :
#   M57 : tome II, mise à jour 2025, titre 4 « codification fonctionnelle » ;
#   M14 : tome I au 1er janvier 2023, présentation de la nomenclature fonctionnelle ;
#   M52 : tome I au 1er janvier 2023 ;
#   M71 : tome I au 1er janvier 2023.
# Les codes « Plan de relance (crise sanitaire) » ont été ouverts en 2020-2021.
#
# Une ligne par code : "code | libellé officiel | libellé citoyen (facultatif)".

table_sous_fonctions <- function(...) {
  lignes <- strsplit(c(...), "\\s*\\|\\s*")
  data.frame(
    code = vapply(lignes, function(l) trimws(l[1]), ""),
    officiel = vapply(lignes, function(l) trimws(l[2]), ""),
    citoyen = vapply(lignes, function(l) trimws(if (length(l) >= 3) l[3] else l[2]), ""),
    stringsAsFactors = FALSE
  )
}

RELANCE <- "Plan de relance (crise sanitaire) | Plan de relance (crise sanitaire)"

SOUS_FONCTIONS <- list(
  M57 = table_sous_fonctions(
    "01 | Opérations non ventilables | Non réparti par domaine (impôts, dotations, dette)",
    "02 | Administration générale | Administration générale et services communs",
    "03 | Conseils | Assemblées élues et conseils",
    "04 | Coopération décentralisée et actions interrégionales, européennes et internationales | Coopération et actions internationales",
    "05 | Gestion des fonds européens | Fonds européens gérés pour d'autres bénéficiaires",
    "10 | Services communs | Sécurité : dépenses communes",
    "11 | Police, sécurité, justice",
    "12 | Incendie et secours | Pompiers, incendie et secours",
    "13 | Hygiène et salubrité publique",
    "18 | Autres interventions de protection des personnes et des biens | Autres actions de protection",
    "20 | Services communs | Enseignement : dépenses communes",
    "21 | Enseignement du premier degré | Écoles maternelles et élémentaires",
    "22 | Enseignement du second degré | Collèges et lycées",
    "23 | Enseignement supérieur | Universités et enseignement supérieur",
    "24 | Cités scolaires",
    "25 | Formation professionnelle",
    "26 | Apprentissage",
    "27 | Formation sanitaire et sociale",
    "28 | Autres services périscolaires et annexes | Cantine, sport et médecine scolaires, classes de découverte",
    "29 | Sécurité | Sécurité des établissements scolaires",
    "30 | Services communs | Culture, sport, jeunesse : dépenses communes",
    "31 | Culture | Culture (musées, bibliothèques, spectacles, patrimoine)",
    "32 | Sports (autres que scolaires) | Sport (équipements, clubs, manifestations)",
    "33 | Jeunesse (action socio-éducative…) et loisirs | Jeunesse et loisirs (centres de loisirs, colonies)",
    "34 | Vie sociale et citoyenne | Vie associative, citoyenneté, égalité femmes-hommes",
    "39 | Sécurité | Sécurité des équipements culturels et sportifs",
    "40 | Services communs | Santé et action sociale : dépenses communes",
    "41 | Santé | Santé (PMI, prévention, centres de santé)",
    "42 | Action sociale | Action sociale (familles, petite enfance, âgés, handicap)",
    "43 | APA | Allocation personnalisée d'autonomie (APA)",
    "44 | RSA – régularisations de RMI | RSA et insertion",
    "50 | Services communs | Aménagement : dépenses communes",
    "51 | Aménagement et services urbains | Espaces verts, éclairage public, aménagement urbain",
    "52 | Politique de la ville | Politique de la ville (quartiers prioritaires)",
    "53 | Agglomérations et villes moyennes",
    "54 | Espace rural et autres espaces de développement | Espaces ruraux",
    "55 | Habitat (logement) | Logement",
    "56 | Actions en faveur du littoral | Littoral",
    "57 | Technologies de l'information et de la communication | Numérique (réseaux, fibre)",
    "58 | Autres actions | Réserves foncières et autres aménagements",
    "59 | Sécurité | Sécurité (aménagement)",
    "60 | Services communs | Économie : dépenses communes",
    "61 | Interventions économiques transversales | Aides économiques générales",
    "62 | Structure d'animation et de développement économique | Agences de développement économique",
    "63 | Actions sectorielles | Agriculture, commerce, artisanat, tourisme",
    "64 | Rayonnement et attractivité du territoire | Attractivité et rayonnement",
    "65 | Insertion économique et économie sociale et solidaire | Insertion par l'emploi, économie sociale et solidaire",
    "66 | Maintien et développement des services publics | Maintien des services publics",
    "67 | Recherche et innovation",
    "68 | Autres actions | Autres actions économiques",
    "70 | Services communs | Environnement : dépenses communes",
    "71 | Actions transversales | Environnement : actions générales",
    "72 | Actions en matière des déchets et de propreté urbaine | Déchets et propreté",
    "73 | Actions en matière de gestion des eaux | Eau, assainissement, inondations",
    "74 | Politique de l'air | Qualité de l'air",
    "75 | Politique de l'énergie | Énergie (réseaux de chaleur, solaire, éolien…)",
    "76 | Préservation du patrimoine naturel et gestion des risques technologiques | Nature et risques",
    "77 | Environnement des infrastructures de transport | Environnement des routes et voies",
    "78 | Autres actions | Autres actions environnementales",
    "80 | Services communs | Transports : dépenses communes",
    "81 | Transports scolaires",
    "82 | Transports publics de voyageurs | Transports en commun",
    "83 | Transport de marchandises",
    "84 | Voirie | Routes et rues",
    "85 | Infrastructures | Gares, ports et aéroports",
    "86 | Liaisons multimodales | Pôles d'échanges",
    "87 | Circulations douces | Vélo et marche",
    "89 | Sécurité | Sécurité des transports"
  ),
  M14 = table_sous_fonctions(
    "01 | Opérations non ventilables | Non réparti par domaine (impôts, dotations, dette)",
    "02 | Administration générale | Administration générale et services communs",
    "03 | Justice",
    "04 | Coopération décentralisée, actions européennes et internationales | Coopération et actions internationales",
    "11 | Sécurité intérieure | Police, pompiers et sécurité",
    "12 | Hygiène et salubrité publique",
    "20 | Services communs | Enseignement : dépenses communes",
    "21 | Enseignement primaire | Écoles maternelles et élémentaires",
    "22 | Enseignement du deuxième degré | Collèges et lycées",
    "23 | Enseignement supérieur | Universités et enseignement supérieur",
    "24 | Formation continue",
    "25 | Services annexes de l'enseignement | Cantine, transport et médecine scolaires",
    "30 | Services communs | Culture : dépenses communes",
    "31 | Expression artistique | Spectacles, musique, arts",
    "32 | Conservation et diffusion des patrimoines | Musées, bibliothèques, patrimoine",
    "33 | Action culturelle",
    "40 | Services communs | Sport et jeunesse : dépenses communes",
    "41 | Sports | Sport (équipements, clubs, manifestations)",
    "42 | Jeunesse | Jeunesse et loisirs",
    "51 | Santé",
    "52 | Interventions sociales | Action sociale (handicap, enfance, personnes en difficulté)",
    "60 | Services communs | Famille : dépenses communes",
    "61 | Services en faveur des personnes âgées | Personnes âgées",
    "62 | Actions en faveur de la maternité | Maternité",
    "63 | Aides à la famille",
    "64 | Crèches et garderies",
    "70 | Services communs | Logement : dépenses communes",
    "71 | Parc privé de la ville | Logements de la ville",
    "72 | Aide au secteur locatif | Aide au logement locatif",
    "73 | Aide à l'accession à la propriété",
    "81 | Services urbains | Eau, propreté, éclairage et services urbains",
    "82 | Aménagement urbain | Voirie, espaces verts et aménagement urbain",
    "83 | Environnement",
    "90 | Interventions économiques | Aides aux entreprises",
    "91 | Foires et marchés",
    "92 | Aides à l'agriculture et aux industries agro-alimentaires | Agriculture",
    "93 | Aides à l'énergie, aux industries manufacturières et au bâtiment et travaux publics | Industrie, énergie et BTP",
    "94 | Aides au commerce et aux services marchands | Commerce",
    "95 | Aides au tourisme | Tourisme",
    "96 | Aides aux services publics | Maintien des services publics"
  ),
  M52 = table_sous_fonctions(
    "01 | Opérations non ventilables | Non réparti par domaine (impôts, dotations, dette)",
    "02 | Administration générale | Administration générale et services communs",
    "04 | Coopération décentralisée, actions européennes et internationales | Coopération et actions internationales",
    paste("05 |", RELANCE),
    "10 | Services communs | Sécurité : dépenses communes",
    "11 | Gendarmerie",
    "12 | Incendie et secours | Pompiers, incendie et secours",
    paste("13 |", RELANCE),
    "18 | Autres interventions de protection des personnes et des biens | Autres actions de protection",
    "20 | Services communs | Enseignement : dépenses communes",
    "21 | Enseignement du premier degré | Écoles maternelles et élémentaires",
    "22 | Enseignement du deuxième degré | Collèges",
    "23 | Enseignement supérieur | Universités et enseignement supérieur",
    "24 | Formation professionnelle et apprentissage",
    paste("25 |", RELANCE),
    "28 | Autres services périscolaires et annexes | Cantine, transport et médecine scolaires",
    "30 | Services communs | Culture, sport, jeunesse : dépenses communes",
    "31 | Culture",
    "32 | Sports | Sport",
    "33 | Jeunesse (action socio-éducative…) et loisirs | Jeunesse et loisirs",
    paste("34 |", RELANCE),
    "40 | Services communs | Santé : dépenses communes",
    "41 | PMI et planification familiale | Protection maternelle et infantile (PMI)",
    "42 | Prévention et éducation pour la santé | Prévention santé",
    paste("43 |", RELANCE),
    "48 | Autres actions | Autres actions de santé",
    "50 | Services communs | Action sociale : dépenses communes",
    "51 | Famille et enfance | Familles et protection de l'enfance",
    "52 | Personnes handicapées",
    "53 | Personnes âgées",
    "54 | Revenu minimum d'insertion | RMI (ancien revenu minimum)",
    "55 | Personnes dépendantes (APA) | Allocation personnalisée d'autonomie (APA)",
    "56 | Revenu de solidarité active | RSA et insertion",
    paste("57 |", RELANCE),
    "58 | Autres interventions sociales | Autres aides sociales",
    "60 | Services communs | Réseaux : dépenses communes",
    "61 | Eaux et assainissement | Eau et assainissement",
    "62 | Routes et voirie | Routes départementales",
    "63 | Infrastructures ferroviaires et aéroportuaires | Voies ferrées et aéroports",
    "64 | Infrastructures fluviales, maritimes et portuaires | Ports et voies d'eau",
    paste("65 |", RELANCE),
    "68 | Autres réseaux",
    "70 | Services communs | Aménagement : dépenses communes",
    "71 | Aménagement et développement urbain | Aménagement urbain",
    "72 | Logement",
    "73 | Environnement",
    "74 | Aménagement et développement rural | Aménagement rural (contrats ruraux, aides aux communes)",
    paste("75 |", RELANCE),
    "80 | Services communs | Transports : dépenses communes",
    "81 | Transports scolaires",
    "82 | Transports publics de voyageurs | Transports en commun",
    paste("83 |", RELANCE),
    "88 | Autres | Autres transports",
    "90 | Services communs | Économie : dépenses communes",
    "91 | Structures d'animation et de développement économique | Agences de développement économique",
    "92 | Agriculture et pêche",
    "93 | Industrie, artisanat et commerce",
    "94 | Développement touristique | Tourisme",
    "95 | Maintien et développement des services publics non départementaux | Maintien des services publics",
    paste("96 |", RELANCE)
  ),
  M71 = table_sous_fonctions(
    "01 | Opérations non ventilables | Non réparti par domaine (impôts, dotations, dette)",
    "02 | Administration générale | Administration générale et services communs",
    "03 | Sécurité",
    "04 | Actions européennes et internationales | Coopération et actions internationales",
    paste("05 |", RELANCE),
    "10 | Services communs | Formation : dépenses communes",
    "11 | Formation professionnelle",
    "12 | Apprentissage",
    "13 | Formation sanitaire et sociale",
    paste("14 |", RELANCE),
    "20 | Services communs | Enseignement : dépenses communes",
    "21 | Enseignement du premier degré | Écoles maternelles et élémentaires",
    "22 | Enseignement du deuxième degré | Lycées",
    "23 | Enseignement supérieur | Universités et enseignement supérieur",
    paste("24 |", RELANCE),
    "27 | Sécurité | Sécurité des établissements scolaires",
    "28 | Autres services périscolaires et annexes | Restauration et services annexes des lycées",
    "30 | Services communs | Culture, sport, loisirs : dépenses communes",
    "31 | Culture",
    "32 | Sports | Sport",
    "33 | Loisirs",
    paste("34 |", RELANCE),
    "40 | Services communs | Santé et action sociale : dépenses communes",
    "41 | Santé",
    "42 | Action sociale",
    paste("43 |", RELANCE),
    "47 | Sécurité alimentaire",
    "50 | Services communs | Aménagement : dépenses communes",
    "51 | Politique de la ville | Politique de la ville (quartiers prioritaires)",
    "52 | Agglomérations et villes moyennes",
    "53 | Espace rural et autres espaces de développement | Espaces ruraux",
    "54 | Habitat (logement) | Logement",
    "55 | Actions en faveur du littoral | Littoral",
    "56 | Technologies de l'information et de la communication | Numérique (réseaux, fibre)",
    "57 | Sécurité | Sécurité (aménagement)",
    "58 | Autres actions | Autres aménagements",
    paste("59 |", RELANCE),
    "61 | FSE | Fonds social européen (FSE)",
    "62 | FEDER | Fonds européen de développement régional (FEDER)",
    "63 | Autres | Autres fonds européens",
    paste("64 |", RELANCE),
    "70 | Services communs | Environnement : dépenses communes",
    "71 | Actions transversales | Environnement : actions générales",
    "72 | Actions en matière des déchets | Déchets",
    "73 | Politique de l'air | Qualité de l'air",
    "74 | Politique de l'eau | Eau",
    "75 | Politique de l'énergie | Énergie",
    "76 | Patrimoine naturel | Nature et biodiversité",
    "77 | Environnement des infrastructures de transport | Environnement des routes et voies",
    "78 | Autres actions | Autres actions environnementales",
    paste("79 |", RELANCE),
    "80 | Services communs | Transports : dépenses communes",
    "81 | Transports en commun de voyageurs | Trains régionaux et transports en commun",
    "82 | Routes et voirie | Routes",
    paste("83 |", RELANCE),
    "87 | Sécurité | Sécurité des transports",
    "88 | Autres | Autres transports",
    "90 | Services communs | Économie : dépenses communes",
    "91 | Interventions économiques transversales | Aides aux entreprises",
    "92 | Recherche et innovation",
    "93 | Agriculture, pêche, agro-industrie | Agriculture et pêche",
    "94 | Industrie, artisanat, commerce et autres services | Industrie, artisanat, commerce",
    "95 | Tourisme et thermalisme | Tourisme",
    paste("96 |", RELANCE)
  )
)

#' Libellé d'une sous-fonction selon la nomenclature
#'
#' @param code sous-fonction à deux chiffres ("01", "21"…)
#' @param nomenclature "M57", "M14"… (préfixe : M57 abrégée compte aussi)
#' @param type "citoyen" ou "officiel"
#' @return libellé ; à défaut « Sous-fonction NN » (officiel) ou
#'   « <fonction> : autres actions » (citoyen)
libelle_sous_fonction <- function(code, nomenclature, type = c("citoyen", "officiel")) {
  type <- match.arg(type)
  famille <- substr(nomenclature, 1, 3)
  res <- mapply(function(c, f) {
    t <- SOUS_FONCTIONS[[f]]
    i <- if (is.null(t)) NA else match(c, t$code)
    if (!is.na(i)) return(t[[type]][i])
    if (type == "officiel") return(paste("Sous-fonction", c))
    paste(libelle_fonction(substr(c, 1, 1), f), ": autres actions")
  }, code, ifelse(is.na(famille), "", famille), USE.NAMES = FALSE)
  as.character(res)
}

#' Code fonction décodé des chapitres de la présentation fonctionnelle
#'
#' Les régions (M71 puis M57) publient dans le champ « fonction » le
#' chapitre fonctionnel suivi de la fonction : 90 + fonction pour
#' l'investissement ventilé (« 90222 » = lycées publics), 93 + fonction pour
#' le fonctionnement ventilé (« 93222 »), et 92x / 94x pour les opérations
#' non ventilées (impôts, dotations, dette…). Une balance est ainsi codée
#' quand tous ses codes commencent par 9 ; ses codes sont alors ramenés à la
#' fonction elle-même, les opérations non ventilées en « 01 ».
#'
#' @param fonction codes fonction d'une même balance (collectivité, exercice)
decoder_chapitres_fonctionnels <- function(fonction) {
  presents <- fonction[!is.na(fonction) & fonction != ""]
  if (length(presents) == 0 || !all(startsWith(presents, "9"))) return(fonction)
  res <- fonction
  ventile <- !is.na(fonction) & grepl("^9[03][0-9]", fonction) & nchar(fonction) >= 3
  res[ventile] <- substring(fonction[ventile], 3)
  non_ventile <- !is.na(fonction) & !ventile
  res[non_ventile] <- FONCTION_NON_VENTILABLE
  res
}

#' Décodage des chapitres fonctionnels, balance par balance (collectivité,
#' exercice, budget) d'une table normalisée
#' @keywords internal
decoder_balance_fonction <- function(balance) {
  if (is.null(balance) || nrow(balance) == 0 || !"fonction" %in% names(balance)) return(balance)
  cles <- intersect(c("siren", "exercice", "type_budget", "budget"), names(balance))
  groupe <- if (length(cles) == 0) rep(1, nrow(balance)) else do.call(paste, balance[cles])
  for (g in unique(groupe)) {
    i <- groupe == g
    balance$fonction[i] <- decoder_chapitres_fonctionnels(balance$fonction[i])
  }
  balance
}
