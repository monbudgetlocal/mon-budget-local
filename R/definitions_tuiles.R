# Définitions des tuiles du mode citoyen, section « Définition » du panneau
# « Comprendre » (R/dirfi.R). Clé : titre de la tuile.
#
# Champs de chaque entrée :
#   definition       une ou deux phrases sans jargon, avec le calcul dit simplement
#   precautions      ajoutées en tête des précautions de lecture de la tuile
#   garder_question  la phrase grise reste visible sous le titre (contexte
#                    propre à la collectivité, comme le groupe de comparaison)
#   sans_bouton      la tuile n'a pas de panneau : son texte reste visible
# Les champs entre accolades ({vigilance}, {alerte}) sont remplis par la tuile.

DEFINITIONS_TUILES <- list(
  # ---- Vue d'ensemble ----
  "Combien perçoit-elle pour fonctionner ?" = list(
    definition = paste(
      "Ce que la collectivité perçoit chaque année pour financer ses services publics, comme les impôts et",
      "taxes, les dotations de l'État et les tarifs des services (cantine, piscine…). Les ventes de biens en sont exclues.")),
  "Combien coûte son fonctionnement ?" = list(
    definition = paste(
      "Ce que coûte chaque année le fonctionnement des services publics, en salaires, achats, énergie,",
      "subventions aux associations et intérêts de la dette.")),
  "Combien épargne-t-elle ?" = list(
    definition = paste(
      "Ce qui reste des recettes une fois les services publics financés. Elle sert à rembourser la dette",
      "et à investir."),
    precautions = "Les repères usuels placent la vigilance sous 15 % des recettes et l'alerte sous 10 %."),
  "Que rapportent les impôts et taxes ?" = list(
    definition = paste(
      "Les impôts et taxes perçus (taxes foncières, taxe d'habitation sur les résidences secondaires,",
      "taxe de séjour…), y compris ce que reverse l'intercommunalité, moins ce que la collectivité",
      "reverse elle-même.")),
  "Combien investit-elle, et dans quoi ?" = list(
    definition = paste(
      "Les travaux et achats durables (écoles, voirie, bâtiments, matériel) et les subventions versées",
      "à d'autres pour leurs équipements. À droite, les cinq domaines qui en reçoivent le plus.")),
  "Quelle est sa dette ?" = list(
    definition = paste(
      "Le capital qui reste à rembourser au 31 décembre et le nombre d'années d'épargne qu'il faudrait",
      "pour tout rembourser."),
    precautions = "Les repères usuels placent la vigilance au-delà de {vigilance} ans et l'alerte au-delà de {alerte} ans."),
  "Intercommunalité" = list(
    definition = paste(
      "Les communes se regroupent pour exercer ensemble certains services. L'intercommunalité lève ses",
      "propres impôts et exerce les compétences que ses communes lui ont confiées. Les syndicats,",
      "financés par leurs membres, assurent un service précis (eau, énergie, déchets…).")),
  "Coopérations" = list(
    definition = paste(
      "Les syndicats dont la collectivité est membre. Financés par leurs membres, ils assurent ensemble",
      "un service précis (transports, énergie, déchets…).")),

  # ---- Santé financière ----
  "Épargne brute" = list(
    definition = paste(
      "Ce qui reste chaque année des recettes de fonctionnement une fois les dépenses payées, intérêts",
      "de la dette compris. Elle sert à rembourser la dette et à investir. Le taux la rapporte aux recettes.")),
  "Évolution des dépenses et des recettes" = list(
    definition = paste(
      "La progression annuelle des dépenses et des recettes de fonctionnement. Quand les dépenses",
      "augmentent plus vite que les recettes, l'épargne diminue (« effet de ciseaux »)."),
    precautions = paste(
      "Les lois de programmation des finances publiques ont fixé des objectifs d'évolution des dépenses,",
      "+1,2 % par an de 2018 à 2022 pour les plus grandes collectivités, puis 0,5 point sous l'inflation.")),
  "Capacité de désendettement" = list(
    definition = paste(
      "Le nombre d'années qu'il faudrait pour rembourser toute la dette en y consacrant toute l'épargne",
      "brute. Le ratio divise la dette au 31 décembre par l'épargne brute de l'année."),
    precautions = "Sans épargne brute positive, le ratio ne se calcule pas."),
  "Financement de l'investissement" = list(
    definition = paste(
      "Sur 100 € investis, la part venue de l'épargne nette (ce qui reste après le remboursement de la",
      "dette), des subventions et dotations, de l'emprunt, des ventes et des réserves."),
    precautions = "Quand l'épargne nette est négative, une part de l'emprunt a d'abord servi à rembourser la dette."),
  "Rigidité des dépenses" = list(
    definition = paste(
      "La part des dépenses de fonctionnement difficile à réduire rapidement, soit les salaires et les",
      "intérêts de la dette."),
    precautions = "Le ratio ne compte pas toutes les dépenses contraintes (contributions obligatoires, aides sociales)."),
  "Dépenses obligatoires rapportées aux recettes" = list(
    definition = paste(
      "La part des recettes de fonctionnement absorbée par les dépenses de fonctionnement et le",
      "remboursement de la dette. Le reste peut financer l'investissement.")),
  "Taux d'épargne nette" = list(
    definition = paste(
      "La part des recettes de fonctionnement qui reste pour investir, une fois les dépenses payées",
      "et la dette remboursée.")),

  # ---- Investissement ----
  "Dépenses d'investissement" = list(
    definition = paste(
      "Ce que la collectivité investit chaque année en travaux et équipements (écoles, voirie, bâtiments)",
      "et en subventions versées à d'autres pour leurs équipements. Le remboursement de la dette en est",
      "exclu.")),
  "À quoi sert l'investissement ?" = list(
    definition = paste(
      "La répartition des dépenses d'équipement entre les grandes missions de la collectivité",
      "(enseignement, voirie, culture…), telle qu'elle la déclare dans ses comptes."),
    precautions = "Les dépenses non affectées à une mission sont présentées à part."),
  "Évolution des principales missions" = list(
    definition = "Les dépenses d'équipement des cinq premières missions, année après année.",
    precautions = "Seules les années d'une même nomenclature se comparent mission par mission."),

  # ---- Dette ----
  "Encours de la dette" = list(
    definition = "Ce que la collectivité doit encore rembourser sur ses emprunts au 31 décembre de chaque année.",
    precautions = paste(
      "L'état de la dette annexé au compte administratif peut s'en écarter légèrement (dépôts,",
      "cautionnements, autres dettes).")),
  "Emprunts et remboursements" = list(
    definition = paste(
      "Les nouveaux emprunts de l'année et le capital remboursé. La différence, l'endettement net,",
      "indique si la dette augmente ou diminue.")),
  "Coût et poids de la dette" = list(
    definition = paste(
      "L'annuité de la dette (intérêts et capital remboursé), son poids dans les recettes de fonctionnement",
      "et le taux moyen payé sur les emprunts."),
    precautions = c(
      "Le poids de l'annuité baisse si la collectivité allonge ses emprunts, sans que sa dette diminue.",
      paste("Capital et intérêts se lisent sur l'échelle de gauche, les trois taux sur celle de droite.",
            "Un clic sur la légende masque ou affiche une courbe."))),

  # ---- Impôts locaux ----
  "Quels impôts lui rapportent le plus ?" = list(
    definition = paste(
      "Ce que rapporte chaque impôt sur une année, du plus important au plus faible. Ce que la",
      "collectivité reverse (à l'intercommunalité, à la péréquation) est déduit et ferme la marche.")),
  "Qui paie ses impôts ?" = list(
    definition = paste(
      "La part des impôts acquittée par les ménages, par les entreprises, ou par les deux quand les",
      "sources ne les séparent pas (logements et bureaux de la taxe foncière, ordures ménagères,",
      "droits de mutation)."),
    precautions = paste(
      "La TVA est versée par les entreprises mais payée par les consommateurs. Elle compte donc pour les deux.",
      "La part industrielle de la taxe foncière, connue depuis 2024, compte pour les entreprises.")),
  "Quels taux vote-t-elle ?" = list(
    definition = paste(
      "Les taux votés chaque année par l'assemblée, impôt par impôt, comparés à ceux des collectivités",
      "de même catégorie. Le produit d'un impôt est sa base multipliée par son taux.")),
  "Ses impôts augmentent-ils par la base ou par le taux ?" = list(
    definition = paste(
      "Chaque année, la part de la hausse due aux bases (revalorisation votée par le Parlement,",
      "constructions, exonérations) et celle due aux taux votés par la collectivité."),
    precautions = paste(
      "Seules les taxes foncières et la CFE figurent. La taxe d'habitation sur les résidences",
      "secondaires et la TEOM n'ont pas de séries complètes.")),

  # ---- Intercommunalité ----
  "Qui fait quoi" = list(
    definition = paste(
      "Chaque carré représente une compétence, coloré selon qui la gère (l'intercommunalité, un syndicat",
      "ou la commune). Survolez ou touchez un carré pour le détail."),
    precautions = c(
      paste("BANATIC ne recense pas les communes. Une compétence qu'aucun groupement ne déclare est réputée",
            "restée à la commune, ou n'est pas exercée."),
      "Un groupement peut n'exercer qu'une partie d'une compétence (« intérêt communautaire »).")),
  "Intégration de l'intercommunalité" = list(
    definition = paste(
      "La part des dépenses du bloc communal (l'intercommunalité et ses communes, budgets annexes",
      "compris) portée par l'intercommunalité, en fonctionnement et en équipement.")),

  # ---- Comparer ----
  "Où se situe-t-elle ?" = list(
    definition = paste(
      "La place de la collectivité parmi celles de même taille, indicateur par indicateur. Chaque",
      "réglette va des valeurs les plus basses aux plus hautes. La bande foncée contient la moitié du",
      "groupe et le trait marque le milieu (la médiane)."),
    precautions = "Les fonds colorés reprennent les seuils usuels de l'ANAFI pour l'épargne et la capacité de désendettement.",
    garder_question = TRUE),
  "Face à face" = list(
    definition = paste(
      "La collectivité et les trois de taille la plus proche, sur les mêmes indicateurs. Cliquez sur",
      "une ligne pour comparer les évolutions."),
    garder_question = TRUE),
  "À garder en tête" = list(sans_bouton = TRUE)
)

#' Entrée du tableau des définitions pour une tuile
#'
#' @param titre titre de la tuile (texte)
#' @param valeurs liste nommée qui remplit les champs {nom} des textes
#' @return liste (definition, precautions, garder_question, sans_bouton), vide
#'   si la tuile n'est pas recensée
definition_tuile <- function(titre, valeurs = list()) {
  if (!is.character(titre) || length(titre) != 1) return(list())
  entree <- DEFINITIONS_TUILES[[titre]]
  if (is.null(entree)) return(list())
  remplir <- function(x) {
    if (is.null(x)) return(NULL)
    for (n in names(valeurs)) x <- gsub(sprintf("{%s}", n), valeurs[[n]], x, fixed = TRUE)
    x
  }
  entree$definition <- remplir(entree$definition)
  entree$precautions <- remplir(entree$precautions)
  # Un champ resté vide (valeur non fournie) : la précaution est retirée
  entree$precautions <- entree$precautions[!grepl("{", entree$precautions, fixed = TRUE)]
  entree
}
