# Intercommunalité : groupements et adhésions, d'après BANATIC (base
# nationale sur l'intercommunalité, DGCL / ministère de l'Intérieur).
#
# Source : export « France entière » du site officiel, une ligne par
# groupement et par membre (communes, groupements, « personnes morales » :
# départements, régions, chambres consulaires…). Licence Ouverte.
#   https://www.banatic.interieur.gouv.fr/consultation/api/export/pregenere/telecharger/France
#
# Produit data-raw/banatic.rds, lu par R/banatic.R :
#   - groupements : siren, nom, nature (CA, CC, SIVU…), financement (FPU,
#     FISCADD, CBUDG…), date_creation, nb_membres, population, departement
#     a_la_carte (syndicat à la carte), teom, reom (le groupement lève la
#     taxe ou la redevance d'enlèvement des ordures ménagères)
#   - adhesions : groupement (SIREN), membre (SIREN), categorie (commune,
#     groupement, personne morale)
#   - competences : groupement (SIREN), competence (libellé BANATIC), une
#     ligne par compétence exercée
#   - domaines : table data-raw/banatic_domaines.csv (compétence → libellé
#     court, domaine)
#   - date_export, source
#
# Régénérer à chaque mise à jour de BANATIC (trimestrielle en principe) :
#   Rscript data-raw/08_banatic.R
# ou, sans retélécharger l'export déjà présent dans cache/ :
#   Rscript data-raw/08_banatic.R --local

options(timeout = 900)
URL_BANATIC <- "https://www.banatic.interieur.gouv.fr/consultation/api/export/pregenere/telecharger/France"

dir.create("cache", showWarnings = FALSE)
fichier <- file.path("cache", "banatic_france.xlsx")
if (!("--local" %in% commandArgs(TRUE) && file.exists(fichier))) {
  utils::download.file(URL_BANATIC, fichier, mode = "wb", quiet = TRUE)
}
date_export <- as.Date(file.info(fichier)$mtime)

brut <- readxl::read_excel(fichier, col_types = "text")
colonne <- function(nom) {
  if (!nom %in% names(brut)) stop("Colonne absente de l'export BANATIC : ", nom)
  trimws(brut[[nom]])
}
entier <- function(x) suppressWarnings(as.integer(x))

lignes <- data.frame(
  siren = colonne("N° SIREN"),
  nom = colonne("Nom du groupement"),
  nature = colonne("Nature juridique"),
  financement = colonne("Mode de financement"),
  date_creation = as.Date(colonne("Date de création"), format = "%d/%m/%Y"),
  nb_membres = entier(colonne("Nombre de membres")),
  population = entier(colonne("Population totale")),
  departement = colonne("Département"),
  membre = colonne("Siren membre"),
  categorie = colonne("Catégorie des membres du groupement"),
  a_la_carte = colonne("Syndicat à la carte") == "OUI",
  teom = colonne("TEOM") == "OUI",
  reom = colonne("REOM") == "OUI",
  stringsAsFactors = FALSE
)
lignes <- lignes[!is.na(lignes$siren) & nzchar(lignes$siren), ]

groupements <- lignes[!duplicated(lignes$siren),
                      c("siren", "nom", "nature", "financement", "date_creation",
                        "nb_membres", "population", "departement", "a_la_carte", "teom", "reom")]
adhesions <- unique(lignes[!is.na(lignes$membre) & nzchar(lignes$membre),
                           c("siren", "membre", "categorie")])
names(adhesions)[1] <- "groupement"
rownames(groupements) <- rownames(adhesions) <- NULL

# Contrôles : chaque commune appartient à un seul EPCI à fiscalité propre
fp <- groupements$siren[groupements$nature %in% c("CA", "CC", "CU", "METRO", "MET69")]
communes_fp <- adhesions$membre[adhesions$groupement %in% fp & adhesions$categorie == "commune"]
stopifnot(!anyDuplicated(communes_fp), nrow(groupements) > 5000)

# Compétences exercées (colonnes OUI / NON), rangées par domaine
domaines <- utils::read.csv2(file.path("data-raw", "banatic_domaines.csv"), encoding = "UTF-8",
                             colClasses = "character")
manquantes <- setdiff(domaines$competence, names(brut))
nouvelles <- setdiff(names(brut)[(match("Nombre de compétences exercées", names(brut)) + 1):
                                   (match("Adhésion siren", names(brut)) - 1)], domaines$competence)
if (length(manquantes) > 0) stop("Compétences absentes de l'export : ", paste(manquantes, collapse = " ; "))
if (length(nouvelles) > 0) stop("Compétences sans domaine (à ajouter à data-raw/banatic_domaines.csv) : ",
                                paste(nouvelles, collapse = " ; "))
siren_brut <- trimws(brut[["N° SIREN"]])
premiere <- !is.na(siren_brut) & nzchar(siren_brut) & !duplicated(siren_brut)
competences <- do.call(rbind, lapply(domaines$competence, function(k) {
  oui <- premiere & trimws(brut[[k]]) %in% "OUI"
  if (!any(oui)) return(NULL)
  data.frame(groupement = siren_brut[oui], competence = k, stringsAsFactors = FALSE)
}))
rownames(competences) <- NULL

saveRDS(list(groupements = groupements, adhesions = adhesions, competences = competences,
             domaines = domaines[, c("competence", "libelle_court", "domaine", "fonctions_m57")],
             date_export = date_export, source = URL_BANATIC),
        file.path("data-raw", "banatic.rds"), compress = "xz")
message(sprintf("BANATIC : %d groupements, %d adhésions, %d communes en EPCI à fiscalité propre, %d compétences exercées",
                nrow(groupements), nrow(adhesions), length(communes_fp), nrow(competences)))
