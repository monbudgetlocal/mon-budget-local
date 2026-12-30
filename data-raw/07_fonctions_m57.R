# Nomenclature fonctionnelle M57 : libellé officiel de chaque code fonction,
# à tous les niveaux (1 chiffre : fonction ; 2 : sous-fonction ; 3 et 4 :
# rubriques). Référentiel des cadrans par fonction (R/cadran_fonction.R).
#
# Source : plans de comptes publiés pour les applications budgétaires (ODM,
# odm-budgetaire.org), balise <RefFonc> de « M57/M57_D » (plan développé,
# depuis 2022) ou « M57/M57 » (jusqu'en 2021). Chaque code garde le libellé
# du plan le plus récent qui le contient ; `supprime` signale un code retiré
# du plan le plus récent (il peut encore figurer dans les balances passées).
#
# Régénérer à chaque nouvel exercice :
#   Rscript data-raw/07_fonctions_m57.R

BASE_ODM <- "https://odm-budgetaire.org/composants/normes"
EXERCICES <- 2018:as.integer(format(Sys.Date(), "%Y"))

attribut <- function(lignes, nom) {
  m <- regmatches(lignes, regexec(sprintf(' %s="([^"]*)"', nom), lignes))
  vapply(m, function(x) if (length(x) == 2) x[2] else NA_character_, "")
}

lire_fonctions <- function(exercice, chemins = c("M57/M57_D", "M57/M57")) {
  for (chemin in chemins) {
    url <- sprintf("%s/%d/%s/planDeCompte.xml", BASE_ODM, exercice, chemin)
    fichier <- tempfile(fileext = ".xml")
    ok <- tryCatch(utils::download.file(url, fichier, quiet = TRUE, mode = "wb") == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) next
    lignes <- iconv(readLines(fichier, encoding = "latin1", warn = FALSE), "latin1", "UTF-8")
    lignes <- gsub("&#x92;|&apos;|''", "'", lignes)
    f <- lignes[grepl("<RefFonc Code=", lignes)]
    if (length(f) == 0) next
    return(data.frame(annee = exercice, code = attribut(f, "Code"), libelle = attribut(f, "Libelle"),
                      supprime = attribut(f, "Supprime") %in% "1", stringsAsFactors = FALSE))
  }
  NULL
}

plans <- Filter(Negate(is.null), lapply(EXERCICES, lire_fonctions))
if (length(plans) == 0) stop("Aucun plan M57 téléchargé")
tout <- do.call(rbind, plans)
dernier <- max(tout$annee)
tout <- tout[order(tout$code, -tout$annee), ]
fonctions <- tout[!duplicated(tout$code), ]
# Code retiré : absent du plan le plus récent, ou marqué supprimé dans ce plan
fonctions$supprime <- fonctions$annee < dernier | fonctions$supprime
fonctions$niveau <- nchar(fonctions$code)
fonctions <- fonctions[order(fonctions$code), c("code", "libelle", "niveau", "supprime", "annee")]
row.names(fonctions) <- NULL

saveRDS(fonctions, file.path("data-raw", "fonctions_m57.rds"))
message(sprintf("%d codes fonction (%d en vigueur en %d), exercices %d-%d",
                nrow(fonctions), sum(!fonctions$supprime), dernier, min(tout$annee), dernier))
