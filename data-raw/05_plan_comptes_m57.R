# Plan de comptes M57 des classes 6 et 7 : libellé de chaque compte (à tous
# les niveaux) et chapitre budgétaire de ses opérations réelles, en dépense
# (attribut DR) et en recette (attribut RR), plus les libellés des
# chapitres. Référentiel du cadran de la rétrospective (R/cadran.R).
# Classes 1, 2 et 4 à part (élément `investissement`) : libellés des comptes
# des cadrans d'investissement (R/cadran_investissement.R).
#
# Source : plans de comptes publiés par la DGFiP et la DGCL pour les
# applications budgétaires (ODM, odm-budgetaire.org), un fichier XML par
# exercice : « M57/M57 » jusqu'en 2021, puis « M57/M57_D » (plan développé).
# Chaque compte garde le libellé et les chapitres du plan le plus récent qui
# le contient ; `courant` signale les comptes du plan développé de l'exercice
# le plus récent. Le plan abrégé (« M57/M57_A », communes de moins de
# 3 500 habitants) de l'exercice le plus récent est gardé à part : c'est le
# seul plan propre à une strate, la M57 développée étant commune aux
# communes, groupements, départements et régions.
#
# Régénérer à chaque nouvel exercice :
#   Rscript data-raw/05_plan_comptes_m57.R

BASE_ODM <- "https://odm-budgetaire.org/composants/normes"
EXERCICES <- 2018:as.integer(format(Sys.Date(), "%Y"))

attribut <- function(lignes, nom) {
  m <- regmatches(lignes, regexec(sprintf(' %s="([^"]*)"', nom), lignes))
  vapply(m, function(x) if (length(x) == 2) x[2] else NA_character_, "")
}

lire_plan <- function(exercice, chemins = c("M57/M57_D", "M57/M57")) {
  for (chemin in chemins) {
    url <- sprintf("%s/%d/%s/planDeCompte.xml", BASE_ODM, exercice, chemin)
    fichier <- tempfile(fileext = ".xml")
    ok <- tryCatch(utils::download.file(url, fichier, quiet = TRUE, mode = "wb") == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) next
    lignes <- iconv(readLines(fichier, encoding = "latin1", warn = FALSE), "latin1", "UTF-8")
    lignes <- gsub("&#x92;|&apos;|''", "'", lignes)
    comptes <- lignes[grepl('<Compte Code="[67]', lignes)]
    invest <- lignes[grepl('<Compte Code="[124]', lignes)]
    chapitres <- lignes[grepl("<Chapitre Code=", lignes)]
    if (length(comptes) == 0) next
    return(list(
      comptes = data.frame(annee = exercice, compte = attribut(comptes, "Code"),
                           libelle = trimws(attribut(comptes, "Libelle")),
                           dr = attribut(comptes, "DR"), rr = attribut(comptes, "RR"),
                           supprime = attribut(comptes, "Supprime") %in% "1",
                           stringsAsFactors = FALSE),
      investissement = data.frame(annee = exercice, compte = attribut(invest, "Code"),
                                  libelle = trimws(attribut(invest, "Libelle")),
                                  dr = attribut(invest, "DR"), rr = attribut(invest, "RR"),
                                  supprime = attribut(invest, "Supprime") %in% "1",
                                  stringsAsFactors = FALSE),
      chapitres = data.frame(annee = exercice, chapitre = attribut(chapitres, "Code"),
                             libelle = trimws(attribut(chapitres, "Libelle")),
                             section = attribut(chapitres, "Section"),
                             stringsAsFactors = FALSE)
    ))
  }
  NULL
}

plans <- Filter(Negate(is.null), lapply(EXERCICES, lire_plan))
comptes <- do.call(rbind, lapply(plans, `[[`, "comptes"))
investissement <- do.call(rbind, lapply(plans, `[[`, "investissement"))
chapitres <- do.call(rbind, lapply(plans, `[[`, "chapitres"))

# Le plus récent d'abord, puis un seul exemplaire par code
derniere <- max(comptes$annee)
# (hors comptes marqués supprimés dans le plan)
codes_courants <- comptes$compte[comptes$annee == derniere & !comptes$supprime]
comptes <- comptes[order(-comptes$annee, comptes$compte), ]
comptes <- comptes[!duplicated(comptes$compte), ]
comptes$courant <- comptes$compte %in% codes_courants
comptes$dr[is.na(comptes$dr)] <- ""
comptes$rr[is.na(comptes$rr)] <- ""
comptes <- comptes[order(comptes$compte), c("compte", "libelle", "dr", "rr", "annee", "courant")]

# Classes 1, 2 et 4 : même règle (libellé du plan le plus récent)
codes_courants_inv <- investissement$compte[investissement$annee == derniere & !investissement$supprime]
investissement <- investissement[order(-investissement$annee, investissement$compte), ]
investissement <- investissement[!duplicated(investissement$compte), ]
investissement$courant <- investissement$compte %in% codes_courants_inv
investissement$dr[is.na(investissement$dr)] <- ""
investissement$rr[is.na(investissement$rr)] <- ""
investissement <- investissement[order(investissement$compte), c("compte", "libelle", "dr", "rr", "annee", "courant")]
rownames(investissement) <- NULL

# Plan abrégé de l'exercice le plus récent qui en publie un
abrege <- NULL
for (exercice in rev(EXERCICES)) {
  a <- lire_plan(exercice, "M57/M57_A")
  if (!is.null(a)) { abrege <- a$comptes; break }
}
stopifnot(!is.null(abrege))
abrege$dr[is.na(abrege$dr)] <- ""
abrege$rr[is.na(abrege$rr)] <- ""
abrege <- abrege[!abrege$supprime, ]
abrege <- abrege[order(abrege$compte), c("compte", "libelle", "dr", "rr", "annee")]
rownames(abrege) <- NULL
chapitres <- chapitres[order(-chapitres$annee, chapitres$chapitre), ]
chapitres <- chapitres[!duplicated(chapitres$chapitre) & chapitres$section == "F", ]
chapitres <- chapitres[order(chapitres$chapitre), c("chapitre", "libelle")]
rownames(comptes) <- NULL
rownames(chapitres) <- NULL

saveRDS(list(comptes = comptes, chapitres = chapitres, abrege = abrege, investissement = investissement,
             telechargement = Sys.Date()),
        file.path("data-raw", "plan_comptes_m57.rds"))
message(sprintf("%d comptes des classes 1, 2 et 4", nrow(investissement)))
message(sprintf("%d comptes (classes 6 et 7, dont %d au plan développé courant), %d au plan abrégé, %d chapitres de fonctionnement, plans %s",
                nrow(comptes), sum(comptes$courant), nrow(abrege), nrow(chapitres), paste(range(sapply(plans, function(p) p$comptes$annee[1])), collapse = "-")))
