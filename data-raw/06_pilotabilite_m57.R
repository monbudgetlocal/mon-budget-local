# Pilotabilité des comptes M57 (classes 6 et 7) — première version
#
# Échelle ordinale à trois niveaux :
#   subi    : la collectivité ne décide ni du montant ni de son évolution ;
#   inertie : pilotable sur plusieurs exercices (contrats, effectifs, taux) ;
#   court   : pilotable au budget suivant (subventions, achats, tarifs).
#
# Les règles (data-raw/regles_pilotabilite.csv) portent sur des préfixes de
# compte : la règle au préfixe le plus long l'emporte. Ce script les applique
# au plan de comptes M57 complet (data-raw/plan_comptes_m57.rds) et écrit la
# table compte → niveau, avec la règle appliquée et son motif.

regles <- utils::read.csv("data-raw/regles_pilotabilite.csv", colClasses = "character",
                          encoding = "UTF-8")
stopifnot(all(regles$niveau %in% c("subi", "inertie", "court")), !anyDuplicated(regles$prefixe))

plan <- readRDS("data-raw/plan_comptes_m57.rds")
comptes <- plan$comptes[order(plan$comptes$compte, -plan$comptes$annee), ]
comptes <- comptes[!duplicated(comptes$compte), c("compte", "libelle", "dr", "rr")]

regle <- vapply(comptes$compte, function(x) {
  m <- regles$prefixe[startsWith(x, regles$prefixe)]
  if (length(m) == 0) NA_character_ else m[which.max(nchar(m))]
}, "", USE.NAMES = FALSE)
stopifnot(!anyNA(regle))

i <- match(regle, regles$prefixe)
pilotabilite <- data.frame(
  compte = comptes$compte, libelle = comptes$libelle,
  chapitre = ifelse(substr(comptes$compte, 1, 1) == "6", comptes$dr, comptes$rr),
  niveau = factor(regles$niveau[i], levels = c("subi", "inertie", "court")),
  regle = regle, motif = regles$motif[i],
  stringsAsFactors = FALSE
)

saveRDS(pilotabilite, "data-raw/pilotabilite_m57.rds")
utils::write.csv(pilotabilite, "data-raw/pilotabilite_m57.csv", row.names = FALSE, fileEncoding = "UTF-8")
