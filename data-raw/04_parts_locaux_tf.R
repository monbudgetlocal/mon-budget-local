# Taxe foncière sur les propriétés bâties : part des locaux professionnels
# (entreprises) et des locaux d'habitation (ménages) dans les bases, pour la
# tuile « Qui paie ses impôts ? » (R/parts_locaux_tf.R).
#
# Aucune source ouverte ne donne cette part commune par commune. On combine :
#  1. la part des locaux à usage professionnel et commercial et des
#     établissements industriels dans les bases nettes de taxe foncière,
#     publiée par la DGCL par région et par taille de collectivité (Guide
#     statistique de la fiscalité directe locale, annexes A1-2 « communes »
#     et A2-2 « GFP », tableaux BFBEH / BFBH, éditions 2019 à 2024) ;
#  2. la part moyenne des établissements industriels, dans les mêmes
#     découpages, calculée sur le REI publié par l'OFGL (jeu « rei », 2024 et
#     2025) : base exonérée par l'abattement de 50 % des établissements
#     industriels (G91_6G commune, G93_6G intercommunalité ; égale à la base
#     industrielle restant imposée) rapportée à la base nette (E11, E31).
#     Ces variables ne figurent que dans le REI 2024 (absentes en 2025).
# La part industrielle propre à chaque collectivité est lue à la demande
# (R/parts_locaux_tf.R) ; la moyenne sert à retirer l'industrie de la part
# DGCL pour estimer celle des bureaux et commerces.
#
# Régénérer à chaque nouvelle édition du guide ou du REI :
#   Rscript data-raw/04_parts_locaux_tf.R

source(file.path("R", "utils_opendatasoft.R"), encoding = "UTF-8")
options(timeout = 900)   # export du REI OFGL : plusieurs minutes

BASE_DGCL <- paste0("https://www.collectivites-locales.gouv.fr/files/files/Etudes-et-statistiques/",
                    "Guide%20statistique%20de%20la%20FDL")
FICHIERS_DGCL <- rbind(
  data.frame(annee = 2019, niveau = c("communes", "gfp"),
             chemin = c("2019/A1-1b%20Bases%20nettes%20des%20communes%202019.xls",
                        "2019/A1-1b%20Bases%20nettes%20des%20GFP%202019.xls")),
  data.frame(annee = 2020, niveau = c("communes", "gfp"),
             chemin = c("2020/A1-3%20Bases%20nettes%20Communes%202020.xlsx",
                        "2020/A2-2%20Bases%20nettes%20GFP%202020.xlsx")),
  do.call(rbind, lapply(2021:2024, function(a) {
    ext <- if (a <= 2022) "xlsx" else "xls"
    data.frame(annee = a, niveau = c("communes", "gfp"),
               chemin = sprintf(c("%d/A1-2%%20Bases%%20nettes%%20Communes%%20%d.%s",
                                  "%d/A2-2%%20Bases%%20nettes%%20GFP%%20%d.%s"), a, a, ext))
  }))
)

nombre <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x)))

#' Bornes de population d'un libellé de taille (« De 250 à 500 hab. »…)
bornes_taille <- function(libelle) {
  l <- gsub("[^0-9a-zA-Zé ]", "", gsub(" |\n", " ", libelle))
  n <- lapply(regmatches(l, gregexpr("[0-9]+( [0-9]{3})*", l)), function(v) as.numeric(gsub(" ", "", v)))
  t(vapply(seq_along(l), function(i) {
    v <- n[[i]]
    if (grepl("^Moins", l[i])) c(0, v[1]) else if (grepl("plus", l[i])) c(v[1], Inf)
    else if (length(v) == 2) v else c(NA, NA)
  }, c(0, 0)))
}

#' Tableau « région × taille » d'une feuille du guide (ligne d'en-tête
#' repérée par ses libellés de taille)
lire_tableau <- function(fichier, prefixe) {
  feuilles <- readxl::excel_sheets(fichier)
  f <- grep(sprintf("^%s [0-9]{4} Tab.*a\\s*$", prefixe), feuilles, value = TRUE)[1]
  x <- as.data.frame(suppressMessages(readxl::read_excel(fichier, f, col_names = FALSE, col_types = "text")))
  entete <- which(apply(x, 1, function(r) sum(grepl("hab\\.", r)) >= 3))[1]
  tailles <- gsub("\\s+", " ", gsub("\n", " ", unlist(x[entete, -1])))
  fin <- which(grepl("^Source", x[[1]]))[1] - 1
  lignes <- x[(entete + 1):fin, ]
  lignes <- lignes[!is.na(lignes[[1]]), ]
  do.call(rbind, lapply(seq_len(nrow(lignes)), function(i) {
    data.frame(region = trimws(lignes[[1]][i]), taille = tailles,
               valeur = nombre(unlist(lignes[i, -1])), stringsAsFactors = FALSE)
  }))
}

dossier <- file.path(tempdir(), "dgcl")
dir.create(dossier, showWarnings = FALSE)
parts <- do.call(rbind, lapply(seq_len(nrow(FICHIERS_DGCL)), function(k) {
  d <- FICHIERS_DGCL[k, ]
  fichier <- file.path(dossier, basename(utils::URLdecode(d$chemin)))
  utils::download.file(paste0(BASE_DGCL, "/", d$chemin), fichier, quiet = TRUE, mode = "wb")
  total <- lire_tableau(fichier, "BFBH")
  ent <- lire_tableau(fichier, "BFBEH")
  m <- merge(total, ent, by = c("region", "taille"), suffixes = c("_total", "_ent"))
  data.frame(annee = d$annee, niveau = d$niveau, region = m$region, taille = m$taille,
             part_entreprises = ifelse(m$valeur_total > 0, m$valeur_ent / m$valeur_total, NA_real_))
}))
b <- bornes_taille(parts$taille)
parts$pop_min <- b[, 1]
parts$pop_max <- b[, 2]
parts <- parts[!is.na(parts$part_entreprises), ]

# Part industrielle moyenne (REI publié par l'OFGL, 2024-2025)
rei <- do.call(rbind, lapply(c("2024", "2025"), function(a) {
  ods_csv(PORTAIL_OFGL, "rei", select = "annee,idcom,sirepci,libreg,z08,var,valeur",
          where = sprintf("annee='%s' and var in ('E11','G91_6G','E31','G93_6G')", a))
}))
rei$valeur <- nombre(rei$valeur)
rei$z08 <- nombre(rei$z08)
# Une ligne par commune et par exercice, une colonne par variable
cle <- paste(rei$annee, rei$idcom)
large <- rei[!duplicated(cle), c("annee", "idcom", "sirepci", "libreg", "z08")]
cle_large <- paste(large$annee, large$idcom)
for (v in c("E11", "G91_6G", "E31", "G93_6G")) {
  sel <- rei$var == v
  x <- rei$valeur[sel][match(cle_large, cle[sel])]
  large[[v]] <- ifelse(is.na(x), 0, x)
}
classe <- function(pop, niveau) {
  p <- unique(parts[parts$niveau == niveau & parts$annee == max(parts$annee) & !is.na(parts$pop_min),
                    c("taille", "pop_min", "pop_max")])
  vapply(pop, function(x) {
    i <- which(x >= p$pop_min & x < p$pop_max)
    if (length(i)) p$taille[i[1]] else NA_character_
  }, "")
}
moyennes <- function(d, base, industrie, niveau) {
  d$taille <- classe(d$pop, niveau)
  agreger <- function(cles) {
    x <- d[cles]
    x$b <- d[[base]]
    x$i <- d[[industrie]]
    a <- stats::aggregate(cbind(b, i) ~ ., data = x, FUN = sum)
    a$part_industrie <- a$i / a$b
    a
  }
  r1 <- agreger(c("annee", "libreg", "taille"))
  r2 <- agreger(c("annee", "libreg")); r2$taille <- "Ensemble"
  r3 <- agreger(c("annee", "taille")); r3$libreg <- "France entière"
  r4 <- agreger("annee"); r4$libreg <- "France entière"; r4$taille <- "Ensemble"
  res <- rbind(r1[c("annee", "libreg", "taille", "part_industrie")], r2[c("annee", "libreg", "taille", "part_industrie")],
               r3[c("annee", "libreg", "taille", "part_industrie")], r4[c("annee", "libreg", "taille", "part_industrie")])
  data.frame(annee = as.integer(res$annee), niveau = niveau, region = res$libreg, taille = res$taille,
             part_industrie = res$part_industrie)
}
communes <- large[large$E11 > 0, ]
communes$pop <- communes$z08
gfp <- stats::aggregate(cbind(E31, G93_6G, pop = z08) ~ annee + sirepci,
                        data = large[large$E31 > 0 & nzchar(large$sirepci), ], FUN = sum)
region_gfp <- stats::aggregate(z08 ~ annee + sirepci + libreg, data = large[nzchar(large$sirepci), ], FUN = sum)
region_gfp <- region_gfp[order(-region_gfp$z08), ]
region_gfp <- region_gfp[!duplicated(region_gfp[c("annee", "sirepci")]), ]
gfp$libreg <- region_gfp$libreg[match(paste(gfp$annee, gfp$sirepci), paste(region_gfp$annee, region_gfp$sirepci))]
industrie <- rbind(moyennes(communes, "E11", "G91_6G", "communes"), moyennes(gfp, "E31", "G93_6G", "gfp"))
industrie <- industrie[!is.na(industrie$taille) & is.finite(industrie$part_industrie), ]
# Exercices sans la variable (REI 2025 : G91_6G et G93_6G absents) : écartés ;
# l'application reprend alors la part de l'exercice précédent
nationale <- industrie[industrie$region == "France entière" & industrie$taille == "Ensemble", ]
industrie <- industrie[industrie$annee %in% nationale$annee[nationale$part_industrie > 0], ]

saveRDS(list(parts = parts, industrie = industrie, telechargement = Sys.Date()),
        file.path("data-raw", "parts_locaux_tf.rds"))
message(sprintf("%d parts DGCL (%s), %d parts industrielles moyennes (%s)", nrow(parts),
                paste(range(parts$annee), collapse = "-"), nrow(industrie),
                paste(sort(unique(industrie$annee)), collapse = ", ")))
