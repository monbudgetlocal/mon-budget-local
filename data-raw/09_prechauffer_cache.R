# Préremplissage du cache (dossier cache/) avant un déploiement
#
# Les données d'une collectivité sont téléchargées à sa première
# consultation (2 à 15 secondes), puis lues dans cache/. Ce script les charge
# à l'avance pour les collectivités les plus consultées, afin que les
# premiers visiteurs n'attendent pas et que l'application dépende moins de
# la disponibilité des portails DGFiP et OFGL.
#
#   Rscript data-raw/09_prechauffer_cache.R              # sélection par défaut
#   Rscript data-raw/09_prechauffer_cache.R 20000        # communes ≥ 20 000 hab.
#   Rscript data-raw/09_prechauffer_cache.R 40000 10     # 10 collectivités (essai)
#   Rscript data-raw/09_prechauffer_cache.R --fin=11:10  # s'arrête à cette heure
#
# Sont préremplis : toutes les régions et tous les départements, les
# communes au-dessus du seuil de population (40 000 par défaut) et les
# intercommunalités à partir de la communauté d'agglomération (communautés
# urbaines, métropoles et établissements publics territoriaux compris).
# Une collectivité terminée sans échec est notée dans cache/prechauffage.txt
# et sautée au lancement suivant (supprimer ce fichier pour tout revoir).
# Compter environ 300 Ko et 10 secondes par collectivité.

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

options_cli <- commandArgs(trailingOnly = TRUE)
args <- options_cli[!startsWith(options_cli, "--")]
seuil <- if (length(args) >= 1) as.numeric(args[1]) else 40000
fin <- sub("^--fin=", "", options_cli[startsWith(options_cli, "--fin=")])
fin <- if (length(fin) == 1) as.POSIXct(paste(Sys.Date(), fin)) else NULL

source(file.path("data-raw", "09_selection_cache.R"), encoding = "UTF-8")
retenues <- selection_cache(seuil)
if (length(args) >= 2) retenues <- utils::head(retenues, as.integer(args[2]))
journal <- file.path("cache", "prechauffage.txt")
faites <- if (file.exists(journal)) readLines(journal) else character()
total <- nrow(retenues)
retenues <- retenues[!retenues$siren %in% faites, ]
message(sprintf("%d collectivités (communes de %s habitants et plus), dont %d à faire",
                total, format(seuil, big.mark = " ", scientific = FALSE), nrow(retenues)))

echecs <- 0
essayer <- function(etape, expr) {
  tryCatch(expr, error = function(e) {
    message(sprintf("    %s en échec (%s)", etape, conditionMessage(e)))
    echecs <<- echecs + 1
    NULL
  })
}

reference <- collectivites_reference()

# Rubrique Comparer à son ouverture : dernier exercice, groupe proposé en
# premier, trois collectivités de taille la plus proche
prechauffer_comparer <- function(col) {
  famille <- famille_comparaison(col)
  p <- profil_comparaison(col$siren, famille)
  if (nrow(p) == 0 && !is.na(FAMILLE_REPLI[famille])) {
    famille <- FAMILLE_REPLI[[famille]]
    p <- profil_comparaison(col$siren, famille)
  }
  if (nrow(p) == 0) return(NULL)
  p <- p[which.max(p$exercice), ]
  groupes <- names(groupes_disponibles(famille, p))
  if (length(groupes) == 0) return(series_comparaison(col$siren, famille))
  groupe <- definir_groupe(if ("strate" %in% groupes) "strate" else groupes[1], famille, p, col$siren)
  ind <- indicateurs_comparaison(donnees_groupe_comparaison(famille, groupe, p$exercice))
  series_comparaison(c(col$siren, voisins_population(ind, col$siren, col$population)), famille)
}

# Rubrique Intercommunalité à son ouverture : dernier exercice publié. Les
# comptes des communes membres passent par un dossier temporaire, seul le
# résultat est gardé (sinon des dizaines de milliers de fichiers)
prechauffer_interco <- function(col) {
  s <- if (identical(col$strate, "Intercommunalité")) col$siren else col$siren_gfp
  if (col$strate %in% STRATES_SANS_INTERCOMMUNALITE || is.na(s) || !s %in% reference$siren) return(NULL)
  communes <- reference$siren[reference$siren_gfp %in% s & reference$strate == "Commune"]
  temporaire <- tempfile("interco")
  on.exit(unlink(temporaire, recursive = TRUE))
  charger <- function(...) montants_echantillon_bruts(..., dossier_cache = temporaire)
  for (an in rev(utils::tail(annees_balances_dgfip("communes"), 2))) {
    r <- integration_interco_gardee(s, communes, an, reference$famille_dgfip[match(s, reference$siren)], charger = charger)
    if (!is.null(r)) return(r)
  }
}

debut <- Sys.time()
for (i in seq_len(nrow(retenues))) {
  if (!is.null(fin) && Sys.time() >= fin) {
    message(sprintf("Heure de fin atteinte : %d collectivités restantes.", nrow(retenues) - i + 1))
    break
  }
  echecs <- 0
  .etat_sources$panne <- NULL
  col <- as.list(retenues[i, ])
  col$famille <- col$famille_dgfip
  message(sprintf("[%s] [%d/%d] %s", format(Sys.time(), "%H:%M:%S"), i, nrow(retenues), col$nom))
  # Comptes (balances DGFiP, OFGL pour les exercices manquants, populations)
  ind <- essayer("historique", historique_vue_ensemble(col$siren, col$famille))
  # Moyennes de la strate
  if (!is.null(ind)) essayer("strates", series_strate_ofgl(col$siren, col$famille, ind$exercice))
  # Balances par fonction (investissement, vue d'ensemble)
  essayer("fonctions", balances_fonction_dgfip(col$siren))
  # Impôts locaux
  essayer("fiscalité", fiscalite_ofgl_collectivite(col$siren, col$famille))
  essayer("REI", rei_collectivite(col))
  essayer("taux complémentaires", taux_complementaires_collectivite(col))
  essayer("part industrielle", industrie_tf_collectivite(col))
  essayer("moyennes de taux", moyennes_taux_famille(col$famille))
  if (identical(col$famille, "gfp")) essayer("régime fiscal", regime_fiscal_gfp(col$siren))
  # Recettes et dépenses : totaux publiés par l'OFGL
  essayer("totaux publiés", agregats_publies_ofgl(col$siren, profil_ofgl(col$siren, col$famille, reference)))
  # Explorer les comptes : même table, dans la base de sa famille
  essayer("agrégats", agregats_ofgl_collectivite(col$siren, col$famille))
  essayer("comparer", prechauffer_comparer(col))
  essayer("intercommunalité", prechauffer_interco(col))
  # Note sur les fonds de concours, au bas de la rubrique Investissement
  if (!is.null(ind)) essayer("note investissement", ic_note_contexte(col, "investissement", max(ind$exercice)))
  # Terminée : ni échec, ni portail muet (panne parfois absorbée plus haut)
  if (echecs == 0 && is.null(.etat_sources$panne)) {
    cat(col$siren, "\n", sep = "", file = journal, append = TRUE)
  } else message("    incomplète, à reprendre au prochain lancement")
  # Pause : ménager les quotas des portails
  Sys.sleep(0.5)
}

taille <- sum(file.info(list.files("cache", recursive = TRUE, full.names = TRUE))$size)
message(sprintf("Terminé en %.0f minutes ; cache de %.0f Mo.",
                as.numeric(difftime(Sys.time(), debut, units = "mins")), taille / 1e6))
