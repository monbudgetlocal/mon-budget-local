# Suivi en direct de 09_prechauffer_cache.R, par strate (lecture seule) :
#   Rscript data-raw/09_progression.R [sortie du script]
# Compte les collectivités terminées, notées dans cache/prechauffage.txt.
# Ctrl+C ferme le suivi sans arrêter le préremplissage.
source(file.path("data-raw", "09_selection_cache.R"), encoding = "UTF-8")
sortie <- commandArgs(trailingOnly = TRUE)
une_fois <- "--une-fois" %in% sortie
sortie <- c(sortie[!startsWith(sortie, "--")], "")[1]
sel <- selection_cache()
ordre <- intersect(c("Régions", "Départements", "Communes de 100 000 hab. et plus", "Autres communes",
                     "Métropoles", "Communautés urbaines", "Communautés d'agglomération",
                     "Territoires du Grand Paris", "Autres intercommunalités"), sel$groupe)
lire <- function(f) if (nzchar(f) && file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
barre <- function(n, t, l) {
  p <- floor(l * n / t)
  paste0(strrep("█", p), strrep("░", l - p))
}
ligne <- function(nom, n, t, l = 24) {
  paste0(formatC(nom, width = -34, flag = "-"), barre(n, t, l), sprintf(" %3d / %3d  %3d %%", n, t, floor(100 * n / t)))
}
repeat {
  faite <- sel$siren %in% lire(file.path("cache", "prechauffage.txt"))
  journal <- lire(sortie)
  cours <- utils::tail(journal[startsWith(journal, "[")], 1)
  fini <- journal[grepl("^(Heure de fin|Terminé)", journal)]
  reprise <- sum(grepl("incomplète", journal))
  texte <- c("Préremplissage du cache", "",
             vapply(ordre, function(g) ligne(g, sum(faite[sel$groupe == g]), sum(sel$groupe == g)), ""),
             strrep("-", 76), ligne("Total", sum(faite), nrow(sel)), "",
             if (reprise > 0) sprintf("%d à reprendre (données incomplètes)", reprise),
             if (length(fini) > 0) fini else c(sub("^\\[[^]]*\\] \\[[^]]*\\] ", "En cours  ", cours),
                                               format(Sys.time(), "Mis à jour à %H:%M:%S")))
  if (!une_fois) cat("\033[2J\033[H")
  cat(texte, sep = "\n")
  if (une_fois || length(fini) > 0) break
  Sys.sleep(2)
}
