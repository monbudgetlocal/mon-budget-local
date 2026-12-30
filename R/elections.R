# Calendrier des élections locales, par strate de collectivité, pour
# repérer le cycle électoral sur les graphiques pluriannuels (hausse de
# l'investissement avant l'élection, pause après…).
#
# Intercommunalités : conseillers communautaires élus avec les municipales.
# Régions et collectivités uniques (Corse, Guyane, Martinique) : élections
# régionales ou territoriales, au même calendrier. Départements (Alsace
# comprise) : cantonales jusqu'en 2011 (renouvellement par moitié),
# départementales depuis 2015.

ELECTIONS_LOCALES <- list(
  Commune = c(`2008` = "Municipales 2008", `2014` = "Municipales 2014",
              `2020` = "Municipales 2020 (second tour reporté en juin)", `2026` = "Municipales 2026"),
  Intercommunalité = c(`2008` = "Municipales et communautaires 2008", `2014` = "Municipales et communautaires 2014",
                       `2020` = "Municipales et communautaires 2020 (second tour reporté en juin)",
                       `2026` = "Municipales et communautaires 2026"),
  Département = c(`2008` = "Cantonales 2008 (moitié des cantons)", `2011` = "Cantonales 2011 (moitié des cantons)",
                  `2015` = "Départementales 2015", `2021` = "Départementales 2021", `2028` = "Départementales 2028"),
  Région = c(`2010` = "Régionales 2010", `2015` = "Régionales 2015 (décembre)", `2021` = "Régionales 2021",
             `2028` = "Régionales 2028")
)

#' Années d'élection d'une strate (vecteur nommé année = libellé)
annees_electorales <- function(strate) {
  ELECTIONS_LOCALES[[strate]] %||% character()
}
