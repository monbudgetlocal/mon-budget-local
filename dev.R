# Lancement en développement : l'app se recharge d'elle-même dès qu'un
# fichier de R/, www/ ou app.R est modifié (plus besoin de redémarrer).
#   Rscript dev.R        (ou source("dev.R") depuis RStudio)

options(shiny.autoreload = TRUE)
shiny::runApp(".", port = as.integer(Sys.getenv("MBL_PORT", "4860")), host = "127.0.0.1", launch.browser = interactive())
