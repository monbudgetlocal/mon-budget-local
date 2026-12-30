# Lance tous les tests depuis la racine du projet :
#   Rscript tests/testthat.R
# NOT_CRAN : autorise les tests qui interrogent les API (ignorés hors ligne).
Sys.setenv(NOT_CRAN = "true")
testthat::test_dir("tests/testthat", stop_on_failure = TRUE)
