# =============================================================================
# main.R — reproduit tous les résultats
# =============================================================================

# Liste des librairies nécessaires
libraries <- c()

# Fonction pour installer les librairies manquantes
install_if_missing <- function(libs) {
  for (lib in libs) {
    if (!require(lib, character.only = TRUE)) {
      install.packages(lib, dependencies = TRUE)
      library(lib, character.only = TRUE)
    }
  }
}

# Installation des librairies manquantes
install_if_missing(libraries)


# --- Exécution des scripts, dans l'ordre ---
#
# À lancer depuis la racine du projet :
#   Rscript main.R
#
# Chaque mission utilise les tableaux créés par 01_import_nettoyage.R :
#   echantillon (M1, M2, M3) et experience (M4, M5).

source("R/00_plan_acquisition.R")
source("R/01_import_nettoyage.R")
source("R/10_M1_sucre.R")
source("R/20_M2_tavelure.R")
source("R/30_M3_varietes.R")
source("R/40_M4_engrais.R")
source("R/41_M4_ancova.R")
source("R/50_M5_prevision.R")
source("R/51_M5_regression_multiple.R")
