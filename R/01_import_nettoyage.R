# =============================================================================
# 01 — Import et nettoyage des livraisons
#
# À lancer depuis la racine du projet :
#   Rscript R/01_import_nettoyage.R
#
# Question : comment passer des fichiers livrés à des tableaux prêts à analyser ?
#
# Le script crée deux tableaux :
#   echantillon : arbres tirés au hasard (commandes 1, 3 et 4), pour M1, M2, M3
#   experience  : arbres de l'expérience (commande 2), pour M4 et M5
#
# Ils restent séparés, car l'engrais n'y a pas le même sens : choisi par le
# producteur dans `echantillon`, attribué au hasard dans `experience`. Seule
# l'attribution au hasard permet de parler d'un effet de l'engrais.
#
# Les 12 arbres de l'échantillon d'appel ne sont jamais chargés ici : le sujet
# interdit de les inclure dans l'étude.
#
# Pour ajouter une livraison : déposer son fichier dans data/raw/, sans le
# modifier, puis relancer le script.
# =============================================================================

source("R/utils.R")


# --- Ce que contient chaque livraison ---

COMMANDES_ECHANTILLON <- c(1, 3, 4)
COMMANDE_EXPERIENCE   <- 2

# Fiche livrée avec chaque arbre, quelle que soit la commande.
COLONNES_FICHE <- c("id", "variete", "departement", "age", "altitude",
                    "exposition", "irrigation", "engrais")

# Mesures payantes : présentes seulement si on les a achetées.
COLONNES_MESURES <- c("sucre_brix", "calibre_g", "tavelure", "rendement_kg")

# Colonnes qui sont des catégories, avec leurs valeurs possibles.
# La première valeur sert de référence dans les analyses (ex. « aucun » engrais).
CATEGORIES <- list(
  variete     = c("Metz", "Nancy"),
  departement = c("54", "55", "57", "88"),
  exposition  = c("autre", "sud"),
  irrigation  = c("non", "oui"),
  engrais     = c("aucun", "organique", "mineral"),
  tavelure    = c("non", "oui")
)


# --- Lire une livraison ---
#
# Renvoie le tableau de la commande, ou NULL si elle n'est pas encore livrée.

lire_livraison <- function(numero) {

  chemin <- paste0("data/raw/commande_", ID_GROUPE, "_", numero, ".csv")

  if (!file.exists(chemin)) {
    cat("commande", numero, ": pas encore livrée\n")
    return(NULL)
  }

  livraison <- read.csv(chemin)

  for (colonne in COLONNES_FICHE) {
    if (!(colonne %in% names(livraison))) {
      stop("commande ", numero, " : colonne absente du fichier : ", colonne)
    }
  }

  # Garder la trace de la commande d'origine.
  livraison$commande <- numero

  # Une mesure non achetée vaut NA (« valeur absente »), surtout pas 0 :
  # un 0 entrerait dans les moyennes.
  for (mesure in COLONNES_MESURES) {
    if (!(mesure %in% names(livraison))) {
      livraison[[mesure]] <- NA
    }
  }

  # Transformer les catégories en facteurs. Une valeur imprévue (faute de
  # frappe) devient NA, on arrête donc le script si un NA apparaît.
  for (colonne in names(CATEGORIES)) {
    avant <- livraison[[colonne]]
    apres <- factor(avant, levels = CATEGORIES[[colonne]])

    if (any(is.na(apres) & !is.na(avant))) {
      stop("commande ", numero, " : valeur imprévue dans la colonne ", colonne)
    }

    livraison[[colonne]] <- apres
  }

  cat("commande", numero, ":", nrow(livraison), "arbres\n")

  return(livraison)
}


# --- Contrôler un tableau ---
#
# Arrête le script si un arbre est en double ou si une fiche est incomplète.

controler <- function(tableau, nom) {

  if (is.null(tableau)) {
    stop(nom, " : aucune livraison trouvée dans data/raw/")
  }

  # Un arbre compté deux fois fausserait les effectifs et les tests.
  doublons <- tableau$id[duplicated(tableau$id)]

  if (length(doublons) > 0) {
    stop(nom, " : arbres en double : ", paste(doublons, collapse = ", "))
  }

  if (any(is.na(tableau[COLONNES_FICHE]))) {
    stop(nom, " : au moins une fiche d'arbre est incomplète")
  }

  cat(nom, ":", nrow(tableau), "arbres, aucun doublon, fiches complètes\n")
}


# --- Construire les deux tableaux ---

cat("\n=== Import des livraisons ===\n")

# Empiler les commandes de l'échantillon. rbind() ignore les NULL, donc les
# commandes pas encore livrées.
echantillon <- NULL

for (numero in COMMANDES_ECHANTILLON) {
  echantillon <- rbind(echantillon, lire_livraison(numero))
}

experience <- lire_livraison(COMMANDE_EXPERIENCE)

controler(echantillon, "echantillon")
controler(experience, "experience")

# Ne garder dans chaque tableau que les mesures qui le concernent.
echantillon <- echantillon[c("commande", COLONNES_FICHE,
                             "sucre_brix", "calibre_g", "tavelure")]
experience  <- experience[c("commande", COLONNES_FICHE, "rendement_kg")]


# --- Résumé, à reprendre dans le rapport ---

cat("\nMesures disponibles :\n")
cat("  sucre (M1, M3) :", sum(!is.na(echantillon$sucre_brix)), "arbres\n")
cat("  tavelure (M2)  :", sum(!is.na(echantillon$tavelure)), "arbres\n")
cat("  rendement (M4) :", sum(!is.na(experience$rendement_kg)), "arbres\n")

cat("\nArbres par engrais dans l'expérience :\n")
print(table(experience$engrais))

# RÉSULTAT au 27/12/2026 (commandes 1 et 2 livrées)
#   echantillon : 60 arbres, sucre et tavelure mesurés sur les 60
#   experience  : 90 arbres, 30 par engrais, rendement mesuré sur les 90
#   aucun doublon, aucune fiche incomplète
