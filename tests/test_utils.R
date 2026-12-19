# =============================================================================
# test_utils.R — vérifie ID_GROUPE et cout_commande()
#
# À lancer depuis la racine du projet :
#   Rscript tests/test_utils.R
# =============================================================================

source("R/utils.R")


# --- Outils de vérification ---

# Arrête tout si la valeur obtenue n'est pas celle attendue.
verifier_egal <- function(obtenu, attendu, libelle) {
  if (!identical(obtenu, attendu)) {
    stop("ÉCHEC « ", libelle, " » : obtenu ", obtenu, ", attendu ", attendu)
  }
}

# Arrête tout si l'expression NE provoque PAS d'erreur.
# R n'évalue un argument qu'au moment où on s'en sert : l'appel passé dans
# `expression` ne s'exécute donc qu'à l'intérieur de tryCatch(), qui
# intercepte l'erreur au lieu d'arrêter le script.
verifier_erreur <- function(expression, libelle) {
  a_echoue <- tryCatch(
    {
      expression
      FALSE
    },
    error = function(e) TRUE
  )

  if (!a_echoue) {
    stop("ÉCHEC « ", libelle, " » : une erreur était attendue")
  }
}


# --- Identifiant du groupe ---

verifier_egal(ID_GROUPE, "32310008-32622155", "numéros croissants séparés par un tiret")


# --- Exemples chiffrés du sujet (réponses de référence) ---

verifier_egal(cout_commande("observation", 50, c("rendement", "inspection")), 270,
              "exemple du catalogue")

verifier_egal(cout_commande("observation", 60, c("rendement", "inspection")), 320,
              "exemple de courriel n°1")

verifier_egal(cout_commande("observation", 40, "laboratoire", ciblage = TRUE), 300,
              "exemple de courriel n°2, avec ciblage")

verifier_egal(cout_commande("complement", 25, "laboratoire"), 120,
              "exemple de courriel n°3, complément")

verifier_egal(cout_commande("experience", 45), 335,
              "exemple de courriel n°4, expérience")


# --- Plan A : 4 commandes pour exactement 1 400 DL ---

commande_1 <- cout_commande("observation", 60, c("laboratoire", "inspection"))
commande_2 <- cout_commande("experience",  90)
commande_3 <- cout_commande("observation", 40, c("laboratoire", "inspection"))
commande_4 <- cout_commande("observation", 45, "inspection")

verifier_egal(commande_1, 380, "plan A, commande 1")
verifier_egal(commande_2, 650, "plan A, commande 2")
verifier_egal(commande_3, 260, "plan A, commande 3")
verifier_egal(commande_4, 110, "plan A, commande 4")

verifier_egal(commande_1 + commande_2 + commande_3 + commande_4, BUDGET_INITIAL,
              "plan A, budget entièrement dépensé")


# --- Autres cas valides ---

verifier_egal(cout_commande("observation", 1), 21,
              "fiche seule")

verifier_egal(cout_commande("complement", 99, c("laboratoire", "inspection")), 515,
              "complément : la fiche n'est pas repayée")

verifier_egal(cout_commande("observation", 10, c("inspection", "laboratoire")),
              cout_commande("observation", 10, c("laboratoire", "inspection")),
              "l'ordre des mesures ne change rien")


verifier_egal(cout_commande("experience", 84, ciblage = TRUE), 776,
              "expérience avec ciblage : 7 + 2 DL par arbre")


# --- Cas refusés ---

# Type de commande
verifier_erreur(cout_commande("labo", 10), "type inconnu")
verifier_erreur(cout_commande("exp", 10),  "type abrégé")

# Nombre d'arbres
verifier_erreur(cout_commande("observation", 0),        "zéro arbre")
verifier_erreur(cout_commande("observation", -3),       "nombre négatif")
verifier_erreur(cout_commande("observation", 2.5),      "nombre décimal")
verifier_erreur(cout_commande("observation", c(10, 20)), "plusieurs nombres")
verifier_erreur(cout_commande("observation", NA),       "nombre manquant")
verifier_erreur(cout_commande("observation", "60"),     "nombre écrit en texte")

# Mesures et ciblage
verifier_erreur(cout_commande("observation", 10, "labo"),
                "mesure mal orthographiée")
verifier_erreur(cout_commande("observation", 10, c("inspection", "inspection")),
                "mesure en double")
verifier_erreur(cout_commande("observation", 10, ciblage = NA),
                "ciblage manquant")

# Complément
verifier_erreur(cout_commande("complement", 10),
                "complément sans mesure")
verifier_erreur(cout_commande("complement", 10, "laboratoire", ciblage = TRUE),
                "complément avec ciblage")

# Expérience
verifier_erreur(cout_commande("experience", 10, "rendement"),
                "expérience : rendement payé deux fois")
verifier_erreur(cout_commande("experience", 10, "laboratoire"),
                "expérience avec une mesure en plus")


cat("test_utils.R : tous les tests passent\n")
