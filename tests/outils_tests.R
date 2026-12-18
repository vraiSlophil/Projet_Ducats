# =============================================================================
# outils_tests.R — fonctions de vérification communes aux tests
# =============================================================================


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
