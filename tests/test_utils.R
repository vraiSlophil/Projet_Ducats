# =============================================================================
# test_utils.R — vérifie cout_commande() (à lancer depuis la racine du projet)
#   Rscript tests/test_utils.R
# =============================================================================

source("R/utils.R")

# Échoue si l'expression ne lève pas d'erreur.
verifier_erreur <- function(expr, libelle) {
  a_echoue <- tryCatch({
    force(expr)
    FALSE
  }, error = function(e) TRUE)
  if (!a_echoue) stop("expected an error: ", libelle)
}

# --- Identifiant du groupe : numéros d'étudiant croissants, séparés par un tiret ---
stopifnot(identical(ID_GROUPE, "32310008-32622155"))

# --- Exemples chiffrés du sujet (réponses de référence) ---
stopifnot(
  cout_commande("observation", 50, c("rendement", "inspection")) == 270,
  cout_commande("observation", 60, c("rendement", "inspection")) == 320,
  cout_commande("observation", 40, "laboratoire", ciblage = TRUE) == 300,
  cout_commande("complement", 25, "laboratoire") == 120,
  cout_commande("experience", 45) == 335
)

# --- Plan A : 4 commandes pour exactement 1 400 DL ---
cout_plan_a <- c(
  cout_commande("observation", 60, c("laboratoire", "inspection")),
  cout_commande("experience", 90),
  cout_commande("observation", 40, c("laboratoire", "inspection")),
  cout_commande("observation", 45, "inspection")
)
stopifnot(
  identical(cout_plan_a, c(380, 650, 260, 110)),
  sum(cout_plan_a) == BUDGET_INITIAL
)

# --- Autres cas valides ---
stopifnot(
  cout_commande("observation", 1) == FRAIS_DOSSIER + PRIX_FICHE,          # fiche seule
  cout_commande("complement", 99, c("laboratoire", "inspection")) == 515, # pas de fiche
  cout_commande("observation", 10, c("inspection", "laboratoire")) ==
    cout_commande("observation", 10, c("laboratoire", "inspection"))      # ordre indifférent
)

# --- Cas refusés ---
verifier_erreur(cout_commande("labo", 10), "unknown order type")
verifier_erreur(cout_commande("exp", 10), "abbreviated order type")
verifier_erreur(cout_commande("observation", 10, "labo"), "unknown measure")
verifier_erreur(cout_commande("observation", 10, c("inspection", "inspection")),
                "duplicated measure")
verifier_erreur(cout_commande("observation", 0), "zero trees")
verifier_erreur(cout_commande("observation", -3), "negative trees")
verifier_erreur(cout_commande("observation", 2.5), "fractional trees")
verifier_erreur(cout_commande("observation", c(10, 20)), "several counts")
verifier_erreur(cout_commande("observation", NA_real_), "missing count")
verifier_erreur(cout_commande("observation", "60"), "count as text")
verifier_erreur(cout_commande("observation", 10, ciblage = NA), "missing ciblage")
verifier_erreur(cout_commande("complement", 10), "complement without measure")
verifier_erreur(cout_commande("complement", 10, "laboratoire", ciblage = TRUE),
                "complement with ciblage")
verifier_erreur(cout_commande("experience", 10, "rendement"),
                "experiment with yield paid twice")
verifier_erreur(cout_commande("experience", 10, "laboratoire"),
                "experiment with extra measure")
verifier_erreur(cout_commande("experience", 10, ciblage = TRUE),
                "experiment with ciblage (price not stated)")

cat("test_utils.R : tous les tests passent\n")
