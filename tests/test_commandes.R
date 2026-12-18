# =============================================================================
# test_commandes.R — vérifie le registre des commandes
#
# À lancer depuis la racine du projet :
#   Rscript tests/test_commandes.R
# =============================================================================

source("R/utils.R")
source("R/commandes.R")
source("tests/outils_tests.R")


# --- Plan A, tel que préparé pour la réunion de cadrage ---

commande_1 <- nouvelle_commande(
  type          = "observation",
  n_arbres      = 60,
  mesures       = c("laboratoire", "inspection"),
  missions      = c("M1", "M2", "M3"),
  justification = "M1, M2, M3 : échantillon aléatoire commun",
  date_envoi    = "2026-12-21 09:00"
)

commande_2 <- nouvelle_commande(
  type          = "experience",
  n_arbres      = 90,
  effectifs     = c(aucun = 30, organique = 30, mineral = 30),
  missions      = c("M4", "M5"),
  justification = "M4 : ANOVA et Tukey sur un engrais attribué au hasard",
  date_envoi    = "2026-12-21 09:30"
)

commande_3 <- nouvelle_commande(
  type          = "observation",
  n_arbres      = 40,
  mesures       = c("laboratoire", "inspection"),
  missions      = c("M1", "M2", "M3"),
  justification = "Complète l'échantillon aléatoire à 100 arbres"
)

commande_4 <- nouvelle_commande(
  type          = "observation",
  n_arbres      = 45,
  mesures       = "inspection",
  missions      = "M2",
  justification = "M2 : renforce le test de proportion"
)

plan_a <- list(commande_1, commande_2, commande_3, commande_4)
bilan  <- bilan_registre(plan_a)

verifier_egal(bilan$numero,      1:4,                     "numéros = ordre du registre")
verifier_egal(bilan$cout,        c(380, 650, 260, 110),   "coûts du plan A")
verifier_egal(bilan$solde_avant, c(1400, 1020, 370, 110), "soldes avant commande")
verifier_egal(bilan$solde_apres, c(1020, 370, 110, 0),    "soldes après commande")
verifier_egal(bilan$mesures[2],  "aucune",                "expérience : rendement inclus")
verifier_egal(solde_restant(plan_a), 0,                   "plan A : budget épuisé")


# --- Autres cas valides ---

verifier_egal(solde_restant(list()), BUDGET_INITIAL, "registre vide")
verifier_egal(nrow(bilan_registre(list())), 0L,      "bilan d'un registre vide")

# Exemple de courriel n°2 du sujet : ciblage sur la variété pour M3.
avec_ciblage <- nouvelle_commande("observation", 40, "laboratoire",
                                  ciblage = "variete = Metz", missions = "M3",
                                  justification = "M3 : équilibrer Metz et Nancy")
verifier_egal(avec_ciblage$cout, 300, "ciblage facturé 2 DL par arbre")

# M5 avec un rendement mesuré en observation.
pour_m5 <- nouvelle_commande("observation", 50, "rendement", missions = "M5",
                             justification = "M5 : régression du rendement")
verifier_egal(pour_m5$cout, 220, "observation avec rendement")

# Envoi exactement à la date limite : accepté.
a_midi <- nouvelle_commande("observation", 10, "inspection", missions = "M2",
                            justification = "dernière minute",
                            date_envoi = "2027-01-05 12:00")
verifier_egal(nrow(bilan_registre(list(a_midi))), 1L, "envoi à midi pile")


# --- Règles du registre ---

# 5 petites commandes de 40 DL : le budget suffit, seule la limite de 4 bloque.
petite <- nouvelle_commande("observation", 10, "inspection", missions = "M2",
                            justification = "petite commande")
verifier_egal(nrow(bilan_registre(list(petite, petite, petite, petite))), 4L,
              "4 commandes acceptées")
verifier_erreur(bilan_registre(list(petite, petite, petite, petite, petite)),
                "plus de 4 commandes")

trop_chere <- nouvelle_commande("observation", 46, "inspection", missions = "M2",
                                justification = "dépasse le solde de 2 DL")
verifier_erreur(bilan_registre(list(commande_1, commande_2, commande_3, trop_chere)),
                "coût supérieur au solde")

en_retard <- nouvelle_commande("observation", 10, "inspection", missions = "M2",
                               justification = "trop tard",
                               date_envoi = "2027-01-05 12:01")
verifier_erreur(bilan_registre(list(en_retard)), "envoi après la date limite")

verifier_erreur(bilan_registre(list(commande_2, commande_1)),
                "registre dans le désordre")


# --- Description d'une commande ---

# Date
verifier_erreur(nouvelle_commande("observation", 10, "inspection", missions = "M2",
                                  justification = "x", date_envoi = "21/12/2026"),
                "date au mauvais format")

# Ciblage et justification
verifier_erreur(nouvelle_commande("observation", 10, "inspection", ciblage = "",
                                  missions = "M2", justification = "x"),
                "ciblage vide")
verifier_erreur(nouvelle_commande("observation", 10, "inspection", missions = "M2"),
                "justification absente")

# Missions
verifier_erreur(nouvelle_commande("observation", 10, "inspection",
                                  justification = "x"),
                "aucune mission")
verifier_erreur(nouvelle_commande("observation", 10, "inspection", missions = "M6",
                                  justification = "x"),
                "mission inconnue")
verifier_erreur(nouvelle_commande("observation", 10, "inspection", missions = "M1",
                                  justification = "x"),
                "M1 sans laboratoire")
verifier_erreur(nouvelle_commande("observation", 10, "laboratoire", missions = "M2",
                                  justification = "x"),
                "M2 sans inspection")
verifier_erreur(nouvelle_commande("observation", 10, "inspection", missions = "M3",
                                  justification = "x"),
                "M3 sans laboratoire")
verifier_erreur(nouvelle_commande("observation", 10, "rendement", missions = "M4",
                                  justification = "x"),
                "M4 par observation")
verifier_erreur(nouvelle_commande("observation", 10, "inspection", missions = "M5",
                                  justification = "x"),
                "M5 sans rendement")

# Effectifs d'une expérience
verifier_erreur(nouvelle_commande("experience", 90, missions = "M4",
                                  justification = "x"),
                "expérience sans effectifs")
verifier_erreur(nouvelle_commande("experience", 90,
                                  effectifs = c(aucun = 30, organique = 30, mineral = 25),
                                  missions = "M4", justification = "x"),
                "effectifs qui ne totalisent pas n_arbres")
verifier_erreur(nouvelle_commande("experience", 60,
                                  effectifs = c(aucun = 30, organique = 30),
                                  missions = "M4", justification = "x"),
                "un engrais manquant")
verifier_erreur(nouvelle_commande("experience", 90,
                                  effectifs = c(aucun = 30, organique = 30, minéral = 30),
                                  missions = "M4", justification = "x"),
                "nom d'engrais mal écrit")
verifier_erreur(nouvelle_commande("experience", 61,
                                  effectifs = c(aucun = 30, organique = 30, mineral = 1),
                                  missions = "M4", justification = "x"),
                "un seul arbre pour un engrais")
verifier_erreur(nouvelle_commande("experience", 90,
                                  effectifs = c(aucun = 30.5, organique = 30, mineral = 29.5),
                                  missions = "M4", justification = "x"),
                "effectif décimal")
verifier_erreur(nouvelle_commande("observation", 10, "inspection",
                                  effectifs = c(aucun = 4, organique = 3, mineral = 3),
                                  missions = "M2", justification = "x"),
                "effectifs hors expérience")


cat("test_commandes.R : tous les tests passent\n")
