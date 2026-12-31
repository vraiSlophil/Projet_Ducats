# =============================================================================
# M2 — Label tavelure
#
# À lancer depuis la racine du projet :
#   Rscript R/20_M2_tavelure.R
#
# Question : peut-on affirmer, au risque de 5 %, que moins de 15 % des arbres
# sont atteints de tavelure ?
#
# Données : `echantillon`, les 145 arbres tirés au hasard et inspectés
# (commandes 1, 3 et 4).
#
# LE TEST N'EST FAIT QU'UNE FOIS, quand les trois commandes sont livrées. Tester
# à 100 arbres, puis de nouveau à 145, donnerait deux chances de conclure à
# tort : le risque dépasserait 5 %. Avant la livraison 4, le script calcule
# seulement la règle de décision, sans regarder les résultats.
#
# Méthode, avec les outils du cours :
#   1. Règle de décision, fixée avant de voir les données
#   2. Test binomial exact, unilatéral (CM4)
#   3. Taille d'effet : proportion observée et intervalle de Wilson (CM2)
#   4. Si on ne peut pas conclure : puissance, effectif et coût nécessaires
# =============================================================================

if (!exists("echantillon")) {
  source("R/01_import_nettoyage.R")
}

ALPHA      <- 0.05
P_LABEL    <- 0.15   # proportion maximale exigée par le label
N_PREVU_M2 <- 145    # commandes 1, 3 et 4 : 60 + 40 + 45

cat("\n=== M2 : tavelure ===\n")


# --- 1. Règle de décision ----------------------------------------------------
#
# H0 : p = 0,15 (le label n'est pas respecté)
# H1 : p < 0,15 (ce qu'on veut prouver)
#
# Sous H0, le nombre d'arbres tavelés suit une loi binomiale (145 ; 0,15). On
# rejette H0 si ce nombre est assez petit pour être improbable sous H0.

nombres_possibles <- 0:N_PREVU_M2
p_values          <- pbinom(nombres_possibles, N_PREVU_M2, P_LABEL)
seuil_taveles     <- max(nombres_possibles[p_values <= ALPHA])

cat("\nsous H0, on attend", P_LABEL * N_PREVU_M2, "arbres tavelés sur", N_PREVU_M2, "\n")
cat("on rejette H0 jusqu'à", seuil_taveles, "arbres tavelés\n")
cat("  p-value pour", seuil_taveles, "arbres :", round(p_values[seuil_taveles + 1], 3), "\n")
cat("  p-value pour", seuil_taveles + 1, "arbres :", round(p_values[seuil_taveles + 2], 3), "\n")

# Puissance : probabilité de pouvoir conclure, selon la vraie proportion.
proportions_vraies <- c(0.05, 0.08, 0.10)
puissances         <- pbinom(seuil_taveles, N_PREVU_M2, proportions_vraies)

cat("puissance si la vraie proportion est de 5, 8 ou 10 % :",
    round(100 * puissances), "%\n")

# RÉSULTAT : 21,75 arbres attendus sous H0. On rejette H0 jusqu'à 14 arbres
#            (p = 0,040) ; à 15, on ne conclut pas (p = 0,068).
#            Puissance : 99 %, 82 % et 51 %.
# CONCLUSION : on a de bonnes chances de conclure si la tavelure touche au plus
# 8 % des arbres, et une chance sur deux seulement à 10 %.


# --- Figure : la règle de décision -------------------------------------------

tracer_regle <- function(n_observe = NULL) {

  x        <- 0:45
  couleurs <- ifelse(x <= seuil_taveles, "grey30", "grey85")

  png("rapport/figures/m2_decision.png", width = 1600, height = 1000, res = 200)
  par(mar = c(4.5, 4.5, 3, 1))

  # barplot() renvoie la position de chaque barre, utile pour placer le trait.
  positions <- barplot(dbinom(x, N_PREVU_M2, P_LABEL), names.arg = x, col = couleurs,
                       xlab = paste("Nombre d'arbres tavelés sur", N_PREVU_M2),
                       ylab = "Probabilité", main = "Si 15 % des arbres étaient tavelés")

  legendes <- c(paste("on peut affirmer « moins de 15 % » (0 à", paste0(seuil_taveles, ")")),
                "on ne peut pas conclure")

  if (is.null(n_observe)) {
    legend("topright", bty = "n", cex = 0.8, legend = legendes, fill = c("grey30", "grey85"))
  } else {
    abline(v = positions[n_observe + 1], lwd = 2, lty = 2, col = "firebrick")
    legend("topright", bty = "n", cex = 0.8,
           legend = c(legendes, paste("observé :", n_observe)),
           fill = c("grey30", "grey85", NA), border = c("black", "black", NA),
           lty = c(NA, NA, 2), lwd = 2, col = c(NA, NA, "firebrick"))
  }

  invisible(dev.off())
}


# --- 2 à 4. Le test, une seule fois ------------------------------------------

inspectes <- echantillon$tavelure[!is.na(echantillon$tavelure)]

if (length(inspectes) < N_PREVU_M2) {

  cat("\n", length(inspectes), " arbres inspectés sur ", N_PREVU_M2, " : test non lancé, ",
      "on attend la commande 4\n", sep = "")
  tracer_regle()

} else {

  n_inspectes <- length(inspectes)
  n_taveles   <- sum(inspectes == "oui")

  # La règle ci-dessus n'est valable que pour l'effectif prévu.
  stopifnot(n_inspectes == N_PREVU_M2)

  # Test binomial exact, celui sur lequel on conclut.
  test_exact <- binom.test(n_taveles, n_inspectes, p = P_LABEL, alternative = "less")

  cat("\narbres tavelés :", n_taveles, "sur", n_inspectes, "soit",
      round(100 * n_taveles / n_inspectes, 1), "%\n")
  cat("test binomial exact : p =", round(test_exact$p.value, 3), "\n")

  # Contrôle avec l'approximation normale (CM4), valable car n x 0,15 >= 5.
  test_approche <- prop.test(n_taveles, n_inspectes, p = P_LABEL,
                             alternative = "less", correct = FALSE)
  cat("prop.test, pour contrôle : p =", round(test_approche$p.value, 3), "\n")

  # Taille d'effet : la proportion et son intervalle de Wilson.
  # Il laisse 2,5 % de risque de chaque côté, le test 5 % d'un seul côté : le haut
  # de l'intervalle peut donc dépasser 15 % alors que le test rejette H0 (c'est le
  # cas pour 14 arbres). On conclut avec le test.
  ic_tavelure <- prop.test(n_taveles, n_inspectes, correct = FALSE)$conf.int
  cat("IC de Wilson à 95 % : [", round(100 * ic_tavelure[1], 1), "% ;",
      round(100 * ic_tavelure[2], 1), "% ]\n")

  if (test_exact$p.value <= ALPHA) {
    cat("DÉCISION : H0 rejetée, on peut affirmer que moins de 15 % des arbres",
        "sont tavelés\n")
  } else {
    cat("DÉCISION : H0 non rejetée, les données ne permettent pas de conclure\n")

    # Effectif pour 80 % de puissance (formule normale du CM4) et son coût,
    # dans une seule commande d'inspection.
    cat("\neffectif et coût nécessaires pour 80 % de puissance :\n")
    for (p_vraie in c(0.08, 0.10, 0.12)) {
      numerateur <- qnorm(1 - ALPHA) * sqrt(P_LABEL * (1 - P_LABEL)) +
                    qnorm(0.80) * sqrt(p_vraie * (1 - p_vraie))
      n_requis   <- ceiling((numerateur / (P_LABEL - p_vraie))^2)
      cat("  si p =", 100 * p_vraie, "% :", n_requis, "arbres,",
          cout_commande("observation", n_requis, "inspection"), "DL\n")
    }
  }

  tracer_regle(n_taveles)
}

# RÉSULTAT : à compléter après la livraison de la commande 4.
# CONCLUSION : à compléter après la livraison de la commande 4.
