# =============================================================================
# M1 — Taux de sucre
#
# À lancer depuis la racine du projet :
#   Rscript R/10_M1_sucre.R
#
# Question : quel est le taux de sucre moyen des mirabelles de Lorraine, avec une
# marge d'au plus 0,5 °Brix à 95 % ?
#
# Données : `echantillon`, les arbres tirés au hasard qui sont passés au
# laboratoire (commandes 1 et 3). La commande 4 ne mesure pas le sucre.
#
# Méthode, avec les outils du cours :
#   1. Décrire l'échantillon
#   2. Intervalle de confiance de Student (CM2)
#   3. Conditions d'application : normalité et taille de l'échantillon
# =============================================================================

if (!exists("echantillon")) {
  source("R/01_import_nettoyage.R")
}

MARGE_MAX <- 0.5   # °Brix, imposée par le sujet

cat("\n=== M1 : taux de sucre ===\n")


# --- 1. L'échantillon --------------------------------------------------------

# Garder les arbres mesurés : le sucre vaut NA quand il n'a pas été acheté.
sucre <- echantillon$sucre_brix[!is.na(echantillon$sucre_brix)]

n_sucre       <- length(sucre)
moyenne_sucre <- mean(sucre)
sd_sucre      <- sd(sucre)

cat("\narbres mesurés :", n_sucre, "\n")
cat("moyenne :", round(moyenne_sucre, 2), "°Brix ; écart-type :", round(sd_sucre, 2),
    "°Brix\n")
cat("de", min(sucre), "à", max(sucre), "°Brix ; médiane :", median(sucre), "\n")


# --- 2. Intervalle de confiance ----------------------------------------------
#
# L'écart-type de toute la population est inconnu : on l'estime sur les arbres
# mesurés, et on utilise donc la loi de Student à n - 1 degrés de liberté.
#   marge = t x s / racine(n)

t_sucre     <- qt(0.975, df = n_sucre - 1)
marge_sucre <- t_sucre * sd_sucre / sqrt(n_sucre)

cat("\nt =", round(t_sucre, 3), "; marge =", round(marge_sucre, 2), "°Brix\n")
cat("objectif (marge d'au plus", MARGE_MAX, ") atteint :",
    ifelse(marge_sucre <= MARGE_MAX, "oui", "non"), "\n")

# t.test() fait le même calcul : on vérifie que les deux concordent.
ic_sucre <- t.test(sucre, conf.level = 0.95)$conf.int

cat("IC à 95 % : [", round(ic_sucre[1], 2), ";", round(ic_sucre[2], 2), "] °Brix\n")
stopifnot(all.equal(ic_sucre[2] - moyenne_sucre, marge_sucre))

# RÉSULTAT : 100 arbres, moyenne 16,56 °Brix, écart-type 1,37 °Brix.
#            Marge 0,27 °Brix ; IC à 95 % [16,28 ; 16,83].
# CONCLUSION : le taux de sucre moyen est de 16,6 °Brix, à 0,3 près. L'objectif
# du sujet (0,5) est atteint.


# --- 3. Conditions d'application ---------------------------------------------
#
# Student suppose des valeurs normales. Avec au moins 30 arbres, le théorème
# central limite rend l'intervalle fiable même si ce n'est pas tout à fait vrai.

cat("\nShapiro-Wilk : p =", round(shapiro.test(sucre)$p.value, 2), "\n")

png("rapport/figures/m1_sucre.png", width = 1800, height = 950, res = 200)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))

hist(sucre, col = "grey85", xlab = "Taux de sucre (°Brix)", ylab = "Nombre d'arbres",
     main = "Répartition du sucre")
abline(v = moyenne_sucre, lwd = 2)
abline(v = ic_sucre, lty = 2, lwd = 2)

qqnorm(sucre, col = "firebrick", main = "QQ-plot du sucre",
       xlab = "Quantiles théoriques", ylab = "Quantiles observés (°Brix)")
qqline(sucre, lty = 2)
invisible(dev.off())

# RÉSULTAT : Shapiro p = 0,85 ; 100 arbres.
# CONCLUSION : la normalité n'est pas rejetée, et l'échantillon est assez grand
# pour que l'intervalle reste fiable même sans elle.
