# =============================================================================
# M5 — Prévision (analyse principale : régression simple)
#
# À lancer depuis la racine du projet :
#   Rscript R/50_M5_prevision.R
#
# Question : un verger de 15 ans, à 400 m, exposé sud, non irrigué et sans
# engrais. Quel rendement par arbre espérer ? Et avec l'irrigation ?
#
# Données : `experience` (commande 2), 90 arbres.
#
# Méthode, avec les outils du cours :
#   1. Garder les arbres qui ressemblent au verger : sans eau ni engrais
#   2. Régression simple du rendement sur l'âge (CM6)
#   3. Conditions d'application, sur les résidus
#   4. Prédiction à 15 ans
#   5. La variété, que le producteur ne précise pas
#   6. L'irrigation : écart brut entre arbres irrigués et non irrigués
#
# La régression multiple, seulement citée en cours, est à part :
# R/51_M5_regression_multiple.R.
# =============================================================================

if (!exists("experience")) {
  source("R/01_import_nettoyage.R")
}

cat("\n=== M5 : prévision, régression simple ===\n")


# --- 1. Les arbres comparables au verger -------------------------------------

sans_engrais <- subset(experience, engrais == "aucun")
comparables  <- subset(sans_engrais, irrigation == "non")

cat("\nArbres sans eau ni engrais :", nrow(comparables), "\n")
cat("  âge      : de", min(comparables$age), "à", max(comparables$age), "ans\n")
cat("  altitude : de", min(comparables$altitude), "à", max(comparables$altitude),
    "m, moyenne", round(mean(comparables$altitude)), "m\n")
cat("  exposés sud :", sum(comparables$exposition == "sud"), "\n")

# RÉSULTAT : 20 arbres de 5 à 29 ans, 321 m en moyenne, 9 exposés sud.
# CONCLUSION : 15 ans est bien dans les âges observés, on n'extrapole pas.


# --- 2. Régression du rendement sur l'âge ------------------------------------
#
# rendement = b0 + b1 x âge + erreur
# H0 : b1 = 0, le rendement ne dépend pas de l'âge.

regression_simple <- lm(rendement_kg ~ age, data = comparables)

cat("\n")
print(summary(regression_simple))

# RÉSULTAT : rendement = 9,6 + 0,49 x âge ; pente p < 0,001 ; R² = 0,56 ;
#            écart-type résiduel 3,4 kg.


# --- 3. Conditions d'application ---------------------------------------------

residus_simple <- residuals(regression_simple)

cat("Shapiro-Wilk sur les résidus : p =",
    round(shapiro.test(residus_simple)$p.value, 2), "\n")

png("rapport/figures/m5_residus_simple.png", width = 1800, height = 900, res = 200)
par(mfrow = c(1, 2))
plot(fitted(regression_simple), residus_simple, col = "firebrick", xlab = "Valeurs ajustées (kg)",
     ylab = "Résidus (kg)", main = "Résidus et valeurs ajustées")
abline(h = 0, lty = 2)
qqnorm(residus_simple, col = "firebrick", main = "QQ-plot des résidus",
       xlab = "Quantiles théoriques", ylab = "Quantiles observés")
qqline(residus_simple, lty = 2)
invisible(dev.off())

# Le QQ-plot dessine une légère sigmoïde, comme en mission 4. On cherche si une
# variable oubliée l'explique (la variété est testée à l'étape 5).

avec_age_carre <- update(regression_simple, . ~ . + I(age^2))

cat("effet de l'âge courbe ?      : p =",
    round(anova(regression_simple, avec_age_carre)[2, "Pr(>F)"], 2), "\n")
cat("résidus et altitude          : corrélation",
    round(cor(residus_simple, comparables$altitude), 2), ", p =",
    round(cor.test(residus_simple, comparables$altitude)$p.value, 2), "\n")
cat("résidus et exposition        : p =",
    round(t.test(residus_simple ~ comparables$exposition)$p.value, 2), "\n")

# RÉSULTAT : Shapiro p = 0,20 ; âge courbe p = 0,30 ; altitude p = 0,33 ;
#            exposition p = 0,79.
# CONCLUSION : la normalité n'est pas rejetée, et aucune variable n'explique la
# forme du QQ-plot de façon démontrée. Avec 20 arbres, un petit effet peut
# toutefois échapper à ces tests.


# --- 4. Prédiction à 15 ans --------------------------------------------------
#
# confidence : rendement MOYEN des arbres de 15 ans
# prediction : rendement d'UN arbre de 15 ans (ce que demande le sujet)

verger <- data.frame(age = 15)

cat("\nRendement moyen à 15 ans, IC à 95 % :\n")
print(round(predict(regression_simple, verger, interval = "confidence"), 1))

cat("\nRendement d'un arbre de 15 ans, intervalle de prédiction à 95 % :\n")
print(round(predict(regression_simple, verger, interval = "prediction"), 1))

# RÉSULTAT : 16,9 kg ; IC de la moyenne [15,2 ; 18,6] ; prédiction [9,5 ; 24,3].


# --- 5. La variété change-t-elle la prévision ? ------------------------------
#
# On compare les résidus : la variété explique-t-elle ce que l'âge laisse ?

test_variete <- t.test(residus_simple ~ comparables$variete)

cat("\nRésidu moyen, Metz et Nancy :", round(test_variete$estimate, 2),
    "; p =", round(test_variete$p.value, 2), "\n")

# RÉSULTAT : -0,41 et +0,22 kg, p = 0,65.
# CONCLUSION : aucune différence démontrée, on garde une seule prévision.


# --- 6. L'irrigation : écart brut --------------------------------------------

test_irrigation <- t.test(rendement_kg ~ irrigation, data = sans_engrais)

cat("\nArbres sans engrais, selon l'irrigation :\n")
print(aggregate(cbind(age, altitude, rendement_kg) ~ irrigation,
                data = sans_engrais, FUN = function(x) round(mean(x), 1)))
cat("p =", signif(test_irrigation$p.value, 2),
    "; IC de l'écart (oui - non) :", round(-rev(test_irrigation$conf.int), 1), "\n")

# RÉSULTAT : 31,1 kg contre 18,1 kg, soit +13,0 kg [7,7 ; 18,3].
#   Mais les arbres irrigués ont 23,2 ans en moyenne contre 17,5, et poussent à
#   205 m contre 321 m.
# CONCLUSION : cet écart mélange l'eau, l'âge et l'altitude. On ne peut pas
# l'attribuer à l'irrigation. C'est ce qui motive la régression multiple.


# --- Figure pour le rapport --------------------------------------------------

ages    <- data.frame(age = seq(min(comparables$age), max(comparables$age), length.out = 100))
moyenne <- predict(regression_simple, ages, interval = "confidence")
arbre   <- predict(regression_simple, ages, interval = "prediction")

png("rapport/figures/m5_regression_simple.png", width = 1400, height = 1000, res = 200)
plot(comparables$age, comparables$rendement_kg, pch = 19, ylim = c(0, 35),
     xlab = "Âge (années)", ylab = "Rendement (kg/arbre)",
     main = "Arbres sans eau ni engrais")
lines(ages$age, moyenne[, "fit"], lwd = 2)
matlines(ages$age, moyenne[, c("lwr", "upr")], lty = 2, col = "steelblue")
matlines(ages$age, arbre[, c("lwr", "upr")], lty = 3, col = "darkorange")
abline(v = 15, col = "grey70")
legend("topleft", bty = "n", cex = 0.8, lty = c(1, 2, 3), lwd = c(2, 1, 1),
       col = c("black", "steelblue", "darkorange"),
       legend = c("droite de régression", "IC de la moyenne", "intervalle de prédiction"))
invisible(dev.off())
