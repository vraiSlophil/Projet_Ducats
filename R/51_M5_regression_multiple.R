# =============================================================================
# M5 — Prévision (analyse complémentaire : régression multiple)
#
# À lancer depuis la racine du projet :
#   Rscript R/51_M5_regression_multiple.R
#
# Question : que devient la prévision si on tient compte de tout ce que l'on sait
# du verger, et pas seulement de son âge ?
#
# La régression multiple est citée dans le CM6 sans y être enseignée. C'est la
# régression simple avec plusieurs variables, et la même famille de modèle que
# l'ANCOVA de la mission 4.
#
# POURQUOI CHAQUE VARIABLE (fixé avant le calcul, aucune n'est retirée ensuite) :
#   age        : déjà dans la régression simple, le verger a 15 ans
#   altitude   : le verger est à 400 m, nos arbres à 311 m en moyenne ; les
#                arbres irrigués sont plus bas que les autres
#   exposition : le verger est exposé au sud, 38 % de nos arbres aussi
#   irrigation : c'est la seconde question du producteur
#   engrais    : tiré au sort ; l'inclure permet d'utiliser les 90 arbres
#   variete    : inconnue pour ce verger, il faut savoir si elle compte
#   (departement écarté : le sujet ne le donne pas pour ce verger)
# =============================================================================

if (!exists("experience")) {
  source("R/01_import_nettoyage.R")
}

cat("\n=== M5 : prévision, régression multiple ===\n")


# --- 1. Le modèle ------------------------------------------------------------

regression_multiple <- lm(
  rendement_kg ~ age + altitude + exposition + irrigation + engrais + variete,
  data = experience
)

cat("\n")
print(summary(regression_multiple))
cat("IC à 95 % des coefficients :\n")
print(round(confint(regression_multiple), 3))

# RÉSULTAT, chaque effet étant mesuré à autres variables égales :
#   âge        : +0,49 kg par année, p < 0,001
#   altitude   : -1,7 kg par 100 m, p = 0,004
#   exposition : +2,8 kg au sud, p = 0,002
#   irrigation : +8,3 kg [6,0 ; 10,6], p < 0,001
#   variété    : +0,05 kg pour Nancy, p = 0,95
#   R² = 0,77 ; écart-type résiduel 4,0 kg


# --- 2. Conditions d'application ---------------------------------------------

p_ajout_m5 <- function(formule) {
  modele_plus <- update(regression_multiple, formule)
  anova(regression_multiple, modele_plus)[2, "Pr(>F)"]
}

residus_multiple <- residuals(regression_multiple)

cat("\nShapiro-Wilk sur les résidus : p =",
    round(shapiro.test(residus_multiple)$p.value, 2), "\n")
cat("effet de l'âge courbe ?       : p =", round(p_ajout_m5(. ~ . + I(age^2)), 3), "\n")
cat("effet de l'altitude courbe ?  : p =", round(p_ajout_m5(. ~ . + I(altitude^2)), 3), "\n")

# Comparaison avec la régression simple (même modèle que R/50_M5_prevision.R) :
# cercles vides pour la simple, points pleins pour la multiple.

comparables       <- subset(experience, engrais == "aucun" & irrigation == "non")
regression_simple <- lm(rendement_kg ~ age, data = comparables)
residus_simple    <- residuals(regression_simple)

COULEUR_SIMPLE   <- "firebrick"
COULEUR_MULTIPLE <- "steelblue"

limites_x <- range(fitted(regression_simple), fitted(regression_multiple))
limites_y <- range(residus_simple, residus_multiple)

png("rapport/figures/m5_residus_multiple.png", width = 1800, height = 950, res = 200)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))

plot(fitted(regression_multiple), residus_multiple, col = COULEUR_MULTIPLE,
     pch = 19, cex = 0.8, xlim = limites_x, ylim = limites_y,
     xlab = "Valeurs ajustées (kg)", ylab = "Résidus (kg)",
     main = "Résidus et valeurs ajustées")
points(fitted(regression_simple), residus_simple, col = COULEUR_SIMPLE)
abline(h = 0, lty = 2)

qq_simple   <- qqnorm(residus_simple, plot.it = FALSE)
qq_multiple <- qqnorm(residus_multiple, plot.it = FALSE)

plot(qq_multiple, col = COULEUR_MULTIPLE, pch = 19, cex = 0.8, ylim = limites_y,
     xlab = "Quantiles théoriques", ylab = "Quantiles observés (kg)",
     main = "QQ-plot des résidus")
points(qq_simple, col = COULEUR_SIMPLE)
qqline(residus_multiple, col = COULEUR_MULTIPLE, lty = 2)
qqline(residus_simple, col = COULEUR_SIMPLE, lty = 2)
legend("topleft", bty = "n", cex = 0.8,
       legend = c("simple (20 arbres)", "multiple (90 arbres)"),
       col = c(COULEUR_SIMPLE, COULEUR_MULTIPLE), pch = c(1, 19))
invisible(dev.off())

# RÉSULTAT : Shapiro p = 0,66 ; courbure de l'âge p = 0,056, de l'altitude 0,16.
# CONCLUSION : rien n'est rejeté à 5 %, mais l'âge est à la limite : la droite
# est une approximation.


# --- 3. Prévision pour le verger ---------------------------------------------

verger_complet <- expand.grid(
  age = 15, altitude = 400, exposition = "sud", engrais = "aucun",
  irrigation = c("non", "oui"), variete = c("Metz", "Nancy")
)

cat("\nRendement moyen, IC à 95 % :\n")
print(cbind(verger_complet[, c("irrigation", "variete")],
            round(predict(regression_multiple, verger_complet, interval = "confidence"), 1)))

cat("\nRendement d'un arbre, intervalle de prédiction à 95 % :\n")
print(cbind(verger_complet[, c("irrigation", "variete")],
            round(predict(regression_multiple, verger_complet, interval = "prediction"), 1)))

# RÉSULTAT, un arbre (Metz et Nancy diffèrent de moins de 0,1 kg) :
#   non irrigué : 17,0 kg [ 8,7 ; 25,3]
#   irrigué     : 25,3 kg [16,7 ; 33,9]
#
# CONCLUSION : sans eau, même prévision que la régression simple (16,9 kg).
# L'intervalle n'est pas plus étroit : il reflète la variabilité entre arbres.


# --- 4. Peut-on croire la prévision « avec irrigation » ? --------------------

irrigues <- subset(experience, irrigation == "oui")

cat("\nAltitude moyenne, non irrigués et irrigués :",
    round(tapply(experience$altitude, experience$irrigation, mean)), "m\n")
cat("Altitude maximale d'un arbre irrigué :", max(irrigues$altitude), "m\n")

# RÉSULTAT : 346 m contre 230 m ; aucun arbre irrigué au-dessus de 366 m.
#
# CONCLUSION : deux raisons de ne pas promettre +8,3 kg au producteur.
#   1. L'irrigation n'est pas tirée au sort : c'est un lien, pas une cause.
#   2. Aucun arbre irrigué n'est à 400 m : la prévision est une extrapolation.


# --- Figure : irrigation et altitude -----------------------------------------

png("rapport/figures/m5_irrigation_altitude.png", width = 1400, height = 1000, res = 200)
plot(experience$altitude, experience$rendement_kg,
     pch = ifelse(experience$irrigation == "oui", 19, 1),
     xlab = "Altitude (m)", ylab = "Rendement (kg/arbre)",
     main = "Aucun arbre irrigué à 400 m")
abline(v = 400, lty = 2)
legend("topright", bty = "n", cex = 0.8, pch = c(19, 1, NA), lty = c(NA, NA, 2),
       legend = c("irrigué", "non irrigué", "verger du producteur"))
invisible(dev.off())
