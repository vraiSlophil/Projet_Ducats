# =============================================================================
# M4 — Engrais (analyse complémentaire : ANCOVA)
#
# À lancer depuis la racine du projet :
#   Rscript R/41_M4_ancova.R
#
# Question : la recommandation de l'ANOVA tient-elle, et devient-elle plus
# précise, si on tient aussi compte de l'âge et de l'altitude ?
#
# L'analyse de covariance n'est pas dans le cours. Elle combine deux outils qui
# y sont : l'ANOVA (CM5) pour les catégories et la régression (CM6) pour les
# nombres. L'analyse principale reste R/40_M4_engrais.R.
#
# Les variables ajoutées sont celles annoncées dans le plan d'acquisition, avant
# la livraison : âge, altitude et irrigation. Elles n'ont pas été choisies
# d'après les résultats.
# =============================================================================

if (!exists("experience")) {
  source("R/01_import_nettoyage.R")
}

ALPHA <- 0.05

cat("\n=== M4 : engrais, ANCOVA ===\n")


# --- 1. Le modèle ------------------------------------------------------------
#
# rendement = base + a x âge + b x altitude + effet irrigation + effet engrais
#
# lm() traite `age` et `altitude` comme des nombres (une pente) et `irrigation`
# et `engrais` comme des facteurs (un écart à la catégorie de référence).

ancova <- lm(rendement_kg ~ age + altitude + irrigation + engrais, data = experience)

cat("\nEffet de chaque variable, les autres étant prises en compte :\n")
print(drop1(ancova, test = "F"))

cat("\nCoefficients :\n")
print(round(summary(ancova)$coefficients, 4))

cat("\nR² :", round(summary(ancova)$r.squared, 2),
    "; écart-type résiduel :", round(sigma(ancova), 2), "kg\n")

# RÉSULTAT
#   engrais    : F = 10,1, p = 0,0001
#   âge        : +0,50 kg par année, p < 0,001
#   altitude   : -1,7 kg par 100 m, p = 0,005
#   irrigation : +8,2 kg, p < 0,001 (un lien : l'eau n'est pas tirée au sort)
#   R² = 0,74 ; écart-type résiduel 4,20 kg (6,24 avec l'ANOVA)


# --- 2. Conditions d'application ---------------------------------------------
#
# Comme pour l'ANOVA : normalité et variances égales. En plus, l'ANCOVA suppose :
#   - la même pente de l'âge pour les trois engrais (droites parallèles) ;
#   - un effet de l'âge en ligne droite.
# On ajoute à chaque fois le terme qui contredirait l'hypothèse et on le teste.

p_ajout <- function(formule) {
  modele_plus <- update(ancova, formule)
  anova(ancova, modele_plus)[2, "Pr(>F)"]
}

residus_ancova <- residuals(ancova)
ecarts_mediane <- abs(residus_ancova -
                      ave(residus_ancova, experience$engrais, FUN = median))
levene_ancova  <- summary(aov(ecarts_mediane ~ experience$engrais))[[1]]

cat("\nShapiro-Wilk sur les résidus     : p =",
    round(shapiro.test(residus_ancova)$p.value, 3), "\n")
cat("Levene, variances par engrais    : p =", round(levene_ancova[1, "Pr(>F)"], 3), "\n")
cat("pentes de l'âge différentes ?    : p =", round(p_ajout(. ~ . + age:engrais), 3), "\n")
cat("effet de l'âge courbe ?          : p =", round(p_ajout(. ~ . + I(age^2)), 3), "\n")
cat("interaction irrigation-engrais ? : p =",
    round(p_ajout(. ~ . + irrigation:engrais), 3), "\n")

png("rapport/figures/m4_ancova_residus.png", width = 1800, height = 900, res = 200)
par(mfrow = c(1, 2))
plot(fitted(ancova), residus_ancova, xlab = "Valeurs ajustées (kg)",
     ylab = "Résidus (kg)", main = "Résidus et valeurs ajustées")
abline(h = 0, lty = 2)
qqnorm(residus_ancova, main = "QQ-plot des résidus",
       xlab = "Quantiles théoriques", ylab = "Quantiles observés")
qqline(residus_ancova, lty = 2)
invisible(dev.off())

# RÉSULTAT : Shapiro p = 0,99 ; Levene p = 0,89 ; pentes p = 0,91 ;
#            courbure p = 0,17 ; interaction p = 0,73.
# CONCLUSION : rien ne contredit les hypothèses du modèle.


# --- 3. Quels engrais diffèrent ? --------------------------------------------
#
# TukeyHSD() ne convient pas à un modèle qui contient des nombres. On compare les
# trois paires une par une, avec la correction de Holm (CM5) pour les p-values
# et celle de Bonferroni (risque / 3) pour les intervalles.

# Le modèle donne les écarts à « aucun ». En prenant « minéral » comme référence,
# on obtient l'écart organique - minéral.
donnees_ref_mineral <- experience
donnees_ref_mineral$engrais <- relevel(experience$engrais, ref = "mineral")
ancova_ref_mineral <- update(ancova, data = donnees_ref_mineral)

coefs         <- summary(ancova)$coefficients
coefs_mineral <- summary(ancova_ref_mineral)$coefficients

comparaisons <- rbind(
  "organique - aucun"   = coefs["engraisorganique", ],
  "mineral - aucun"     = coefs["engraismineral", ],
  "organique - mineral" = coefs_mineral["engraisorganique", ]
)

t_bonferroni <- qt(1 - ALPHA / 3 / 2, df.residual(ancova))
marge        <- t_bonferroni * comparaisons[, "Std. Error"]

resultats_ancova <- data.frame(
  ecart  = comparaisons[, "Estimate"],
  bas    = comparaisons[, "Estimate"] - marge,
  haut   = comparaisons[, "Estimate"] + marge,
  p_holm = p.adjust(comparaisons[, "Pr(>|t|)"], method = "holm")
)

cat("\nÉcarts de rendement (kg/arbre), à âge, altitude et irrigation égaux :\n")
print(round(resultats_ancova, 4))

# RÉSULTAT
#   organique - aucun   : +4,8 kg [ 2,1 ; 7,5], p < 0,001
#   minéral   - aucun   : +1,5 kg [-1,2 ; 4,2], p = 0,18
#   organique - minéral : +3,3 kg [ 0,6 ; 6,0], p = 0,007
#
# CONCLUSION : même recommandation que l'ANOVA, l'engrais organique, avec des
# intervalles plus étroits. Toujours aucun gain démontré pour le minéral.


# --- 4. Et avec l'exposition et la variété ? ---------------------------------
#
# Ces deux variables n'étaient pas annoncées dans le plan. On ne change donc pas
# le modèle principal : on vérifie seulement que la conclusion ne dépend pas de
# leur absence.

ancova_complete     <- update(ancova, . ~ . + exposition + variete)
ancova_complete_min <- update(ancova_complete, data = donnees_ref_mineral)

cat("\nANCOVA avec l'exposition et la variété :\n")
print(drop1(ancova_complete, test = "F"))

niveau <- 1 - ALPHA / 3   # Bonferroni, trois comparaisons

verification <- rbind(
  "organique - aucun"   = c(coef(ancova_complete)["engraisorganique"],
                            confint(ancova_complete, "engraisorganique", niveau)),
  "mineral - aucun"     = c(coef(ancova_complete)["engraismineral"],
                            confint(ancova_complete, "engraismineral", niveau)),
  "organique - mineral" = c(coef(ancova_complete_min)["engraisorganique"],
                            confint(ancova_complete_min, "engraisorganique", niveau))
)
colnames(verification) <- c("ecart", "bas", "haut")
print(round(verification, 1))
cat("écart-type résiduel :", round(sigma(ancova_complete), 2), "kg\n")

# RÉSULTAT
#   exposition : p = 0,002 (+2,8 kg au sud) ; variété : p = 0,95
#   organique - aucun   : +5,0 kg [ 2,4 ; 7,6]
#   minéral   - aucun   : +2,1 kg [-0,6 ; 4,7]
#   organique - minéral : +3,0 kg [ 0,4 ; 5,5]
#   écart-type résiduel : 4,0 kg au lieu de 4,2
#
# CONCLUSION : l'exposition compte, la variété non. La recommandation ne change
# pas : l'organique reste devant, sans gain démontré pour le minéral.


# --- Figure ------------------------------------------------------------------
#
# Droites du modèle pour un arbre non irrigué, à l'altitude moyenne.

ages         <- c(min(experience$age), max(experience$age))
noms_engrais <- levels(experience$engrais)
couleurs     <- c(aucun = "grey40", organique = "darkgreen", mineral = "darkorange")

png("rapport/figures/m4_ancova_age.png", width = 1400, height = 1000, res = 200)
plot(experience$age, experience$rendement_kg,
     col = couleurs[as.character(experience$engrais)],
     pch = ifelse(experience$irrigation == "oui", 19, 1),
     xlab = "Âge (années)", ylab = "Rendement (kg/arbre)",
     main = "Rendement selon l'âge et l'engrais")
for (nom in noms_engrais) {
  profil <- data.frame(age = ages, altitude = mean(experience$altitude),
                       irrigation = "non", engrais = nom)
  lines(ages, predict(ancova, profil), col = couleurs[nom], lwd = 2)
}
legend("topleft", bty = "n", cex = 0.8,
       legend = c("aucun", "organique", "minéral", "irrigué", "non irrigué"),
       col = c(couleurs, "black", "black"), lty = c(1, 1, 1, NA, NA),
       pch = c(NA, NA, NA, 19, 1))
invisible(dev.off())
