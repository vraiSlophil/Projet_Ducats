# =============================================================================
# M4 — Engrais (analyse principale : ANOVA à deux facteurs)
#
# À lancer depuis la racine du projet :
#   Rscript R/40_M4_engrais.R
#
# Question : quel engrais recommander à un producteur qui veut augmenter son
# rendement, sans rien changer d'autre dans son verger ?
#
# Données : `experience` (commande 2), 90 arbres, engrais attribué au hasard.
#
# Méthode, choisie avant de regarder les rendements par engrais :
#   1. Les trois groupes se ressemblent-ils ?
#   2. ANOVA à deux facteurs, engrais et irrigation (CM5)
#   3. Conditions d'application, sur les résidus
#   4. Comparaisons deux à deux de Tukey (CM5)
#   5. Taille d'effet
#   6. Sans l'irrigation, qu'aurait-on conclu ?
#
# L'ANCOVA, hors programme, est à part : R/41_M4_ancova.R.
# =============================================================================

if (!exists("experience")) {
  source("R/01_import_nettoyage.R")
}

ALPHA <- 0.05   # risque de 5 %, comme dans le reste de l'étude

cat("\n=== M4 : engrais, ANOVA à deux facteurs ===\n")


# --- 1. Les trois groupes se ressemblent-ils ? -------------------------------

cat("\nÂge et altitude moyens par engrais :\n")
print(aggregate(cbind(age, altitude) ~ engrais, data = experience,
                FUN = function(x) round(mean(x), 1)))

cat("\nArbres par engrais et irrigation :\n")
print(table(irrigation = experience$irrigation, engrais = experience$engrais))

# RÉSULTAT
#   âge moyen : 19,4 / 20,1 / 18,5 ans (aucun / organique / minéral)
#   altitude  :  282 /  322 /  328 m
#   irrigués  :   10 /    8 /    9 arbres sur 30
#
# CONCLUSION : le tirage au sort a donné des groupes proches. Chaque engrais a
# des arbres avec et sans eau : on peut donc séparer les deux effets.


# --- 2. ANOVA à deux facteurs ------------------------------------------------
#
# H0 (engrais)     : le rendement moyen est le même pour les trois engrais
# H0 (interaction) : l'engrais agit pareil avec et sans irrigation
#
# Les groupes n'ont pas tous le même nombre d'arbres irrigués, donc l'ordre des
# facteurs compte (CM5). On met l'irrigation EN PREMIER : la ligne « engrais »
# mesure alors ce que l'engrais ajoute une fois l'irrigation prise en compte.
# C'est la même ligne que celle de car::Anova(type = 2), sans package à installer.

cat("\nRendement moyen (kg/arbre) par engrais et irrigation :\n")
print(round(tapply(experience$rendement_kg,
                   list(experience$irrigation, experience$engrais), mean), 1))

modele_m4 <- aov(rendement_kg ~ irrigation * engrais, data = experience)

cat("\n")
print(summary(modele_m4))

# La p-value est la probabilité qu'une loi de Fisher dépasse le F observé.
# Le risque choisi ne change pas la p-value, seulement le seuil de décision.
ddl_residus <- df.residual(modele_m4)

cat("\nF minimal pour conclure à un effet de l'engrais :",
    round(qf(1 - ALPHA, 2, ddl_residus), 2), "au risque de 5 %,",
    round(qf(0.90, 2, ddl_residus), 2), "au risque de 10 %\n")

# RÉSULTAT
#   engrais     : F = 5,09, p = 0,008
#   irrigation  : F = 50,1, p < 0,001
#   interaction : F = 0,90, p = 0,41
#   seuil       : F = 3,11 à 5 %, 2,37 à 10 %
#
# CONCLUSION : le rendement moyen dépend de l'engrais. Rien n'indique que son
# effet change avec l'irrigation.


# --- 3. Conditions d'application ---------------------------------------------
#
# Normalité des résidus : test de Shapiro-Wilk.
# Égalité des variances : test de Levene, c'est-à-dire une ANOVA sur les écarts
# absolus de chaque arbre à la médiane de son groupe.

residus_m4 <- residuals(modele_m4)
cases      <- interaction(experience$irrigation, experience$engrais)

ecarts_mediane <- abs(experience$rendement_kg -
                      ave(experience$rendement_kg, cases, FUN = median))
levene_m4      <- summary(aov(ecarts_mediane ~ cases))[[1]]

cat("\nShapiro-Wilk sur les résidus : p =",
    round(shapiro.test(residus_m4)$p.value, 3), "\n")
cat("Levene, égalité des variances : p =", round(levene_m4[1, "Pr(>F)"], 3), "\n")

png("rapport/figures/m4_residus.png", width = 1800, height = 900, res = 200)
par(mfrow = c(1, 2))
plot(fitted(modele_m4), residus_m4, col = "firebrick", xlab = "Valeurs ajustées (kg)",
     ylab = "Résidus (kg)", main = "Résidus et valeurs ajustées")
abline(h = 0, lty = 2)
qqnorm(residus_m4, col = "firebrick", main = "QQ-plot des résidus",
       xlab = "Quantiles théoriques", ylab = "Quantiles observés")
qqline(residus_m4, lty = 2)
invisible(dev.off())

# RÉSULTAT : Shapiro p = 0,090 ; Levene p = 0,155.
# CONCLUSION : aucune des deux conditions n'est rejetée, on garde l'ANOVA.


# Le QQ-plot dessine pourtant une sigmoïde : les résidus extrêmes sont moins
# extrêmes que ceux d'une loi normale. Une variable oubliée peut donner cette
# forme. On regarde donc si les résidus dépendent de l'âge.

classe_age <- cut(experience$age, breaks = c(0, 12, 24, Inf),
                  labels = c("12 ans ou moins", "13 à 24 ans", "25 ans ou plus"))

cat("\nRésidus de l'ANOVA selon l'âge :\n")
print(data.frame(
  arbres       = as.vector(table(classe_age)),
  residu_moyen = round(as.vector(tapply(residus_m4, classe_age, mean)), 1),
  row.names    = levels(classe_age)
))
cat("corrélation entre résidus et âge :",
    round(cor(residus_m4, experience$age), 2), "\n")

# RÉSULTAT : -4,5 kg (12 ans ou moins), -1,1 kg (13 à 24 ans), +5,4 kg (25 ans
#            ou plus) ; corrélation 0,69.
# CONCLUSION : l'ANOVA surestime les jeunes arbres et sous-estime les vieux. Le
# test reste valable, car l'engrais est tiré au sort, mais il perd en précision.
# C'est ce qui motive l'ANCOVA (R/41_M4_ancova.R).

# Et les autres variables de la fiche ?
cat("\nRésidus et altitude   : corrélation",
    round(cor(residus_m4, experience$altitude), 2), ", p =",
    round(cor.test(residus_m4, experience$altitude)$p.value, 3), "\n")

for (variable in c("exposition", "variete")) {
  test <- t.test(residus_m4 ~ experience[[variable]])
  cat("Résidus et", variable, ": moyennes",
      paste(levels(experience[[variable]]), round(test$estimate, 1), collapse = " / "),
      "kg, p =", round(test$p.value, 3), "\n")
}

# RÉSULTAT
#   altitude   : corrélation -0,20, p = 0,06
#   exposition : -1,3 kg (autre) et +2,2 kg (sud), p = 0,006
#   variété    : -0,2 kg (Metz) et +0,2 kg (Nancy), p = 0,75
# CONCLUSION : l'ANOVA oublie surtout l'âge, et aussi l'exposition. La variété
# ne laisse aucune trace visible.


# --- 4. Quels engrais diffèrent ? --------------------------------------------
#
# Tukey compare les trois paires en gardant un risque GLOBAL de 5 %.

tukey_m4 <- TukeyHSD(modele_m4, "engrais", conf.level = 1 - ALPHA)$engrais

cat("\nTukey : écarts de rendement (kg/arbre), IC simultanés à 95 %\n")
print(round(tukey_m4, 3))

# RÉSULTAT
#   organique - aucun     : +4,6 kg [ 0,8 ;  8,4], p = 0,015
#   minéral   - aucun     : +0,3 kg [-3,5 ;  4,2], p = 0,977
#   minéral   - organique : -4,3 kg [-8,1 ; -0,4], p = 0,026
#
# CONCLUSION : l'organique fait mieux que l'absence d'engrais et que le minéral.
# Aucun gain n'est démontré pour le minéral.


# --- 5. Taille d'effet -------------------------------------------------------
#
# eta² : part de la variation totale du rendement associée à chaque source.
# Repères du CM5 : 0,01 petit ; 0,06 moyen ; 0,14 grand.

sommes_carres <- summary(modele_m4)[[1]][, "Sum Sq"]
names(sommes_carres) <- c("irrigation", "engrais", "interaction", "inexpliqué")

eta2_m4 <- sommes_carres / sum(sommes_carres)

cat("\neta² :\n")
print(round(eta2_m4, 2))
cat("écart-type résiduel :", round(sigma(modele_m4), 2), "kg\n")

# RÉSULTAT : engrais 0,07 (moyen) ; irrigation 0,34 (grand) ; inexpliqué 0,57.
# CONCLUSION : l'effet de l'engrais est réel mais moyen. Plus de la moitié des
# écarts entre arbres reste inexpliquée (âge, altitude...).


# --- 6. Sans l'irrigation, qu'aurait-on conclu ? -----------------------------

modele_m4_simple <- aov(rendement_kg ~ engrais, data = experience)
p_simple         <- summary(modele_m4_simple)[[1]][1, "Pr(>F)"]

cat("\nANOVA à un facteur, pour comparaison : p =", round(p_simple, 3),
    ", écart-type résiduel :", round(sigma(modele_m4_simple), 2), "kg\n")

# RÉSULTAT : p = 0,089 ; écart-type résiduel 7,86 kg au lieu de 6,24.
# CONCLUSION : sans l'irrigation, l'effet de l'engrais serait resté caché dans le
# bruit. À écrire dans le rapport : la conclusion dépend de ce choix, fait avant
# de voir les résultats.


# --- Figure pour le rapport --------------------------------------------------

moyennes_m4 <- tapply(experience$rendement_kg,
                      list(experience$engrais, experience$irrigation), mean)

png("rapport/figures/m4_moyennes.png", width = 1800, height = 900, res = 200)
par(mfrow = c(1, 2))
boxplot(rendement_kg ~ engrais, data = experience, names = c("aucun", "organique", "minéral"),
        xlab = "Engrais", ylab = "Rendement (kg/arbre)", main = "Rendement par engrais")
matplot(moyennes_m4, type = "b", pch = c(1, 19), lty = c(2, 1), col = "black",
        xaxt = "n", ylim = c(15, 40), xlab = "Engrais", ylab = "Rendement moyen (kg/arbre)",
        main = "Moyennes selon l'irrigation")
axis(1, at = 1:3, labels = c("aucun", "organique", "minéral"))
legend("topright", pch = c(19, 1), lty = c(1, 2), bty = "n",
       legend = c("irrigué", "non irrigué"))
invisible(dev.off())
