# =============================================================================
# M3 — Metz contre Nancy
#
# À lancer depuis la racine du projet :
#   Rscript R/30_M3_varietes.R
#
# Question : les mirabelles de Metz sont-elles plus sucrées que celles de Nancy ?
# Si oui, de combien ?
#
# Données : `echantillon`, les 100 arbres tirés au hasard qui sont passés au
# laboratoire (commandes 1 et 3).
#
# Méthode, fixée dans le plan d'acquisition, avec les outils du cours :
#   1. Décrire les deux variétés, et vérifier si elles se ressemblent par ailleurs
#   2. Test de Welch unilatéral (CM4)
#   3. Écart, intervalle de confiance et d de Cohen (CM3)
#   4. Conditions d'application, avec Mann-Whitney (CM4) en contrôle
#   5. Écart que l'étude pouvait détecter
# =============================================================================

if (!exists("echantillon")) {
  source("R/01_import_nettoyage.R")
}

ALPHA <- 0.05

cat("\n=== M3 : Metz contre Nancy ===\n")


# --- 1. Les deux variétés ----------------------------------------------------

mesures_m3 <- subset(echantillon, !is.na(sucre_brix))

sucre_metz  <- mesures_m3$sucre_brix[mesures_m3$variete == "Metz"]
sucre_nancy <- mesures_m3$sucre_brix[mesures_m3$variete == "Nancy"]

n_metz  <- length(sucre_metz)
n_nancy <- length(sucre_nancy)

cat("\nSucre (°Brix) :\n")
print(data.frame(
  arbres     = c(n_metz, n_nancy),
  moyenne    = round(c(mean(sucre_metz), mean(sucre_nancy)), 2),
  ecart_type = round(c(sd(sucre_metz), sd(sucre_nancy)), 2),
  row.names  = c("Metz", "Nancy")
))

# La variété n'est pas tirée au sort : les deux groupes peuvent différer sur
# autre chose. On le regarde, car cela limite ce qu'on pourra affirmer.
part <- function(condition) {
  round(100 * tapply(condition, mesures_m3$variete, mean))
}

cat("\nLes deux groupes se ressemblent-ils ?\n")
print(rbind(
  "âge moyen (années)"     = round(tapply(mesures_m3$age, mesures_m3$variete, mean), 1),
  "altitude moyenne (m)"   = round(tapply(mesures_m3$altitude, mesures_m3$variete, mean)),
  "exposés au sud (%)"     = part(mesures_m3$exposition == "sud"),
  "irrigués (%)"           = part(mesures_m3$irrigation == "oui"),
  "sans engrais (%)"       = part(mesures_m3$engrais == "aucun")
))


# RÉSULTAT : Metz 44 arbres, 17,03 °Brix ; Nancy 56 arbres, 16,19 °Brix.
# CONCLUSION : les groupes se ressemblent, sauf l'altitude (319 m contre 281 m).


# --- 2. Test de Welch --------------------------------------------------------
#
# H0 : même taux de sucre moyen pour les deux variétés
# H1 : le taux moyen de Metz est plus élevé (sens donné par la question)
#
# Welch ne suppose pas que les deux variétés varient autant l'une que l'autre.

test_m3 <- t.test(sucre_metz, sucre_nancy, alternative = "greater")

cat("\nWelch unilatéral : t =", round(test_m3$statistic, 2),
    "; ddl =", round(test_m3$parameter, 1),
    "; p =", signif(test_m3$p.value, 2), "\n")


# RÉSULTAT : t = 3,28 ; p = 0,0007.
# CONCLUSION : H0 est rejetée, Metz est plus sucrée que Nancy.


# --- 3. De combien ? ---------------------------------------------------------
#
# Intervalle à 95 % habituel, avec deux bornes : t.test() bilatéral.

ecart_m3 <- mean(sucre_metz) - mean(sucre_nancy)
ic_m3    <- t.test(sucre_metz, sucre_nancy, conf.level = 0.95)$conf.int

# d de Cohen : l'écart rapporté à la variation commune des deux groupes.
sd_commun <- sqrt(((n_metz - 1) * var(sucre_metz) + (n_nancy - 1) * var(sucre_nancy)) /
                  (n_metz + n_nancy - 2))

cat("écart Metz - Nancy :", round(ecart_m3, 2), "°Brix ; IC à 95 % : [",
    round(ic_m3[1], 2), ";", round(ic_m3[2], 2), "]\n")
cat("d de Cohen :", round(ecart_m3 / sd_commun, 2), "\n")


# RÉSULTAT : +0,84 °Brix [0,33 ; 1,35] ; d = 0,64.
# CONCLUSION : l'écart est moyen (repères de Cohen : 0,5 moyen, 0,8 grand).


# --- 4. Conditions d'application ---------------------------------------------

cat("\nShapiro-Wilk, Metz : p =", round(shapiro.test(sucre_metz)$p.value, 2),
    "; Nancy : p =", round(shapiro.test(sucre_nancy)$p.value, 2), "\n")

# Mann-Whitney ne suppose pas la normalité : il sert seulement de contrôle.
controle <- wilcox.test(sucre_metz, sucre_nancy, alternative = "greater", exact = FALSE)
cat("Mann-Whitney unilatéral, pour contrôle : p =", signif(controle$p.value, 2), "\n")


# RÉSULTAT : Shapiro p = 0,04 pour Metz, 0,92 pour Nancy ; Mann-Whitney p = 0,001.
# CONCLUSION : la normalité est rejetée de peu pour Metz. Le test de Welch reste
# fiable avec 44 et 56 arbres (théorème central limite), et Mann-Whitney, qui ne
# suppose pas la normalité, donne la même conclusion.


# --- 5. Que pouvait-on détecter ? --------------------------------------------
#
# power.t.test() suppose des groupes de même taille. On lui donne la taille
# équivalente de nos deux groupes (moyenne harmonique).

n_equivalent <- 2 / (1 / n_metz + 1 / n_nancy)
detectable   <- power.t.test(n = n_equivalent, sd = sd_commun, power = 0.80,
                             sig.level = ALPHA, alternative = "one.sided")$delta

cat("écart détectable avec 80 % de puissance :", round(detectable, 2), "°Brix\n")


# RÉSULTAT : 0,66 °Brix.
# CONCLUSION : l'étude était assez grande pour détecter un écart comme celui
# observé (0,84).


# --- 6. L'écart vient-il des autres différences entre les groupes ? ----------
#
# Vérification seulement : la conclusion s'appuie sur le test de Welch. On
# compare les variétés à caractéristiques égales, avec une régression multiple
# (même outil que R/51_M5_regression_multiple.R) sur le reste de la fiche.

modele_m3 <- lm(sucre_brix ~ variete + age + altitude + exposition + irrigation +
                  engrais, data = mesures_m3)
ic_ajuste <- confint(modele_m3)["varieteNancy", ]

# Le modèle donne Nancy - Metz : on change le signe, donc aussi l'ordre des bornes.
cat("écart Metz - Nancy à fiche égale :", round(-coef(modele_m3)["varieteNancy"], 2),
    "°Brix ; IC à 95 % : [", round(-ic_ajuste[2], 2), ";", round(-ic_ajuste[1], 2), "]\n")


# RÉSULTAT : +0,89 °Brix [0,35 ; 1,43], contre +0,84 sans ajustement.
# CONCLUSION : l'altitude, l'âge, l'exposition, l'eau et l'engrais n'expliquent
# pas l'écart. Une différence absente de la fiche (le sol) reste possible.


# --- Figure pour le rapport --------------------------------------------------

COULEUR_METZ  <- "firebrick"
COULEUR_NANCY <- "steelblue"

png("rapport/figures/m3_varietes.png", width = 1800, height = 950, res = 200)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))

boxplot(sucre_metz, sucre_nancy, names = c("Metz", "Nancy"), col = "grey90",
        xlab = "Variété", ylab = "Taux de sucre (°Brix)", main = "Sucre par variété")
points(1:2, c(mean(sucre_metz), mean(sucre_nancy)), pch = 18, cex = 1.6)

qq_metz  <- qqnorm(sucre_metz, plot.it = FALSE)
qq_nancy <- qqnorm(sucre_nancy, plot.it = FALSE)

plot(qq_nancy, col = COULEUR_NANCY, pch = 19, cex = 0.8,
     ylim = range(sucre_metz, sucre_nancy), xlab = "Quantiles théoriques",
     ylab = "Quantiles observés (°Brix)", main = "QQ-plot par variété")
points(qq_metz, col = COULEUR_METZ)
qqline(sucre_metz, col = COULEUR_METZ, lty = 2)
qqline(sucre_nancy, col = COULEUR_NANCY, lty = 3)
legend("topleft", bty = "n", legend = c("Metz", "Nancy"),
       col = c(COULEUR_METZ, COULEUR_NANCY), pch = c(1, 19), lty = c(2, 3))
invisible(dev.off())
