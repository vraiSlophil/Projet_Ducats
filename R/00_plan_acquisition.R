# =============================================================================
# 00 — Plan d'acquisition (tailles d'échantillon)
#
# À lancer depuis la racine du projet :
#   Rscript R/00_plan_acquisition.R
#
# Question : comment répartir 1 400 DL entre les cinq missions ?
#
# Point de départ : l'échantillon d'appel (12 arbres). Il sert à préparer le
# plan et pas à conclure donc ces arbres n'entrent dans aucune analyse finale.
#
# Sommaire
#   1. Hypothèses communes
#   2. M1 — taux de sucre
#   3. M2 — tavelure
#   4. M3 — Metz contre Nancy
#   5. M4 — engrais : observer ou expérimenter ? avec ou sans ciblage ?
#   6. M5 — prévision
#   7. Comparaison de quatre plans
#   8. Conclusion : plan proposé
# =============================================================================

source("R/utils.R")

echantillon_appel <- read.csv("data/raw/echantillon_appel.csv")

# Affiche un titre de section dans la console.
titre <- function(texte) {
  cat("\n=== ", texte, " ===\n", sep = "")
}


# =============================================================================
# 1. Hypothèses communes
# =============================================================================
#
# ALPHA     : risque de conclure à tort à un effet. 5 %, imposé par le sujet
#             pour M2, repris partout.
# PUISSANCE : probabilité de détecter un effet qui existe vraiment. 80 %,
#             valeur usuelle (CM4, "Puissance d'un test").

ALPHA     <- 0.05
PUISSANCE <- 0.80


# =============================================================================
# 2. M1 — Taux de sucre moyen, marge d'au plus 0,5 °Brix
# =============================================================================
#
# QUESTION : combien d'arbres pour un IC à 95 % de marge 0,5 ?
#
# OUTIL : intervalle de confiance de Student (CM2). L'écart-type de la
# population est inconnu, on l'estime : d'où Student et non la loi normale.
#   marge = t(n - 1 ; 0,975) * s / racine(n)

titre("M1 : taux de sucre")

s_sucre <- sd(echantillon_appel$sucre_brix)

# IC de l'écart-type (CM2, loi du khi-deux) : à quel point s est-il fiable ?
n_echantillon_appel <- nrow(echantillon_appel)
ddl_sucre           <- n_echantillon_appel - 1   # degrés de liberté

ic_s_sucre <- s_sucre * sqrt(ddl_sucre / qchisq(c(0.975, 0.025), ddl_sucre))

marge_student <- function(n, s) {
  qt(0.975, df = n - 1) * s / sqrt(n)
}

# Plus petit n dont la marge ne dépasse pas 0,5. On essaie n = 2, 3, 4...
n_pour_marge <- function(s, marge_max = 0.5) {
  n <- 2
  while (marge_student(n, s) > marge_max) {
    n <- n + 1
  }
  return(n)
}

cat("écart-type du sucre :", round(s_sucre, 2),
    " IC 95 % : [", round(ic_s_sucre[1], 2), ";", round(ic_s_sucre[2], 2), "]\n")

for (s in c(s_sucre, 2, ic_s_sucre[2])) {
  cat("s =", round(s, 2), "->", n_pour_marge(s), "arbres\n")
}

# RÉSULTAT
#   s = 1,59 (échantillon d'appel)     -> 42 arbres
#   s = 2,00 (hypothèse prudente)      -> 64 arbres
#   s = 2,71 (haut de l'IC de s)       -> 116 arbres
#
# CONCLUSION : 60 arbres suffisent sans doute, une centaine donne une marge de
# sécurité. Aucun ciblage car on veut la moyenne de toute la Lorraine.


# =============================================================================
# 3. M2 — Moins de 15 % d'arbres tavelés ?
# =============================================================================
#
# QUESTION : combien d'arbres pour pouvoir affirmer p < 15 % ?
#
# OUTIL : test de conformité d'une proportion, unilatéral (CM4).
#   H0 : p = 0,15   contre   H1 : p < 0,15
# "Moins de 15 %" est ce qu'on veut prouver, c'est donc H1.
# On utilise la version exacte du cours (binom.test) : on rejette H0 si le
# nombre d'arbres tavelés est assez petit pour être improbable sous H0.

titre("M2 : tavelure")

# Que disent les 12 arbres ? IC de Wilson (CM2).
n_taveles <- sum(echantillon_appel$tavelure == "oui")
ic_wilson <- prop.test(n_taveles, n_echantillon_appel, correct = FALSE)$conf.int
cat("échantillon d'appel :", n_taveles, "arbres sur", n_echantillon_appel,
    " IC de Wilson : [",
    round(100 * ic_wilson[1], 1), "% ;", round(100 * ic_wilson[2], 1), "% ]\n")

# Plus grand nombre d'arbres tavelés qui permet encore de rejeter H0.
seuil_m2 <- function(n) {
  x <- 0:n
  max(x[pbinom(x, n, 0.15) <= ALPHA])
}

# Puissance : probabilité d'être sous ce seuil si la vraie proportion est p.
puissance_m2 <- function(n, p) {
  pbinom(seuil_m2(n), n, p)
}

for (n in c(60, 100)) {
  cat("n =", n, ": on rejette H0 jusqu'à", seuil_m2(n), "arbres tavelés.",
      "Puissance si p = 5, 8, 10 % :",
      round(100 * puissance_m2(n, c(0.05, 0.08, 0.10))), "%\n")
}

# Formule normale du CM4, adaptée à une proportion : n pour 80 % de puissance.
n_m2 <- function(p, p0 = 0.15) {
  numerateur <- qnorm(1 - ALPHA) * sqrt(p0 * (1 - p0)) +
                qnorm(PUISSANCE) * sqrt(p * (1 - p))
  ceiling((numerateur / (p0 - p))^2)
}
cat("n pour 80 % de puissance si p = 5, 8, 10 % :", n_m2(c(0.05, 0.08, 0.10)), "\n")

# power.prop.test est cité par le sujet, mais il compare DEUX échantillons.
# Ici le seuil de 15 % est fixe, il n'y a qu'un échantillon : la fonction
# surestime donc l'effectif nécessaire.
n_deux_echantillons <- power.prop.test(p1 = 0.05, p2 = 0.15, power = PUISSANCE,
                                       alternative = "one.sided")$n
cat("power.prop.test (5 % contre 15 %) :", ceiling(n_deux_echantillons),
    "par groupe\n")

# RÉSULTAT
#   échantillon d'appel : 2 arbres sur 12, IC [4,7 % ; 44,8 %] : on ne sait rien.
#   n = 60  : rejet jusqu'à 4 tavelés ; puissance 82 %, 47 %, 27 %
#   n = 100 : rejet jusqu'à 8 tavelés ; puissance 94 %, 59 %, 32 %
#   n pour 80 % de puissance : 60 (p = 5 %), 136 (8 %), 283 (10 %)
#   power.prop.test : 111 par groupe
#
# CONCLUSION : on pourra conclure si la tavelure est rare (environ 5 %). Si elle
# est proche de 10 %, il faudrait environ 283 arbres. "On ne peut pas
# conclure" est donc une issue possible, à argumenter avec ces chiffres.


# =============================================================================
# 4. M3 — Metz plus sucrée que Nancy ?
# =============================================================================
#
# QUESTION : quel écart de sucre peut-on détecter ?
#
# OUTIL : test de Welch unilatéral (CM4), H1 : moyenne Metz > moyenne Nancy.
# Les arbres des deux variétés sont différents : échantillons indépendants.

titre("M3 : variétés")

print(aggregate(sucre_brix ~ variete, data = echantillon_appel,
                FUN = function(x) round(c(n = length(x), moyenne = mean(x), s = sd(x)), 2)))

s_varietes <- 1.6   # écart-type dans chaque variété, arrondi de s_sucre

for (ecart in c(0.5, 0.8, 1)) {
  n <- power.t.test(delta = ecart, sd = s_varietes, power = PUISSANCE,
                    alternative = "one.sided")$n
  cat("écart de", ecart, "°Brix ->", ceiling(n), "arbres par variété\n")
}

# RÉSULTAT
#   échantillon d'appel : Metz 15,70 et Nancy 16,53 (6 arbres chacune), sens inverse de H1
#   0,5 °Brix -> 128 par variété ; 0,8 -> 51 ; 1,0 -> 33
#
# CONCLUSION : une centaine d'arbres, soit environ 50 par variété, détecte un
# écart de 0,8 °Brix. Ce sont les MÊMES arbres que M1 et M2 : le laboratoire et
# l'inspection sur un même arbre coûtent 6 DL et servent trois missions.
# Incertitude : la part de Metz et de Nancy dans le registre est inconnue.


# =============================================================================
# 5. M4 — Quel engrais recommander ?
# =============================================================================

titre("M4 : engrais")

# --- 5.1 Observer ou expérimenter ? ------------------------------------------
#
# QUESTION : peut-on comparer les engrais sur des arbres simplement observés ?
#
# OUTIL : tableau de contingence et moyennes par groupe (CM3).

print(table(engrais = echantillon_appel$engrais, irrigation = echantillon_appel$irrigation))
print(aggregate(cbind(age, rendement_kg) ~ engrais, data = echantillon_appel,
                FUN = function(x) round(mean(x), 1)))

# RÉSULTAT
#   Les 4 arbres irrigués ont tous reçu l'engrais minéral.
#   Âge moyen : 28,8 ans (aucun), 23,5 (organique), 15,3 (minéral).
#
# CONCLUSION : en observant, on confondrait l'effet de l'engrais avec celui de
# l'âge et de l'irrigation (facteurs de confusion, CM6). M4 est IMPOSSIBLE par
# observation. Elle devient possible avec l'EXPÉRIENCE du catalogue, où
# l'engrais est attribué au hasard : "seule une expérience randomisée établit
# une cause" (CM6).


# --- 5.2 D'où vient la variabilité du rendement ? ----------------------------
#
# QUESTION : le rendement varie beaucoup. Peut-on réduire cette variabilité ?
#
# OUTIL : régression linéaire simple du rendement sur l'âge (CM6), chez les
# seuls arbres non irrigués. L'écart-type résiduel est ce qui reste quand
# l'irrigation est fixée et que l'effet de l'âge est retiré.

s_rendement  <- sd(echantillon_appel$rendement_kg)
non_irrigues <- echantillon_appel[echantillon_appel$irrigation == "non", ]

modele_age <- lm(rendement_kg ~ age, data = non_irrigues)
pente_age  <- coef(modele_age)[["age"]]
p_age      <- summary(modele_age)$coefficients["age", "Pr(>|t|)"]
s_residuel <- sigma(modele_age)

ddl           <- df.residual(modele_age)
ic_s_residuel <- s_residuel * sqrt(ddl / qchisq(c(0.975, 0.025), ddl))

cat("écart-type du rendement, tous arbres :", round(s_rendement, 2), "kg\n")
cat("pente de l'âge :", round(pente_age, 2), "kg par an (p =", round(p_age, 3), ")\n")
cat("écart-type résiduel :", round(s_residuel, 2), "kg, IC 95 % : [",
    round(ic_s_residuel[1], 1), ";", round(ic_s_residuel[2], 1), "]\n")

# Si on cible des arbres non irrigués de 10 à 20 ans, l'âge varie encore un
# peu. Variance d'une loi uniforme de largeur L : L^2 / 12 (CM1).
largeur_age <- 10
s_cible     <- sqrt(s_residuel^2 + pente_age^2 * largeur_age^2 / 12)
cat("écart-type attendu avec ciblage :", round(s_cible, 2), "kg\n")

# Figure pour le rapport : l'âge et l'irrigation expliquent une bonne partie
# des écarts de rendement.
png("rapport/figures/plan_rendement_age.png", width = 1400, height = 1000, res = 200)
plot(echantillon_appel$age, echantillon_appel$rendement_kg,
     pch = ifelse(echantillon_appel$irrigation == "oui", 19, 1),
     xlab = "Âge (années)", ylab = "Rendement (kg/arbre)",
     main = "Échantillon d'appel : rendement, âge et irrigation")
abline(modele_age, lty = 2)
legend("topleft", pch = c(19, 1, NA), lty = c(NA, NA, 2), bty = "n",
       legend = c("irrigué", "non irrigué", "droite des non irrigués"))
invisible(dev.off())

# RÉSULTAT
#   écart-type brut : 7,88 kg
#   l'âge ajoute 0,52 kg par an (p = 0,017, sur 8 arbres)
#   écart-type résiduel : 4,62 kg, IC [3,0 ; 10,2]
#   écart-type attendu avec ciblage : 4,86 kg
#
# CONCLUSION : cibler des arbres semblables ferait passer l'écart-type d'environ
# 7,9 à 4,9 kg. C'est le conseil du sujet ("le ciblage réduit la variabilité,
# donc les effectifs nécessaires"). Attention : 4,62 vient de 8 arbres, son IC
# est très large. On teste donc aussi un cas pessimiste à 6,5 kg.


# --- 5.3 Combien d'arbres par engrais ? --------------------------------------
#
# QUESTION : combien d'arbres pour détecter un engrais qui rapporte 4 kg de
# plus que les deux autres (18 % du rendement moyen) ?
#
# OUTIL : ANOVA à un facteur et sa puissance, power.anova.test (CM5).
# Si H0 est rejetée, Tukey dira quels engrais diffèrent.

S_PESSIMISTE <- 6.5
gain         <- 4

n_m4 <- function(s, gain) {
  ceiling(power.anova.test(groups = 3, between.var = var(c(gain, 0, 0)),
                           within.var = s^2, power = PUISSANCE)$n)
}

n_sans  <- n_m4(s_rendement, gain)
n_avec  <- n_m4(s_cible, gain)
n_pessi <- n_m4(S_PESSIMISTE, gain)

cat("sans ciblage     :", n_sans, "par engrais,",
    cout_commande("experience", 3 * n_sans), "DL\n")
cat("avec ciblage     :", n_avec, "par engrais,",
    cout_commande("experience", 3 * n_avec, ciblage = TRUE), "DL\n")
cat("ciblage, s = 6,5 :", n_pessi, "par engrais,",
    cout_commande("experience", 3 * n_pessi, ciblage = TRUE), "DL\n")

# RÉSULTAT
#   sans ciblage              : 58 par engrais, 1 238 DL
#   avec ciblage (s = 4,86)   : 23 par engrais,   641 DL
#   avec ciblage (s = 6,50)   : 40 par engrais, 1 100 DL
#
# CONCLUSION : sans ciblage, M4 prendrait presque tout le budget. Avec ciblage
# elle est faisable, malgré 2 DL de plus par arbre. En contrepartie, la
# recommandation ne vaudra que pour le type de verger ciblé.


# =============================================================================
# 6. M5 — Rendement d'un verger de 15 ans, 400 m, sud, non irrigué, sans engrais
# =============================================================================
#
# QUESTION : faut-il acheter des arbres pour M5 ?
#
# OUTIL : régression simple du rendement sur l'âge et intervalle de prédiction
# (CM6). Le sujet demande un rendement "par arbre" : on prédit un arbre, pas
# la moyenne du verger. L'intervalle de confiance de la moyenne est plus étroit.
#
# IDÉE : cibler l'expérience de M4 sur le profil de ce verger. Les arbres du
# groupe "aucun engrais" ont alors un profil très proche de celui demandé, et
# M5 ne coûte rien de plus. Le calcul suppose que leur âge moyen est proche de
# 15 ans, ce que le ciblage de 10 à 20 ans rend probable.

titre("M5 : prévision")

demi_largeur_prediction <- function(n) {
  qt(0.975, df = n - 2) * s_residuel * sqrt(1 + 1 / n)
}
demi_largeur_confiance <- function(n) {
  qt(0.975, df = n - 2) * s_residuel * sqrt(1 / n)
}

for (n in c(28, 100)) {
  cat("n =", n, ": prédiction d'un arbre à +/-", round(demi_largeur_prediction(n), 1),
      "kg ; moyenne du verger à +/-", round(demi_largeur_confiance(n), 1), "kg\n")
}

# Le registre contient-il assez d'arbres de ce profil ? Ordre de grandeur en
# multipliant les proportions de l'échantillon d'appel, ce qui suppose des
# critères indépendants.
part_profil <- mean(echantillon_appel$exposition == "sud") *
               mean(echantillon_appel$irrigation == "non") *
               mean(echantillon_appel$age >= 10 & echantillon_appel$age <= 20) *
               mean(echantillon_appel$altitude >= 300 & echantillon_appel$altitude <= 500)
cat("arbres du registre ayant ce profil : environ", round(5000 * part_profil), "\n")

# RÉSULTAT
#   n = 28  : +/- 9,7 kg pour un arbre, +/- 1,8 kg pour la moyenne du verger
#   n = 100 : +/- 9,2 kg pour un arbre, +/- 0,9 kg pour la moyenne
#   environ 203 arbres du registre auraient ce profil (très incertain)
#
# CONCLUSION : acheter plus d'arbres n'affine presque pas la prévision d'un
# arbre, car les arbres diffèrent entre eux (le "1 +" de la formule). Les 28
# arbres sans engrais de l'expérience suffisent.
#
# IRRIGATION : la Coopérative n'attribue au hasard que l'engrais. Aucun achat ne
# permet donc de prouver ce que rapporterait l'irrigation. Dans l'échantillon
# d'appel, tous les arbres irrigués ont en plus l'engrais minéral. C'est la
# vraie question sans réponse du projet, et le sujet invite à le dire.


# =============================================================================
# 7. Comparaison de quatre plans
# =============================================================================
#
# QUESTION : vaut-il mieux tout miser sur M4 ou équilibrer ?
#
# Barème : plan 4, journal 2, M1 2, M2 2, M3 2,5, M4 4, M5 2, bilan 1,
# qualité 0,5. M4 est la mission la plus payante, mais M1 + M2 + M3 valent
# 6,5 points avec les mêmes arbres.
#
#   A. M4 d'abord       : 60 arbres au hasard, puis 37 par engrais
#   B. Équilibré        : 60 au hasard, 28 par engrais, puis 37 au hasard
#   C. M1 à M3 d'abord  : 150 au hasard, puis 17 par engrais
#   D. Renoncer à M4    : 153 arbres observés, avec toutes les mesures
#
# Dans A, B et C : laboratoire + inspection sur les arbres au hasard, ciblage
# sur l'expérience.

titre("Comparaison des plans")

labo_inspection <- c("laboratoire", "inspection")

cout_a <- cout_commande("observation", 60, labo_inspection) +
          cout_commande("experience", 3 * 37, ciblage = TRUE)

cout_b <- cout_commande("observation", 60, labo_inspection) +
          cout_commande("experience", 3 * 28, ciblage = TRUE) +
          cout_commande("observation", 37, labo_inspection)

cout_c <- cout_commande("observation", 150, labo_inspection) +
          cout_commande("experience", 3 * 17, ciblage = TRUE)

cout_d <- cout_commande("observation", 153, c("rendement", labo_inspection))

plans <- data.frame(
  plan          = c("A", "B", "C", "D"),
  cout          = c(cout_a, cout_b, cout_c, cout_d),
  n_hasard      = c(60, 97, 150, 153),
  n_par_engrais = c(37, 28, 17, NA)
)

# Plus petit écart détectable avec 80 % de puissance.
ecart_m3 <- function(n_total) {
  power.t.test(n = n_total / 2, sd = s_varietes, power = PUISSANCE,
               alternative = "one.sided")$delta
}

# var(c(gain, 0, 0)) vaut gain^2 / 3, donc gain = racine(3 * between.var).
gain_m4 <- function(n, s) {
  if (is.na(n)) {
    return(NA)
  }
  sqrt(3 * power.anova.test(groups = 3, n = n, within.var = s^2,
                            power = PUISSANCE)$between.var)
}

for (i in 1:nrow(plans)) {
  n <- plans$n_hasard[i]
  k <- plans$n_par_engrais[i]

  plans$M1_marge_s2[i]   <- round(marge_student(n, 2), 2)
  plans$M2_puiss_5[i]    <- round(100 * puissance_m2(n, 0.05))
  plans$M2_puiss_8[i]    <- round(100 * puissance_m2(n, 0.08))
  plans$M3_ecart[i]      <- round(ecart_m3(n), 2)
  plans$M4_gain[i]       <- round(gain_m4(k, s_cible), 1)
  plans$M4_gain_pessi[i] <- round(gain_m4(k, S_PESSIMISTE), 1)
}

print(plans, row.names = FALSE)

# Figure pour le rapport : puissance de M4 selon l'effectif par engrais.
effectifs <- 5:60
puissance_m4 <- function(s) {
  sapply(effectifs, function(n) {
    power.anova.test(groups = 3, n = n, between.var = var(c(gain, 0, 0)),
                     within.var = s^2)$power
  })
}

png("rapport/figures/plan_puissance_m4.png", width = 1400, height = 1000, res = 200)
plot(effectifs, puissance_m4(s_cible), type = "l", ylim = c(0, 1),
     xlab = "Arbres par engrais", ylab = "Puissance de l'ANOVA",
     main = "M4 : détecter un engrais à +4 kg")
lines(effectifs, puissance_m4(S_PESSIMISTE), lty = 2)
lines(effectifs, puissance_m4(s_rendement), lty = 3)
abline(h = PUISSANCE, col = "grey")
abline(v = 28, col = "grey")
legend("bottomright", lty = 1:3, bty = "n",
       legend = c("ciblage, s = 4,9 kg", "ciblage pessimiste, s = 6,5 kg",
                  "sans ciblage, s = 7,9 kg"))
invisible(dev.off())

# RÉSULTAT
#
#   plan  coût   M1 marge   M2 puissance    M3 écart    M4 gain détectable
#                (s = 2)    (p = 5 / 8 %)   détectable  (s = 4,9 / s = 6,5)
#   A     1 399  0,52       82 / 47 %       1,04 °Brix  3,1 / 4,1 kg
#   B     1 398  0,40       95 / 63 %       0,81 °Brix  3,6 / 4,8 kg
#   C     1 399  0,32       100 / 85 %      0,65 °Brix  4,6 / 6,2 kg
#   D     1 397  0,32       100 / 84 %      0,65 °Brix  impossible
#
# CONCLUSION
#   A gagne 0,5 kg de précision sur M4, mais fragilise M1, M2 et M3 : M1 peut
#     même dépasser la marge imposée de 0,5.
#   C ne détecte plus un gain de 4 kg sur la mission la mieux notée.
#   D abandonne M4 alors que l'expérience la rend possible : on ne pourrait pas
#     justifier ce renoncement.
#   B est le seul plan sans point faible majeur. C'est le meilleur choix.


# =============================================================================
# 8. Conclusion : plan proposé (plan B)
# =============================================================================

titre("Plan proposé")

commandes <- data.frame(
  numero  = 1:3,
  contenu = c("observation, 60 arbres, laboratoire + inspection",
              "expérience ciblée, 84 arbres (28 par engrais)",
              "observation, 37 arbres, laboratoire + inspection"),
  cout    = c(cout_commande("observation", 60, labo_inspection),
              cout_commande("experience", 84, ciblage = TRUE),
              cout_commande("observation", 37, labo_inspection))
)
commandes$solde <- BUDGET_INITIAL - cumsum(commandes$cout)
print(commandes, row.names = FALSE)

# RÉSULTAT
#   commande 1 : 380 DL, solde 1 020 DL   (M1, M2, M3)
#   commande 2 : 776 DL, solde   244 DL   (M4, M5)
#   commande 3 : 242 DL, solde     2 DL   (M1, M2, M3)
#
# CIBLAGE DE LA COMMANDE 2 : âge de 10 à 20 ans, altitude de 300 à 500 m,
# exposition sud, irrigation non. C'est le profil du verger de M5.
#
# POURQUOI TROIS COMMANDES ET PAS DEUX : séparer les arbres au hasard en 60 + 37
# coûte 20 DL de frais, mais la commande 1 mesure le vrai écart-type du sucre,
# et la commande 3 peut être ajustée.
#
# RÈGLES APRÈS LIVRAISON
#   - Commande 2 refusée, faute d'arbres : un refus n'est pas décompté. Élargir
#     l'âge (8 à 22 ans), puis l'altitude (250 à 550 m).
#   - Écart-type du sucre plus grand que prévu : garder le laboratoire sur toute
#     la commande 3, car M1 impose sa marge.
#   - Ne pas tester M2 et M3 après la commande 1 pour décider de continuer :
#     tester plusieurs fois augmente le risque de faux positif (CM4, "p-hacking").
#     Chaque test est fait une seule fois, sur les 97 arbres.
#
# LIMITES À ÉCRIRE DANS LE RAPPORT
#   - Tous les écarts-types viennent de 12 arbres, ou de 8 pour M4.
#   - Les gains détectables de M4 sont ceux de l'ANOVA globale. Tukey, qui
#     compare les engrais deux à deux, est un peu moins puissant.
#   - La recommandation de M4 ne vaudra que pour des vergers du profil ciblé.
#   - M3 suppose autant de Metz que de Nancy parmi les arbres au hasard.
#   - Il ne reste que 2 DL : aucune correction possible après la commande 3.
#
# MISSIONS QUI PEUVENT RESTER SANS CONCLUSION
#   - M5, irrigation : certain, car elle n'est jamais attribuée au hasard.
#   - M2 : probable si la vraie proportion approche 10 % (283 arbres
#     nécessaires, soit 20 + 283 x 2 = 586 DL en inspection seule).
#   - M4 : possible si l'écart réel entre engrais est inférieur à 3,6 kg.
