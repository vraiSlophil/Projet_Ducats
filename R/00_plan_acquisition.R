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
#   5. M4 — engrais : observer ou expérimenter ? cibler ou ajuster ?
#   6. M5 — prévision
#   7. Comparaison avec le plan ciblé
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

for (n in c(60, 100, 145)) {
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
#   n = 145 : rejet jusqu'à 14 tavelés ; puissance 99 %, 82 %, 51 %
#   n pour 80 % de puissance : 60 (p = 5 %), 136 (8 %), 283 (10 %)
#   power.prop.test : 111 par groupe
#
# CONCLUSION : on pourra conclure si la tavelure est rare (environ 5 %). En
# visant p = 8 % (136 arbres), 145 arbres inspectés donnent 82 % de puissance :
# c'est le rôle de la commande 4 (inspection seule, 2 DL par arbre, la mission
# la moins chère à renforcer). Si p est proche de 10 %, il faudrait environ
# 283 arbres. "On ne peut pas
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


# --- 5.2 Réduire la variabilité : cibler ou ajuster ? ------------------------
#
# QUESTION : le rendement varie beaucoup (écart-type 7,9 kg). Deux moyens de
# réduire cette variabilité :
#   - CIBLER des arbres semblables (+ 2 DL par arbre) ;
#   - AJUSTER : mettre l'âge, l'altitude et l'irrigation dans le modèle
#     (régression multiple, CM6). C'est gratuit : la fiche est incluse dans
#     l'expérience.
#
# OUTIL : régression du rendement sur les variables de la fiche. L'écart-type
# résiduel est la variabilité qui reste quand ces variables sont prises en compte.

s_rendement <- sd(echantillon_appel$rendement_kg)

# (a) Ajustement sur la fiche, sur les 12 arbres.
modele_fiche <- lm(rendement_kg ~ age + altitude + irrigation, data = echantillon_appel)
s_ajuste     <- sigma(modele_fiche)
ddl_ajuste   <- df.residual(modele_fiche)
ic_s_ajuste  <- s_ajuste * sqrt(ddl_ajuste / qchisq(c(0.975, 0.025), ddl_ajuste))

# (b) Ciblage sur des arbres non irrigués de 10 à 20 ans : l'effet de l'âge est
# estimé chez les non irrigués, puis l'âge varie encore sur une plage de 10 ans.
# Variance d'une loi uniforme de largeur L : L^2 / 12 (CM1).
non_irrigues <- echantillon_appel[echantillon_appel$irrigation == "non", ]
modele_age   <- lm(rendement_kg ~ age, data = non_irrigues)
pente_age    <- coef(modele_age)[["age"]]
s_cible      <- sqrt(sigma(modele_age)^2 + pente_age^2 * 10^2 / 12)

# Le ciblage coûte 9 DL par arbre au lieu de 7. Il n'est rentable que s'il
# réduit l'écart-type d'un facteur au moins racine(7 / 9), puisque l'effectif
# nécessaire est proportionnel à la variance.
seuil_rentable <- sqrt(PRIX_EXPERIENCE / (PRIX_EXPERIENCE + PRIX_CIBLAGE))

cat("écart-type du rendement, tous arbres     :", round(s_rendement, 2), "kg\n")
cat("écart-type après ajustement (fiche)      :", round(s_ajuste, 2), "kg, IC 95 % : [",
    round(ic_s_ajuste[1], 1), ";", round(ic_s_ajuste[2], 1), "],", ddl_ajuste, "ddl\n")
cat("écart-type attendu avec ciblage          :", round(s_cible, 2), "kg\n")
cat("ciblage rentable si écart-type <", round(seuil_rentable * s_ajuste, 2), "kg\n")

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
#   écart-type brut                 : 7,88 kg
#   après ajustement sur la fiche   : 4,65 kg, IC [3,1 ; 8,9], 8 ddl
#   avec ciblage (estimation)       : 4,86 kg
#   ciblage rentable si écart-type < 4,10 kg
#
# CONCLUSION : l'ajustement fait aussi bien que le ciblage (4,65 contre 4,86),
# gratuitement. Le ciblage coûterait 28 % de plus par arbre sans gain de
# précision. On NE CIBLE PAS l'expérience et on ajuste sur la fiche (analyse de
# covariance). Deux avantages en plus :
#   - la recommandation de M4 vaut pour toute la Lorraine, pas pour un seul
#     type de verger ;
#   - l'expérience contient des arbres irrigués, indispensables à M5.
# Attention : 4,65 vient de 12 arbres et 8 ddl, son IC est très large. On
# teste donc aussi des cas pessimistes à 6 et 7 kg.


# --- 5.3 Combien d'arbres par engrais ? --------------------------------------
#
# QUESTION : combien d'arbres pour détecter un écart de 4 kg entre deux engrais
# (18 % du rendement moyen) ?
#
# OUTIL : le Syndicat veut savoir QUEL engrais recommander, donc on compare les
# engrais deux à deux (3 comparaisons). Pour garder 5 % de risque global, on
# divise le risque par 3 (correction de Bonferroni, CM5) : power.t.test avec
# sig.level = 0,05 / 3. Dans l'analyse finale, la correction de Holm, un peu plus
# puissante, garantira le même risque global.

ECART_M4 <- 4
ALPHA_M4 <- ALPHA / 3
SIGMAS_M4 <- c(estime = s_ajuste, prudent = 6, pessimiste = 7)

n_m4 <- function(s, ecart = ECART_M4) {
  ceiling(power.t.test(delta = ecart, sd = s, sig.level = ALPHA_M4,
                       power = PUISSANCE)$n)
}

# Plus petit écart détectable avec n arbres par engrais.
ecart_m4 <- function(n, s) {
  power.t.test(n = n, sd = s, sig.level = ALPHA_M4, power = PUISSANCE)$delta
}

for (s in SIGMAS_M4) {
  n <- n_m4(s)
  cat("s =", round(s, 2), "kg :", n, "par engrais,",
      cout_commande("experience", 3 * n), "DL sans ciblage\n")
}
cat("avec 30 par engrais, écart détectable :",
    round(sapply(SIGMAS_M4, ecart_m4, n = 30), 1), "kg\n")
cat("pour comparaison, sans ajustement (s = 7,88) :", n_m4(s_rendement), "par engrais\n")

# RÉSULTAT
#   s = 4,65 : 30 par engrais, 650 DL
#   s = 6    : 49 par engrais, 1 049 DL
#   s = 7    : 66 par engrais, 1 406 DL (hors budget)
#   avec 30 par engrais : écart détectable 4,0 / 5,1 / 6,0 kg
#   sans ajustement : 83 par engrais (hors budget)
#
# CONCLUSION : 90 arbres (30 par engrais) pour 650 DL détectent 4 kg si
# l'écart-type ajusté tient. S'il vaut 6 ou 7 kg, on ne détectera que 5 à 6 kg :
# limite à écrire dans le rapport et à vérifier à la livraison.


# =============================================================================
# 6. M5 — Rendement d'un verger de 15 ans, 400 m, sud, non irrigué, sans engrais
# =============================================================================
#
# QUESTION : faut-il acheter des arbres pour M5 ?
#
# OUTIL : régression multiple du rendement sur la fiche et l'engrais, puis
# intervalle de prédiction (CM6). Le sujet demande un rendement "par arbre" :
# on prédit un arbre, pas la moyenne du verger. L'intervalle de confiance de la
# moyenne, plus étroit, est donné en plus.
#
# IDÉE : réutiliser les 90 arbres de l'expérience. Ils sont tirés au hasard dans
# le registre (règle du sujet pour toutes les commandes) et ont rendement et
# fiche. Le modèle utilise TOUS les arbres, avec l'engrais comme variable : le
# profil "sans engrais" en est un cas particulier.

titre("M5 : prévision")

P_MODELE_M5 <- 7   # constante, âge, altitude, exposition, irrigation, 2 engrais

demi_largeur_prediction <- function(n, s = s_ajuste) {
  qt(0.975, df = n - P_MODELE_M5) * s * sqrt(1 + P_MODELE_M5 / n)
}
demi_largeur_confiance <- function(n, s = s_ajuste) {
  qt(0.975, df = n - P_MODELE_M5) * s * sqrt(P_MODELE_M5 / n)
}

for (n in c(90)) {
  cat("n =", n, ": prédiction d'un arbre à +/-", round(demi_largeur_prediction(n), 1),
      "kg ; moyenne du verger à +/-", round(demi_largeur_confiance(n), 1),
      "kg (levier moyen p/n, ordre de grandeur)\n")
}

# Combien d'arbres irrigués dans l'expérience ? Ordre de grandeur avec la part
# de l'échantillon d'appel.
part_irrigues <- mean(echantillon_appel$irrigation == "oui")
cat("arbres irrigués attendus dans l'expérience : environ",
    round(90 * part_irrigues), "sur 90\n")

# RÉSULTAT
#   n = 90 : +/- 9,6 kg pour un arbre, +/- 2,6 kg pour la moyenne du verger
#   environ 30 arbres irrigués sur 90
#
# CONCLUSION : M5 ne coûte rien de plus. Acheter plus d'arbres n'affinerait
# presque pas la prévision d'un arbre, car les arbres diffèrent entre eux (le
# "1 +" de la formule).
#
# IRRIGATION : l'expérience contient des arbres irrigués et non irrigués, donc
# on pourra CHIFFRER l'écart de rendement entre eux, à âge, altitude, exposition
# et engrais égaux. Mais la Coopérative n'attribue au hasard que l'engrais :
# cet écart est une ASSOCIATION, pas la preuve de ce que rapporterait
# l'installation de l'irrigation (sol, soins du producteur, etc.). C'est la
# réponse que le sujet attend ("dites ce que vos données permettent, ou non,
# d'affirmer").
#
# À VÉRIFIER À LA LIVRAISON : des arbres proches du profil (environ 15 ans,
# 400 m) pour ne pas extrapoler ; un terme âge^2 si l'effet de l'âge n'est pas
# linéaire (arbres très jeunes ou très vieux, possibles sans ciblage).


# =============================================================================
# 7. Comparaison avec le plan ciblé
# =============================================================================
#
# QUESTION : le plan sans ciblage (O) fait-il mieux que le plan ciblé (B),
# première version de cette PR ?
#
#   B. Ciblé    : 60 au hasard, expérience ciblée 84 arbres, 37 au hasard (2 DL restants)
#   O. Optimal  : 60 au hasard, expérience 90 arbres sans ciblage, 40 au hasard,
#                 puis 45 arbres en inspection seule pour M2
#
# Barème : plan 4, journal 2, M1 2, M2 2, M3 2,5, M4 4, M5 2, bilan 1,
# qualité 0,5.

titre("Comparaison des plans")

labo_inspection <- c("laboratoire", "inspection")

cout_b <- cout_commande("observation", 60, labo_inspection) +
          cout_commande("experience", 84, ciblage = TRUE) +
          cout_commande("observation", 37, labo_inspection)

cout_o <- cout_commande("observation", 60, labo_inspection) +
          cout_commande("experience", 90) +
          cout_commande("observation", 40, labo_inspection) +
          cout_commande("observation", 45, "inspection")

plans <- data.frame(
  plan          = c("B ciblé", "O optimal"),
  cout          = c(cout_b, cout_o),
  n_labo        = c(97, 100),
  n_inspection  = c(97, 145),
  n_par_engrais = c(28, 30),
  s_m4          = c(s_cible, s_ajuste),
  irrigation_m5 = c("impossible", "association chiffrable")
)

ecart_m3 <- function(n_total) {
  power.t.test(n = n_total / 2, sd = s_varietes, power = PUISSANCE,
               alternative = "one.sided")$delta
}

for (i in 1:nrow(plans)) {
  plans$M1_marge_s2[i]  <- round(marge_student(plans$n_labo[i], 2), 2)
  plans$M2_puiss_5[i]   <- round(100 * puissance_m2(plans$n_inspection[i], 0.05))
  plans$M2_puiss_8[i]   <- round(100 * puissance_m2(plans$n_inspection[i], 0.08))
  plans$M3_ecart[i]     <- round(ecart_m3(plans$n_labo[i]), 2)
  plans$M4_ecart[i]     <- round(ecart_m4(plans$n_par_engrais[i], plans$s_m4[i]), 1)
  plans$M4_ecart_s7[i]  <- round(ecart_m4(plans$n_par_engrais[i], 7), 1)
}
plans$s_m4 <- round(plans$s_m4, 2)

print(plans, row.names = FALSE)

# Figure pour le rapport : puissance de M4 selon l'effectif par engrais.
effectifs <- 5:80
puissance_m4 <- function(s) {
  sapply(effectifs, function(n) {
    power.t.test(n = n, delta = ECART_M4, sd = s, sig.level = ALPHA_M4)$power
  })
}

png("rapport/figures/plan_puissance_m4.png", width = 1400, height = 1000, res = 200)
plot(effectifs, puissance_m4(s_ajuste), type = "l", ylim = c(0, 1),
     xlab = "Arbres par engrais", ylab = "Puissance (comparaison deux à deux)",
     main = "M4 : détecter un écart de 4 kg entre deux engrais")
lines(effectifs, puissance_m4(6), lty = 2)
lines(effectifs, puissance_m4(7), lty = 3)
abline(h = PUISSANCE, col = "grey")
abline(v = 30, col = "grey")
legend("bottomright", lty = 1:3, bty = "n",
       legend = c("ajusté, s = 4,65 kg", "prudent, s = 6 kg", "pessimiste, s = 7 kg"))
invisible(dev.off())

# RÉSULTAT
#
#   plan  coût   M1 marge  M2 puissance   M3 écart    M4 écart détectable   M5 irrigation
#                (s = 2)   (p = 5 / 8 %)  détectable  (s du plan / s = 7)
#   B     1 398  0,40      95 / 63 %      0,81 °Brix  4,3 / 6,2 kg          impossible
#   O     1 400  0,40      99 / 82 %      0,80 °Brix  4,0 / 6,0 kg          chiffrable
#
# CONCLUSION : O fait au moins aussi bien que B sur chaque mission, pour le même
# budget. Le ciblage de B coûtait 168 DL (84 x 2) sans réduire la variance ; O
# les réinvestit dans 6 arbres d'expérience de plus et dans 45 inspections qui
# font passer M2 de 63 à 82 % de puissance (p = 8 %). O garde aussi les arbres
# irrigués nécessaires à M5 et une recommandation valable pour toute la Lorraine.


# =============================================================================
# 8. Conclusion : plan proposé (plan O)
# =============================================================================

titre("Plan proposé")

commandes <- data.frame(
  numero  = 1:4,
  contenu = c("observation, 60 arbres, laboratoire + inspection",
              "expérience, 90 arbres (30 par engrais), sans ciblage",
              "observation, 40 arbres, laboratoire + inspection",
              "observation, 45 arbres, inspection seule (conditionnelle)"),
  cout    = c(cout_commande("observation", 60, labo_inspection),
              cout_commande("experience", 90),
              cout_commande("observation", 40, labo_inspection),
              cout_commande("observation", 45, "inspection"))
)
commandes$solde <- BUDGET_INITIAL - cumsum(commandes$cout)
print(commandes, row.names = FALSE)

# RÉSULTAT
#   commande 1 : 380 DL, solde 1 020 DL   (M1, M2, M3)
#   commande 2 : 650 DL, solde   370 DL   (M4, M5)
#   commande 3 : 260 DL, solde   110 DL   (M1, M2, M3)
#   commande 4 : 110 DL, solde     0 DL   (M2)
#
# CALENDRIER : les commandes 1 et 2 sont indépendantes (l'expérience n'est plus
# ciblée et les arbres au hasard n'ont pas de rendement), elles partent ensemble.
# La commande 3 part après analyse de la livraison 1, la commande 4 au plus tard
# le mardi 05/01/2027 à midi.
#
# RÈGLES APRÈS LA LIVRAISON 1 (60 arbres)
# Ce sont des règles d'ARRÊT pour futilité : on arrête de dépenser sur une
# mission qui ne peut plus conclure, mais on ne teste rien en avance. Chaque
# test est fait une seule fois, sur tous les arbres (CM4, pas de "p-hacking").
# Arrêter pour futilité ne peut pas augmenter le risque de faux positif.
#   - M2, au plus 8 arbres tavelés : plan inchangé.
#   - M2, 9 à 14 arbres tavelés : la commande 4 devient indispensable (seuil de
#     rejet à 145 arbres : 14 tavelés).
#   - M2, 15 arbres tavelés ou plus : le seuil est déjà dépassé, M2 ne peut plus
#     conclure. Commande 3 sans inspection (20 + 40 x 5 = 220 DL), pas de
#     commande 4 ; les 150 DL restants vont au laboratoire pour M3 (26 arbres
#     de plus : 20 + 26 x 5 = 150 DL).
#   - M1 : 100 arbres donnent une marge d'au plus 0,5 si s <= 2,52. Au-delà,
#     agrandir la commande 3.
#
# LIMITES À ÉCRIRE DANS LE RAPPORT
#   - Tous les écarts-types viennent de 12 arbres (8 ddl pour M4).
#   - Les écarts détectables de M4 supposent l'ajustement sur la fiche ; un
#     effet non linéaire de l'âge (arbres très jeunes ou très vieux) peut
#     augmenter l'écart-type résiduel.
#   - M5 repose sur des rendements de la saison suivante, sous un engrais
#     attribué au hasard.
#   - M3 suppose autant de Metz que de Nancy parmi les arbres au hasard.
#
# MISSIONS QUI PEUVENT RESTER SANS CONCLUSION
#   - M5, effet causal de l'irrigation : certain, car elle n'est jamais
#     attribuée au hasard (on chiffre seulement une association).
#   - M2 : probable si la vraie proportion approche 10 % (283 arbres
#     nécessaires, soit 20 + 283 x 2 = 586 DL en inspection seule).
#   - M4 : possible si l'écart réel entre engrais est inférieur à 4 kg, ou si
#     l'écart-type ajusté est plus grand que prévu.
