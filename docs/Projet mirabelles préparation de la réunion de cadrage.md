# Projet mirabelles : préparation de la réunion de cadrage

Dec 4, 2026 · @Nathan

Recommandation : 3 commandes (380 + 650 + 260 = 1 290 DL) et une 4e en réserve (110 DL). Une expérience de 90 arbres répond à M4 et alimente M5. Un échantillon aléatoire de 100 arbres mesurés (sucre, tavelure) répond à M1, M2 et M3.

## Contraintes du sujet

Le sujet impose un budget fixe, peu de commandes et un délai de livraison. Ces trois points structurent tout le plan.

| Élément | Règle du sujet |
| --- | --- |
| Budget | 1 400 DL |
| Commandes | 4 au plus, 20 DL de frais par commande |
| Livraison | 2 jours ouvrés, dernière commande mardi 05/01/2027 à midi |
| Rendu | jeudi 07/01/2027 à 23h59 sur arche : rapport PDF de 5 pages au plus (hors annexes) et script R commenté |
| Soutenance | 10 minutes, les deux membres doivent savoir expliquer tout le travail |
| Données | tirage sans remise dans le registre de 5 000 arbres, propre à chaque groupe |
| Échantillon d'appel | 12 arbres gratuits, utilisables pour planifier, interdits dans l'étude |

Prix par arbre : fiche 1 DL, rendement +3, laboratoire (sucre et calibre) +4, inspection (tavelure) +1, ciblage +2, expérience 7 DL tout compris (ciblage possible, sauf sur l'engrais).

Barème : plan et calculs d'effectifs 4 points, M4 4 points, M3 2,5 points, M1 M2 M5 2 points chacune, journal des commandes 2 points, bilan critique 1 point, qualité 0,5 point. Une conclusion fausse obtenue à grands frais vaut moins qu'une absence de conclusion bien argumentée.

## Démarche statistique : pourquoi ces outils

Chaque décision d'achat vient d'un calcul. Voici la chaîne de raisonnement commune aux cinq missions, puis le détail mission par mission.

**1. Population et échantillon.** La population est le registre des N = 5 000 mirabelliers. Ses caractéristiques (la moyenne μ du sucre, la proportion p d'arbres atteints de tavelure) sont fixes et inconnues. On ne peut mesurer que n arbres, chacun payé.

**2. Pourquoi un tirage aléatoire.** Le sujet tire les arbres au hasard sans remise. Chaque arbre a la même probabilité d'être choisi, donc la moyenne de l'échantillon vise juste en moyenne. Comme n reste inférieur à 5 % de N, le tirage sans remise se comporte comme des variables indépendantes de même loi (le facteur correctif 1 − (n − 1)/(N − 1) vaut environ 0,98 pour n = 100 et se néglige). Le ciblage (+2 DL) casserait cette représentativité : on l'évite pour M1 et M2, qui portent sur toute la Lorraine.

**3. Pourquoi des moyennes.** M1, M3, M4 et M5 demandent une moyenne ou une différence de moyennes. M2 demande une proportion, qui est la moyenne d'une variable valant 0 (sain) ou 1 (tavelé). La moyenne d'échantillon est un estimateur sans biais de μ et sa variance décroît en 1/n (CM2). La médiane n'est pas demandée et son intervalle exigerait un bootstrap, vu plus tard.

```latex
\bar X=\frac{1}{n}\sum_{i=1}^{n}X_i \qquad s^2=\frac{1}{n-1}\sum_{i=1}^{n}(X_i-\bar X)^2 \qquad \mathrm{SE}(\bar X)=\frac{s}{\sqrt n}
```

Le diviseur n − 1 rend s² sans biais : avec la division par n, E(s²) = σ²(n − 1)/n sous-estime σ² (CM2). R (`var`, `sd`) divise par n − 1.

**4. Pourquoi un intervalle de confiance.** Une moyenne seule ne dit pas sa précision : un autre échantillon donnerait une autre valeur. L'intervalle de confiance quantifie cette imprécision. Le sujet l'exige : M1 fixe une marge maximale, M3 et M5 demandent un intervalle.

```latex
IC_{95\,\%}(\mu)=\bar X\pm t_{0{,}975;\,n-1}\,\frac{s}{\sqrt n}
```

On prend le quantile de Student plutôt que celui de la loi normale (1,96) parce que σ est inconnu et remplacé par s, lui-même aléatoire. Pour n = 12 le quantile vaut 2,201 ; il tend vers 1,96 quand n grandit (CM2 : utiliser Student dès que σ est inconnu).

**5. Pourquoi un test d'hypothèse.** M2 et M3 posent une question oui ou non à un risque de 5 %. Un test décide ; l'intervalle de confiance chiffre ensuite l'écart. Les deux concordent : on rejette l'égalité au risque 5 % exactement quand 0 sort de l'intervalle à 95 % de l'écart.

**6. Pourquoi un calcul de puissance avant d'acheter.** Chaque arbre coûte de l'argent et le budget est fixe. La puissance 1 − β est la probabilité de détecter un effet réel de taille donnée. On la fixe à 80 % (convention usuelle, à valider avec le groupe) et on cherche le plus petit n qui l'atteint. Cet effectif n fixe le coût de la réponse à chaque mission.

## Variables du problème

Une variable d'intérêt (le résultat mesuré) est expliquée par des facteurs et des covariables lus sur la fiche de l'arbre. Les valeurs ci-dessous viennent des 12 arbres d'appel, utilisés seulement pour planifier.

| Symbole | Variable | Type | Valeurs observées | Rôle |
| --- | --- | --- | --- | --- |
| S | taux de sucre (°Brix) | numérique continue | 13,1 à 18,7 ; moyenne 16,12 | résultat de M1 et M3 |
| T | tavelure | binaire (1 = oui, 0 = non) | 2 arbres sur 12 valent 1 | résultat de M2 |
| V | variété | catégorielle (Metz, Nancy) | 6 et 6 | facteur de M3 |
| R | rendement (kg par arbre) | numérique continue | 7,2 à 35,3 ; moyenne 22,5 | résultat de M4 et M5 |
| E | engrais | catégorielle (aucun, organique, minéral) | 4, 2 et 6 arbres | facteur de M4 (attribué au hasard dans l'expérience), variable de profil de M5 |
| A | âge (années) | numérique | 4 à 33 | covariable de M4 et M5 |
| H | altitude (m) | numérique | 175 à 474 | covariable de M4 et M5 |
| I | irrigation | binaire (1 = oui) | 4 arbres sur 12 valent 1 | covariable de M4, variable de profil de M5 |
| X | exposition sud | binaire (1 = sud) | 3 arbres sur 12 valent 1 | covariable de M4, variable de profil de M5 |
| D | département | catégorielle (54, 55, 57, 88) | 6, 2, 2 et 2 arbres | covariable possible de M3 |

Le calibre vient dans la même prestation de laboratoire que le sucre, sans supplément, mais aucune mission ne le demande : il n'entre dans aucun calcul.

## M1 : taux de sucre moyen

**Question.** Estimer le taux de sucre moyen μ des mirabelles de Lorraine par un intervalle de confiance à 95 % de marge au plus 0,5 °Brix.

**Variable et échantillon.** Sᵢ est le taux de sucre de l'arbre i, mesuré en laboratoire sur n arbres tirés au hasard, sans ciblage (commandes 1 et 3). μ est la moyenne des 5 000 arbres du registre.

**Explication de l'outil.** Le sujet demande une moyenne avec une marge : l'outil est l'intervalle de confiance de la moyenne. On utilise le quantile de Student, car l'écart-type σ du sucre est inconnu. Pour n ≥ 30, le théorème central limite justifie l'intervalle même si le sucre n'est pas exactement normal (CM2). La marge m dépend de n : plus on mesure d'arbres, plus elle rétrécit en 1/√n. Fixer m ≤ 0,5 donne donc l'effectif minimal, et l'effectif donne le prix.

**Formules.**

```latex
m=t_{0{,}975;\,n-1}\,\frac{s}{\sqrt n}\le 0{,}5 \quad\Longrightarrow\quad n\ge\left(\frac{t_{0{,}975;\,n-1}\;s}{0{,}5}\right)^{2}
```

Comme t dépend de n, on part de t = 1,96 puis on itère avec le quantile de Student.

**Valeurs.**

- Sur les 12 arbres d'appel : X̄ = 16,12 ; s = 1,59 ; t₁₁ = 2,201. La marge vaut 2,201 × 1,59 / √12 = 1,01, soit un intervalle \[15,10 ; 17,13\] : deux fois trop large.
- Effectif requis : n ≥ (1,96 × 1,59 / 0,5)² = 38,9, soit 42 arbres après correction par Student. Pour s = 1,8 : 53 arbres. Pour s = 2,0 : 64. Pour s = 2,71 (borne haute de l'IC de s) : 116.
- Marge obtenue avec 100 arbres : 0,32 pour s = 1,59 et 0,40 pour s = 2,0. Avec les 60 arbres de la commande 1, la marge reste ≤ 0,5 tant que s ≤ 1,94.

**Conclusion.** M1 demande au moins 42 arbres mesurés, davantage si l'écart-type réel dépasse 1,6. La commande 1 (60 arbres) répond à M1 si s ≤ 1,94 ; sinon la commande 3 complète. M1 ne justifie pas d'aller au delà de 100 arbres : les arbres supplémentaires servent M2 et M3.

## M2 : label de qualité (tavelure)

**Question.** Le Syndicat peut-il affirmer, au risque de 5 %, que moins de 15 % des arbres sont atteints de tavelure ?

**Variable et échantillon.** Tᵢ vaut 1 si l'arbre i est tavelé et 0 sinon ; p est la proportion d'arbres tavelés dans le registre. Sur n arbres tirés au hasard et inspectés (+1 DL par arbre, sans ciblage), X = ΣTᵢ est le nombre d'arbres atteints. Pour n petit devant N, X suit une loi binomiale B(n ; p).

**Explication de l'outil.** La question est oui ou non, avec un risque : c'est un test d'hypothèse. On place l'affirmation à prouver, p < 0,15, en hypothèse alternative H1. On ne rejette H0 (p ≥ 0,15) que si les données la contredisent avec un risque d'erreur d'au plus 5 % : le Syndicat n'affirme à tort que dans 5 % des cas. Le test est unilatéral, car seule la direction « moins de 15 % » intéresse le label. On choisit le test binomial exact plutôt que l'approximation normale (intervalle de Wald) : celle-ci tient mal pour n petit ou p loin de 50 %, et sort parfois de \[0 ; 1\] (CM2). Le test exact garantit un risque réel inférieur à 5 %.

**Formules.**

```latex
H_0:\ p\ge 0{,}15 \qquad H_1:\ p<0{,}15 \qquad \text{rejet de } H_0 \text{ si } X\le c
```

```latex
c=\max\{k:\ P(B(n;0{,}15)\le k)\le 0{,}05\} \qquad \text{puissance}(p)=P(B(n;p)\le c)
```

**Valeurs.**

- Sur les 12 arbres d'appel : 2 arbres sur 12, soit 16,7 %, avec un intervalle de Wilson de 4,7 % à 44,8 %. Ces données ne disent rien du seuil de 15 %.
- n = 60 : c = 4 (risque réel 4,2 %). Puissance : 82 % si p = 5 %, 59 % si 7 %, 47 % si 8 %, 27 % si 10 %.
- n = 100 : c = 8 (risque réel 2,8 %). Puissance : 94 % si p = 5 %, 73 % si 7 %, 59 % si 8 %, 32 % si 10 %.
- Effectif pour 80 % de puissance : 59 arbres si p = 5 %, 134 si 8 %, 281 si 10 %. Pour p = 10 %, ces 281 arbres coûteraient 20 + 281 × 2 = 582 DL (fiche + inspection).

**Conclusion.** Avec 100 arbres inspectés, le Syndicat peut affirmer p < 15 % si au plus 8 arbres sont atteints. Ce résultat est probable si p vaut 5 % ou moins, incertain autour de 7 %, et improbable au-dessus de 8 %. Dans ce dernier cas, la réponse sera « les données ne permettent pas de conclure », argumentée par ces puissances et par le coût de 582 DL qu'il aurait fallu pour p = 10 %. L'inspection ajoute 1 DL par arbre déjà acheté : on l'inclut sur tous les arbres aléatoires.

## M3 : Metz contre Nancy (sucre)

**Question.** Les mirabelles de Metz sont-elles plus sucrées que celles de Nancy, et de combien (intervalle de confiance) ?

**Variables et échantillon.** S est le taux de sucre, V la variété. μ\_M et μ\_N sont les moyennes de sucre des deux variétés dans le registre. Les données sont les arbres aléatoires des commandes 1 et 3 : le tirage au hasard les répartit entre Metz et Nancy dans la proportion du registre, inconnue (6 et 6 sur 12 dans l'échantillon d'appel). On vise environ 50 arbres par variété.

**Explication de l'outil.** On compare deux moyennes : test t de comparaison de deux échantillons indépendants, puis intervalle de confiance de l'écart μ\_M − μ\_N pour répondre « de combien ». On choisit trois points :

- Test non apparié : les arbres Metz et Nancy sont des arbres différents, sans lien un à un.
- Variante de Welch plutôt que variances égales : les écarts-types diffèrent sur l'échantillon d'appel (1,93 contre 1,20) et les effectifs seront inégaux.
- Test bilatéral : il ne préjuge pas du sens de l'écart, et l'intervalle de confiance couvre les deux signes. Le choix du test unilatéral (H1 : μ\_M > μ\_N), plus puissant mais restreint à un sens, est à décider avec Romain.

La variété ne se randomise pas : l'écart peut venir du département ou de l'altitude (4 arbres Metz sur 6 sont dans le 54 sur l'échantillon d'appel). On ajustera avec une régression S \~ V + D + H, dont toutes les covariables sont gratuites sur la fiche.

**Formules.**

```latex
t=\frac{\bar S_M-\bar S_N}{\sqrt{\dfrac{s_M^2}{n_M}+\dfrac{s_N^2}{n_N}}} \qquad IC_{95\,\%}(\mu_M-\mu_N)=(\bar S_M-\bar S_N)\pm t_{0{,}975;\,\nu}\sqrt{\frac{s_M^2}{n_M}+\frac{s_N^2}{n_N}}
```

```latex
n_{\text{par groupe}}\approx 2\,\frac{(t_{1-\alpha/2}+t_{1-\beta})^{2}\,\sigma^{2}}{\Delta^{2}} \qquad (\alpha=0{,}05,\ 1-\beta=0{,}80)
```

**Valeurs.**

- Sur les 12 arbres : Metz 15,70 (s = 1,93, 6 arbres), Nancy 16,53 (s = 1,20, 6 arbres). Écart − 0,83 ; erreur standard 0,93 ; ν = 8,3 degrés de liberté ; t = − 0,90 ; p = 0,39 ; IC à 95 % de l'écart : \[− 2,96 ; 1,29\]. L'intervalle contient 0 : aucune conclusion.
- Effectif par variété (σ = 1,6) : 113 pour détecter 0,6 °Brix, 64 pour 0,8, 42 pour 1,0.
- Écart détectable à 80 % avec 50 arbres par variété : 0,91 °Brix si σ = 1,6 ; 0,80 si σ = 1,4 ; 1,02 si σ = 1,8. Avec 30 par variété (commande 1 seule) : 1,18.

**Conclusion.** Les 100 arbres aléatoires du plan A détectent un écart d'environ 0,9 °Brix ou plus, soit 5,6 % du sucre moyen (16,12). Un écart de 0,8 °Brix, du même ordre que celui de l'échantillon d'appel, demanderait 64 arbres par variété, donc 28 arbres de plus (28 × 6 = 168 DL), au-dessus de la réserve de 110 DL. Si l'écart réel est plus petit, la réponse sera « les données ne permettent pas de conclure », argumentée par ces effectifs.

## M4 : quel engrais recommander

**Question.** Quel engrais recommander à un producteur qui veut augmenter son rendement, en mesurant l'effet de l'engrais lui-même, « sans rien modifier d'autre dans son verger » ?

**Variables et échantillon.** R est le rendement en kg par arbre. E est l'engrais (aucun, organique, minéral), attribué au hasard par la Coopérative dans une expérience. A, H, I et X (âge, altitude, irrigation, exposition sud) viennent de la fiche, comprise dans les 7 DL. L'échantillon est la commande 2 : 90 arbres, 30 par engrais, sans ciblage.

**Pourquoi une expérience et pas une observation.** Dans l'échantillon d'appel, l'âge moyen des arbres est de 28,8 ans sans engrais, 23,5 ans avec l'organique et 15,3 ans avec le minéral, et l'âge augmente le rendement (+ 0,51 kg par an, IC à 95 % : 0,19 à 0,84). Les rendements moyens par engrais (20,8 ; 25,0 ; 22,8 kg) mélangent l'effet de l'engrais et celui de l'âge : c'est une variable de confusion (CM6). Quand l'engrais est attribué au hasard, il est indépendant de l'âge, de l'altitude, de l'irrigation et de l'exposition en moyenne. La différence de rendement entre deux groupes d'engrais est alors l'effet de l'engrais, ce que la question demande.

**Explication de l'outil.** On écrit un modèle linéaire du rendement sur l'engrais et les covariables de la fiche (analyse de covariance). Trois choix :

- La randomisation écarte le biais de confusion. Les covariables réduisent l'écart-type résiduel, donc l'effectif nécessaire.
- On compare les engrais deux à deux et on donne un intervalle de confiance de chaque écart, car la recommandation demande de combien.
- Il y a 3 comparaisons (aucun/organique, aucun/minéral, organique/minéral) : on divise le risque par 3 (correction de Bonferroni, α' = 0,05/3 = 0,0167) pour garder 5 % de risque global.

**Formules.**

```latex
R_i=\beta_0+\beta_{\mathrm{org}}\,\mathbb 1_{E_i=\mathrm{org}}+\beta_{\mathrm{min}}\,\mathbb 1_{E_i=\mathrm{min}}+\beta_A A_i+\beta_H H_i+\beta_I I_i+\beta_X X_i+\varepsilon_i,\qquad \varepsilon_i\sim N(0,\sigma^2)
```

```latex
IC(\Delta)=(\hat\beta_b-\hat\beta_a)\pm t_{1-\alpha'/2;\,n-7}\;\mathrm{SE} \qquad n_{\text{par bras}}\approx 2\,\frac{(t_{1-\alpha'/2}+t_{1-\beta})^{2}\,\sigma^{2}}{\Delta^{2}},\quad \alpha'=\frac{0{,}05}{3}
```

**Valeurs.**

- Écart-type du rendement sur les 12 arbres : 7,88 kg. Après ajustement sur âge, altitude et irrigation : 4,65 kg (8 degrés de liberté), soit une variance divisée par 3 (rapport 0,35).
- Effectif par engrais pour détecter Δ = 4 kg (80 %, α' = 0,0167) : 83 sans ajustement, 30 avec ajustement (σ = 4,65). Pour Δ = 3 : 52 ; pour Δ = 3,5 : 39 ; pour Δ = 5 : 20.
- Écart détectable avec 30 arbres par engrais : 4,0 kg si σ = 4,65 et 5,2 kg si σ = 6. Avec 40 par engrais : 3,4 kg et 4,4 kg.
- L'écart de 4 kg vaut 18 % du rendement moyen de 22,5 kg. Ce seuil de pertinence est une hypothèse à valider.

**Conclusion.** 90 arbres (650 DL) suffisent à détecter un gain de 4 kg par arbre entre deux engrais si l'écart-type résiduel vaut 4,65. Il n'est pas certain que cette valeur tienne, puisqu'elle sort de 12 arbres. La recommandation sera l'engrais au meilleur rendement ajusté, à condition que son écart avec les autres soit significatif, avec son intervalle de confiance. Sinon : « aucune différence détectable », justifiée par la puissance.

## M5 : prévision du rendement

**Question.** Un producteur a un verger de 15 ans, à 400 m d'altitude, exposé sud, non irrigué, sans engrais. Quel rendement par arbre peut-il espérer (intervalle) ? Et avec l'irrigation, que permettent d'affirmer les données ?

**Variables et échantillon.** R est le rendement. Le profil du producteur est x₀ = (A = 15, H = 400, X = 1, I = 0, E = aucun). L'échantillon est celui de la commande 2 : 90 arbres avec rendement et fiche, d'âges, d'altitudes, d'expositions et d'irrigations variés, dont un tiers sans engrais.

**Explication de l'outil.** On réutilise le modèle linéaire de M4 pour prédire R au profil x₀. On évite la moyenne des arbres « semblables » : un profil qui cumule 5 conditions est très rare dans le registre, et un ciblage aussi strict risquerait d'être refusé ou de ne livrer que quelques arbres (fréquence inconnue, à ne pas supposer). La régression utilise tous les arbres, sous l'hypothèse que le rendement varie linéairement avec l'âge et l'altitude, à vérifier sur les résidus. Deux intervalles répondent à deux sens de « espérer » :

- L'intervalle de confiance de l'espérance E(R | x₀) : le rendement moyen d'un verger de ce profil.
- L'intervalle de prédiction : le rendement d'un arbre pris au hasard, plus large car il ajoute la dispersion σ d'un arbre à l'autre. Le sujet dit « par arbre » : on rapporte les deux et on les distingue.

**Formules.** Avec h₀ = x₀ᵀ(XᵀX)⁻¹x₀ :

```latex
\hat R_0=x_0^{\top}\hat\beta \qquad IC:\ \hat R_0\pm t_{0{,}975;\,n-p}\,\hat\sigma\sqrt{h_0} \qquad IP:\ \hat R_0\pm t_{0{,}975;\,n-p}\,\hat\sigma\sqrt{1+h_0}
```

**Valeurs.**

- Sur les 12 arbres (modèle R \~ A + H + I, 8 degrés de liberté) : R̂₀ = 15,8 kg ; h₀ = 0,17 ; IC de l'espérance \[11,4 ; 20,2\] ; intervalle de prédiction \[4,2 ; 27,4\].
- Avec 90 arbres (p = 7 paramètres, σ = 4,65, levier moyen p/n = 0,078) : intervalle de prédiction d'environ ± 9,6 kg ; intervalle de l'espérance d'environ ± 2,6 kg pour un profil moyen, plus large pour un profil en bordure du domaine. Ces deux demi-largeurs sont des ordres de grandeur.
- Irrigation, sur les 12 arbres : coefficient + 11,2 kg, erreur standard 4,6, IC à 95 % \[0,5 ; 21,8\]. Les 4 arbres irrigués reçoivent tous du minéral.

**Conclusion.** Le rendement attendu se prédit avec les arbres de la commande 2, sans achat supplémentaire. L'intervalle de prédiction reste large (environ ± 9,6 kg), car sa demi-largeur est bornée par σ et ne rétrécit presque pas quand n augmente. Pour l'irrigation, les données permettent de chiffrer l'écart de rendement ajusté entre arbres irrigués et non irrigués. Elles ne permettent pas d'affirmer que l'installer produira ce gain : l'irrigation n'est pas attribuée au hasard, donc un facteur non mesuré (sol, soins du producteur) peut expliquer l'écart. Cette réponse est celle que le sujet attend (« ce que vos données permettent, ou non, d'affirmer »).

## Des formules au budget : plan de commandes (variante A)

Les effectifs calculés plus haut se regroupent en 3 commandes, une 4e restant en réserve. M1, M2 et M3 partagent les mêmes arbres aléatoires ; M4 et M5 partagent l'expérience.

| Mission | Effectif issu du calcul | Données achetées | Commande |
| --- | --- | --- | --- |
| M1 | 42 arbres (s = 1,59) | sucre | 1 et 3 |
| M2 | 59 à 281 arbres selon p (5 % à 10 %) | inspection | 1 et 3 |
| M3 | 64 par variété pour 0,8 °Brix ; 50 par variété détectent 0,9 | sucre | 1 et 3 |
| M4 | 30 par engrais pour 4 kg | expérience avec rendement | 2 |
| M5 | aucun effectif propre, réutilise M4 | rendements et fiches de la commande 2 | 2 |

| N° | Type | Contenu | Calcul du coût | Solde après |
| --- | --- | --- | --- | --- |
| 1 | observation | 60 arbres au hasard, laboratoire + inspection | 20 + 60 × (1 + 4 + 1) = 380 DL | 1 020 DL |
| 2 | expérience | 90 arbres, 30 par engrais, sans ciblage | 20 + 90 × 7 = 650 DL | 370 DL |
| 3 | observation | 40 arbres au hasard, laboratoire + inspection (taille ajustée après la commande 1) | 20 + 40 × 6 = 260 DL | 110 DL |
| 4 | réserve | au plus 90 DL de mesures (20 DL de frais), à décider après la commande 3 | 20 + mesures | 0 à 110 DL |

Total des arbres observés au hasard : 60 + 40 = 100, soit environ 50 par variété.

**Pourquoi cet ordre.** La commande 1 est la moins chère et sert trois missions. Elle mesure l'écart-type du sucre et la fréquence de tavelure, que les 12 arbres d'appel donnent avec trop peu de précision (l'écart-type réel du sucre peut valoir de 1,13 à 2,71 selon l'IC à 95 %). Elle teste aussi le format du fichier et le script R avant de dépenser 650 DL. La commande 2 est dimensionnée par le budget : 30 par engrais détecte 4 kg (18 % du rendement moyen), et 40 par engrais (860 DL) ne laisserait que 20 DL de réserve avec une commande 3 réduite à 20 arbres (variante B).

**Règles de décision après la commande 1 (n = 60).**

- **M1 :** si l'écart-type observé s est au plus 1,94, la marge 2,001 × s / √60 est au plus 0,5 et M1 est résolue. Au-dessus, la commande 3 grossit pour M1.
- **M2 :** le test sur 100 arbres rejette H0 si au plus 8 arbres sont atteints. Si les 60 premiers arbres en contiennent déjà 9 ou plus, le seuil est inatteignable : on arrête d'investir sur M2 et on rédige « les données ne permettent pas de conclure » avec la puissance et le coût de 582 DL pour p = 10 %. Jusqu'à 8 arbres atteints, on poursuit.
- **M3 :** on recalcule l'effectif par variété avec l'écart et l'écart-type observés, puis on fixe la taille de la commande 3 dans la limite du solde. Si la répartition Metz/Nancy est très déséquilibrée, on cible la variété la moins représentée (+ 2 DL par arbre).
- **M4 :** après la commande 2, on compare l'écart-type résiduel obtenu à celui supposé (4,65). Si c'est plus, le bilan critique chiffre l'effectif qu'il aurait fallu.

## Plans d'investissement comparés

Cinq plans respectent les 1 400 DL et les 4 commandes. Ils diffèrent par l'endroit où ils placent le risque : sur M4 (la mission la mieux notée), sur M1 à M3, ou sur la décision elle-même (attendre de mesurer avant de dépenser). Tous les chiffres supposent un écart-type de sucre de 1,59 ou 2,0, un écart-type résiduel de rendement de 4,65 ou 6, une puissance de 80 % et un risque de 5 % (hypothèses à valider).

**Prix marginal d'un arbre selon la mission.** Ce tableau explique tous les arbitrages.

| Mission servie | Achat | Prix par arbre |
| --- | --- | --- |
| M1 et M3 | observation avec laboratoire | 5 DL (fiche 1 + laboratoire 4) |
| M2 | observation avec inspection seule | 2 DL (fiche 1 + inspection 1) |
| M1, M2, M3 sur le même arbre | laboratoire + inspection | 6 DL |
| M4, puis M5 | expérience | 7 DL, rendement et fiche inclus |
| toute commande | frais de dossier | 20 DL |

Un arbre qui sert plusieurs missions coûte donc 6 DL au lieu de 5 + 2 + 7. M2 est la mission la moins chère à renforcer : 2 DL par arbre, contre 5 pour M3.

**Comparaison des cinq plans**

| Plan | Commandes | Dépense / réserve | Arbres aléatoires | Expérience par engrais | M1 marge (s = 1,59 ; 2) | M2 puissance (p = 5 ; 7 ; 8 ; 10 %) | M3 écart détectable | M4 écart détectable (σ = 4,65 ; 6) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| A équilibré | 3 (+ 1 en réserve) | 1 290 / 110 DL | 100 | 30 | 0,32 ; 0,40 | 94 ; 73 ; 59 ; 32 % | 0,91 | 4,0 ; 5,2 kg |
| B priorité M4 | 3 | 1 380 / 20 DL | 80 | 40 | 0,35 ; 0,45 | 89 ; 67 ; 54 ; 30 % | 1,02 | 3,4 ; 4,4 kg |
| C priorité M1 à M3 | 3 | 1 380 / 20 DL | 150 | 20 | 0,26 ; 0,32 | 100 ; 94 ; 85 ; 57 % | 0,74 | 5,0 ; 6,4 kg |
| D progressif, début | 2 | 865 / 535 DL | 50 | 25 | 0,45 ; 0,57 | 76 ; 53 ; 43 ; 25 % | 1,30 | 4,4 ; 5,7 kg |
| D, branche M4 | 4 | 1 370 / 30 DL | 75 | 40 | 0,37 ; 0,46 | 83 ; 57 ; 44 ; 23 % | 1,06 | 3,4 ; 4,4 kg |
| D, branche M2 et M3 | 4 | 1 310 / 90 DL | 100 | 30 | 0,32 ; 0,40 | 94 ; 73 ; 59 ; 32 % | 0,91 | 4,0 ; 5,2 kg |
| E réutilisation (conditionnel) | 2 (+ 1 en réserve) | 1 228 / 172 DL | 99 | 33 | 0,32 ; 0,40 | 94 ; 74 ; 60 ; 33 % | 0,92 | 3,8 ; 4,9 kg |

Le sucre se mesure en °Brix, le rendement en kg par arbre. L'écart détectable de M3 suppose σ = 1,6 et un nombre d'arbres égal par variété.

### Plan A : équilibré (recommandé par défaut)

**Principe.** Un échantillon aléatoire de 100 arbres pour M1 à M3, une expérience de 90 arbres pour M4 et M5, une réserve pour corriger.

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 1 | 60 arbres aléatoires, laboratoire + inspection | 20 + 60 × 6 = 380 DL | 1 020 DL |
| 2 | expérience, 90 arbres (30 par engrais) | 20 + 90 × 7 = 650 DL | 370 DL |
| 3 | 40 arbres aléatoires, laboratoire + inspection | 20 + 40 × 6 = 260 DL | 110 DL |
| 4 | si M2 reste indécise : 45 arbres, inspection seule | 20 + 45 × 2 = 110 DL | 0 DL |

**Argument.** Chaque mission est couverte à un niveau défendable : M1 atteinte dès 42 arbres, M4 détecte 4 kg (18 % du rendement moyen). La commande 4 sert à la mission la moins chère à renforcer : 45 arbres d'inspection font passer M2 à 145 arbres (rejet si au plus 14 atteints) et la puissance à 99 %, 92 %, 82 %, 51 % pour p = 5, 7, 8, 10 %.

**Risque.** M3 n'atteint que 0,9 °Brix. Si l'écart-type résiduel de M4 vaut 6 au lieu de 4,65, M4 ne détecte plus que 5,2 kg.

### Plan B : priorité à M4

**Principe.** M4 vaut 4 points, plus que toute autre mission. On l'achète au maximum.

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 1 | 60 arbres aléatoires, laboratoire + inspection | 380 DL | 1 020 DL |
| 2 | expérience, 120 arbres (40 par engrais) | 20 + 120 × 7 = 860 DL | 160 DL |
| 3 | 20 arbres aléatoires, laboratoire + inspection | 20 + 20 × 6 = 140 DL | 20 DL |

**Argument.** M4 détecte 3,4 kg (15 % du rendement moyen) si σ = 4,65, ou 4,4 kg si σ = 6. Le gain par rapport à A est de 0,6 kg pour 210 DL.

**Risque.** Il ne reste que 20 DL : aucune correction après la commande 3. M3 tombe à 1,02 °Brix, M2 perd 5 à 6 points de puissance. Le coût de chaque kilogramme de sensibilité gagné est élevé.

### Plan C : priorité à M1, M2 et M3

**Principe.** M1, M2 et M3 totalisent 6,5 points. On construit un grand échantillon aléatoire et une expérience réduite.

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 1 | 100 arbres aléatoires, laboratoire + inspection | 20 + 100 × 6 = 620 DL | 780 DL |
| 2 | expérience, 60 arbres (20 par engrais) | 20 + 60 × 7 = 440 DL | 340 DL |
| 3 | 50 arbres aléatoires, laboratoire + inspection | 20 + 50 × 6 = 320 DL | 20 DL |

**Argument.** M2 atteint 85 % de puissance pour p = 8 % et M3 détecte 0,74 °Brix.

**Risque.** M4 ne détecte que 5,0 kg (22 % du rendement moyen) si σ = 4,65 et 6,4 kg si σ = 6. La conclusion probable de M4 est « aucune différence détectable », sur la mission la mieux notée. M1 est déjà résolue avec 42 arbres : 100 arbres de plus servent surtout M2 et M3, alors que M2 se renforce à 2 DL par arbre (inspection seule). Ce plan n'est pas recommandé.

### Plan D : progressif, décision après mesure

**Principe.** L'écart-type du sucre et celui du rendement viennent de 12 arbres : ils peuvent être très faux (IC de l'écart-type du sucre : 1,13 à 2,71). On engage 865 DL, on garde 535 DL, et on les affecte à la mission qui en a besoin d'après les données.

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 1 | 50 arbres aléatoires, laboratoire + inspection | 20 + 50 × 6 = 320 DL | 1 080 DL |
| 2 | expérience, 75 arbres (25 par engrais) | 20 + 75 × 7 = 545 DL | 535 DL |

Branche M4, si le sucre et la tavelure sont résolus par 50 arbres ou si M4 a le plus de retard :

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 3 | expérience, 45 arbres de plus (15 par engrais) | 20 + 45 × 7 = 335 DL | 200 DL |
| 4 | 25 arbres aléatoires, laboratoire + inspection | 20 + 25 × 6 = 170 DL | 30 DL |

Branche M2 et M3, si le sucre est dispersé ou si l'écart entre variétés est incertain :

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 3 | 50 arbres aléatoires, laboratoire + inspection | 20 + 50 × 6 = 320 DL | 215 DL |
| 4 | expérience, 15 arbres de plus (5 par engrais) | 20 + 15 × 7 = 125 DL | 90 DL |

**Argument.** La dépense suit l'écart-type mesuré, pas l'écart-type supposé. Si le sucre est peu dispersé (s ≤ 1,76, marge ≤ 0,5 avec 50 arbres), M1 est résolue dès la commande 1 et l'argent va à M4.

**Risque.** 4 commandes au lieu de 3, soit 20 DL de frais en plus, et un calendrier tendu : les commandes 3 et 4 doivent partir avant le 05/01/2027 à midi. Une expérience en deux commandes oblige à analyser les arbres avec un facteur « commande » (inféré, à confirmer avec l'enseignant). Le début de ce plan est moins puissant que A sur chaque mission.

### Plan E : réutilisation maximale (conditionnel)

**Principe.** Acheter l'expérience d'abord, puis commander un complément de laboratoire et d'inspection sur ces mêmes arbres : les 99 arbres servent M1 à M5.

| N° | Contenu | Calcul | Solde |
| --- | --- | --- | --- |
| 1 | expérience, 99 arbres (33 par engrais) | 20 + 99 × 7 = 713 DL | 687 DL |
| 2 | complément, laboratoire + inspection sur les 99 arbres | 20 + 99 × 5 = 515 DL | 172 DL |
| 3 | 76 arbres aléatoires, inspection seule | 20 + 76 × 2 = 172 DL | 0 DL |

**Argument.** Le complément ne paie pas la fiche : 5 DL par arbre contre 6 pour un arbre neuf. Avec 175 arbres inspectés pour M2, la puissance atteint 100 %, 96 %, 89 %, 61 % pour p = 5, 7, 8, 10 %. M4 détecte 3,8 kg.

**Conditions.** Ce plan exige deux réponses positives de l'enseignant : un complément est possible sur les arbres d'une expérience, et ces arbres sont tirés au hasard dans le registre. Il reste un risque de biais : l'engrais attribué peut modifier le sucre et la tavelure, et les trois engrais y sont à parts égales alors que le registre a ses propres parts. M3 reste fiable (l'engrais est indépendant de la variété), M1 et M2 pourraient être biaisées.

### Plans écartés

- **M4 par observation.** Mesurer le rendement sur des arbres aléatoires coûte 1 + 3 = 4 DL par arbre, moins que l'expérience. Le résultat mélangerait l'engrais et l'âge (28,8, 23,5 et 15,3 ans en moyenne selon l'engrais dans l'échantillon d'appel) : la question exige l'effet de l'engrais seul.
- **Ciblage généralisé (+ 2 DL par arbre).** Pour M1 et M2 il rend l'échantillon non représentatif de toute la Lorraine. Pour M4, il ne rembourse son surcoût (9 DL contre 7) que s'il réduit l'écart-type de plus de 12 % après l'ajustement sur la fiche : gain non démontrable avant la première livraison.
- **Tout acheter en une commande.** Elle économise des frais de dossier mais supprime toute correction après mesure.

### Recommandation

1. **Plan A par défaut.** Il couvre les cinq missions à un niveau défendable, garde 110 DL pour la mission la moins chère à renforcer (M2) et n'exige aucune réponse de l'enseignant.
2. **Plan E si l'enseignant répond oui aux deux questions** de la section suivante : même couverture que A sur M1 et M3, plus de puissance sur M2 et M4, pour 62 DL de moins (1 228 DL contre 1 290 DL).
3. **Plan D si le groupe doute des écarts-types estimés** : il paie 20 DL de frais en plus pour s'adapter aux mesures.
4. **Plan B si le groupe veut maximiser M4** et accepte de perdre la réserve.
5. **Plan C écarté** : il sacrifie M4 pour des gains que M2 obtient moins cher par l'inspection seule.

**Décisions à prendre pendant la réunion**

- [ ] Choisir un plan parmi A à E (A par défaut).
- [ ] Valider la puissance de 80 % et l'effet minimal d'intérêt de 4 kg pour M4 (18 % du rendement moyen).
- [ ] Choisir pour M3 un test bilatéral (proposé) ou unilatéral.
- [ ] Choisir pour M5 l'intervalle de l'espérance, l'intervalle de prédiction, ou les deux (proposé).
- [ ] Valider l'absence de ciblage dans les commandes 1 à 3.
- [ ] Fixer la date d'envoi de la commande 1 (proposition : lundi 07/12/2026).
- [ ] Choisir la répartition des missions (section suivante).

**Questions à poser à l'enseignant (le sujet ne répond pas)**

- Peut-on commander un complément (laboratoire, inspection) sur les arbres d'une expérience ? Si oui, ils serviraient aussi à M1, M2 et M3.
- Le délai de livraison d'une expérience est-il de 2 jours ouvrés comme les autres commandes ?
- Les arbres d'une expérience sont-ils tirés au hasard dans tout le registre, avec un engrais réattribué ? Cela décide s'ils représentent la population pour M1 à M3.
- Pour M2 (une proportion contre un seuil), le sujet cite `power.prop.test`, qui compare deux proportions. Le test binomial exact est-il accepté pour le calcul d'effectif ?

## Répartition du travail et calendrier

**Répartition proposée.** Chaque personne prend les missions d'un même jeu de données, ce qui permet de travailler en parallèle pendant les livraisons.

| Qui | Missions et tâches | Jeu de données |
| --- | --- | --- |
| Nathan | M1, M2, M3 ; journal des commandes ; commandes 1 et 3 | observations aléatoires |
| Romain | M4, M5 ; structure du script R ; commande 2 | expérience |
| Les deux | calculs d'effectifs du plan d'acquisition (relecture croisée), bilan critique, préparation de la soutenance | tous |

La soutenance module toutes les notes et chacun doit pouvoir expliquer l'ensemble : prévoir une relecture croisée de chaque mission avant le 06/01/2027.

**Calendrier proposé** (livraison sous 2 jours ouvrés, hypothèse à confirmer pour l'expérience)

1. Samedi 05/12/2026 : réunion de cadrage, décisions de la section précédente.
2. Dimanche 06/12 : rédiger le plan d'acquisition (calculs d'effectifs en R), exigé avant la première commande.
3. Lundi 07/12 : envoi de la commande 1, livraison au plus tard mercredi 09/12.
4. Jeudi 10/12 : analyse de la commande 1, envoi de la commande 2, livraison au plus tard lundi 14/12.
5. Mardi 15/12 : envoi de la commande 3 dimensionnée sur la commande 1, livraison au plus tard jeudi 17/12.
6. Du 18/12 au 04/01 : analyses des cinq missions, éventuelle commande 4 (au plus tard mardi 05/01/2027 à midi).
7. Du 05/01 au 07/01 : rapport (5 pages), script R, relecture. Rendu jeudi 07/01/2027 à 23h59 sur arche.

## Hypothèses, limites et commandes R

**Connu (lu dans le sujet ou calculé sur les 12 arbres).** Prix, règles de commande, dates, mesures de l'échantillon d'appel, tous les effectifs et puissances ci-dessus (calculés en Python avec scipy).

**Inféré.**

- L'écart-type résiduel de 4,65 kg vient d'une régression sur 12 arbres et 8 degrés de liberté : il peut être 30 % plus bas ou beaucoup plus haut. Les effectifs de M4 et M5 en dépendent.
- La part de Metz et de Nancy dans le registre est inconnue (6 et 6 dans l'échantillon d'appel).
- Les puissances de M2 et M3 dépendent de valeurs supposées (p réel de 5 à 10 %, écart de 0,8 à 1 °Brix) que le plan ne contrôle pas.

**Supposé.** Une expérience se livre en 2 jours ouvrés, et ses arbres tirés sans ciblage servent de population pour M5. Les trois questions à l'enseignant vérifient ces points.

**Commandes R pour le rapport.** Elles n'ont pas été exécutées ici (R absent de l'environnement de calcul) : à tester avant usage.

```r
# M1 : plus petit n tel que la marge de l'IC de Student soit <= 0,5
s <- 1.59; n <- 2:300
n[which(qt(0.975, n - 1) * s / sqrt(n) <= 0.5)[1]]

# M2 : test binomial exact, H0 : p >= 0,15 contre p < 0,15 (x tavelés sur n)
binom.test(x, n, p = 0.15, alternative = "less")
# seuil de rejet et puissance pour p reel = 0,05
c <- qbinom(0.05, n, 0.15) - 1   # à vérifier : plus grand c avec pbinom(c, n, 0.15) <= 0.05
pbinom(c, n, 0.05)

# M3 : effectif par variété pour détecter 0,8 °Brix
power.t.test(delta = 0.8, sd = 1.6, sig.level = 0.05, power = 0.8)

# M4 : effectif par engrais, risque corrigé pour 3 comparaisons
power.t.test(delta = 4, sd = 4.65, sig.level = 0.05 / 3, power = 0.8)

# M4 et M5 : modèle
m <- lm(rendement ~ engrais + age + altitude + irrigation + exposition, data = d)
x0 <- data.frame(engrais = "aucun", age = 15, altitude = 400, irrigation = "non", exposition = "sud")
predict(m, x0, interval = "confidence")   # IC de l'espérance (M5)
predict(m, x0, interval = "prediction")   # intervalle de prédiction (M5)
```

Note : `power.prop.test` compare deux proportions. Pour M2 (une proportion contre le seuil 15 %), le test binomial exact ci-dessus convient mieux ; le sujet cite `power.prop.test` comme outil possible, à confirmer avec l'enseignant.

**Source.** Sujet « Les belles mirabelles », E. Kerrien, 2026-2027 (fichier PDF fourni).
