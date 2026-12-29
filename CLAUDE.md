# Règles du projet

Projet de cours de statistiques en R. Le sujet est dans `docs/Projet_Ducats.pdf` : il fait foi. Le rendu est un rapport PDF de 5 pages au maximum, hors annexes, et un script R commenté qui reproduit tous les résultats.

## Rédaction

### Ton et langue

- Écrire en français, à la première personne du pluriel : c'est le groupe qui parle.
- Faire des phrases courtes, avec des mots simples. Expliquer un terme technique à sa première utilisation.
- Conclure dans le langage du problème : kg par arbre, °Brix, engrais recommandé. Un résultat de test seul n'est pas une conclusion.
- Ne pas citer les numéros de cours (CM2, CM5…) dans les rapports. Ils restent utiles dans les commentaires des scripts.
- Rester sur l'essentiel : retirer une explication qui n'aide ni à comprendre le résultat ni à justifier un choix.

### Structure d'une mission

1. **Réponse** en tête, en gras, avec la valeur et son intervalle.
2. Problème posé et choix de la méthode.
3. Résultats du test, puis taille d'effet.
4. Conditions d'application, vérifiées sur les résidus du modèle.
5. Conclusion et limites. Une limite dit ce que l'étude ne permet pas d'affirmer : un point fort ou un résultat n'y a pas sa place.

- Les transitions posent la question que le lecteur se pose à ce moment-là (« Pourquoi ne pas ajouter l'âge à l'ANOVA ? »), et la section y répond.
- Justifier chaque variable ajoutée à un modèle **avant** de montrer les résultats.
- Indiquer en tête le script qui produit les calculs et les figures.

### Méthode

- L'analyse principale utilise les outils du cours. Un outil hors cours vient en complément, et le texte justifie pourquoi on sort du cours.
- La méthode se choisit avant de voir les résultats. Une variable ajoutée après coup sert seulement à vérifier que la conclusion tient, et le texte le dit.
- Ne rien inventer. Si les données ne permettent pas de conclure, l'écrire et expliquer pourquoi.

### Résultats

- Donner l'estimation, l'intervalle de confiance, la p-value et la taille d'effet.
- Un test non significatif s'écrit « différence non démontrée », jamais « aucune différence ».
- Distinguer un **effet** (engrais, attribué au hasard) d'un **lien** (irrigation, âge, altitude : seulement observés).
- Distinguer l'intervalle de confiance d'une moyenne et l'intervalle de prédiction d'un arbre.
- Écrire les nombres à la française : virgule décimale, `[2,1 ; 7,5]`, `p < 0,001`. Toujours indiquer l'unité.
- Les chiffres du texte sont ceux affichés par le script, avec un arrondi cohérent.

### Tableaux

- Chaque case contient sa valeur : pas de « voir ci-dessous ».
- Une variable à plusieurs catégories donne un écart par catégorie, avec la référence : « organique +4,8 kg, minéral +1,5 kg (par rapport à aucun) ».
- Dans le rapport de 5 pages, ne pas répéter les mêmes chiffres dans un tableau et une figure : garder l'un, mettre l'autre en annexe.

## Graphiques

### Placement

- Une figure se place juste après le paragraphe qui la commente, jamais regroupée avec d'autres en fin de document.
- Si le texte décrit un graphique (forme d'un QQ-plot, par exemple), ce graphique est affiché.
- La légende dit ce qu'il faut voir et explique les symboles.

### Choix du graphique

- Partir de la donnée à montrer, puis choisir le graphique le plus adapté, même si une autre forme a été demandée : dans ce cas, le signaler et expliquer pourquoi.
- Écarts entre groupes : un point et son intervalle de confiance, à l'horizontale, avec une ligne pointillée à 0.
- Dispersion des arbres : boîte à moustaches.
- Conditions d'application : résidus selon les valeurs ajustées, et QQ-plot.

### Comparer deux modèles

- Quand le texte compare deux modèles, les montrer ensemble.
- Les superposer sur les mêmes axes avec deux couleurs, y compris pour des nuages de points. Ne les séparer que si le résultat est vraiment illisible, et garder alors les mêmes échelles.
- Garder les mêmes couleurs et symboles d'une figure à l'autre : analyse principale (ANOVA, régression simple) en rouge (`firebrick`), cercles vides ; analyse complémentaire (ANCOVA, régression multiple) en bleu (`steelblue`), points pleins.

### Lisibilité

- Deux graphiques côte à côte au maximum. Au-delà, superposer ou faire deux figures.
- La figure doit rester lisible imprimée en noir et blanc : la couleur ne suffit jamais seule. Ajouter un type de trait (`lty`) pour les droites, une forme ou un remplissage (`pch`) pour les points.
- Titre, axes et légende en français, avec les accents et les unités.
- Ouvrir l'image produite et la regarder avant de la considérer comme terminée.

### Production

- Les figures sont produites par les scripts en R de base, avec `png(..., res = 200)`, dans `rapport/figures/`. Nom : `m4_residus.png` (mission, puis contenu).
- Après une modification, relancer le script, puis vérifier que le texte et la légende correspondent toujours à la figure.

## Code R

- Code simple et aéré, commenté en français, lisible par un débutant en R.
- Chaque étape d'analyse se termine par un commentaire `RÉSULTAT`, puis `CONCLUSION`, avec les mêmes chiffres que le rapport.
- `Rscript main.R`, depuis la racine, doit tout reproduire sans erreur. Il régénère aussi `rapport/figures/plan_*.png` : ne pas commiter ces images si le plan n'a pas changé.
