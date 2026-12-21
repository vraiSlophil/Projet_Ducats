# Journal des commandes

| n° | Date envoi | Type | Arbres | Mesures | Ciblage | Coût (DL) | Solde (DL) | Missions | Fichier livré |
|----|-----------|------|--------|---------|---------|-----------|------------|----------|---------------|
| 1 | 21/12/2026 | observation | 60 | laboratoire, inspection | aucun | 380 | 1 020 | M1, M2, M3 | `commande_32310008-32622155_1.csv` (21/12) |
| 2 | 21/12/2026 | expérience | 90 (30/30/30) | rendement (inclus) | aucun | 650 | 370 | M4, M5 | `commande_32310008-32622155_2.csv` (21/12) |
| 3 | prévue le 22/12/2026 | observation | 40 | laboratoire, inspection | aucun | 260 | 110 | M2, M3 | |

## Commande 1
- **Contenu** : 60 arbres tirés au hasard, analyse en laboratoire + inspection.
- **Coût** : 20 + 60 × (1 + 4 + 1) = 380 DL, solde 1 020 DL.
- **Justification** : échantillon représentatif de la Lorraine pour M1, M2 et M3. 60 arbres suffisent pour M1 si s ≤ 1,94 ; complété par la commande 3.
- **Livraison** : reçue le 21/12/2026 (`commande_32310008-32622155_1.csv`) : 60 arbres, identifiants uniques, aucune valeur manquante, colonnes conformes à l'échantillon d'appel.
- **Changement de plan** : premier envoi. Le plan initial (5/12) prévoyait une expérience ciblée ; abandonnée car l'ajustement sur la fiche réduit autant la variance (4,65 contre 4,86 kg) sans surcoût, et le ciblage « non irrigué » empêchait M5 (PR #21).

## Commande 2
- **Contenu** : expérience, 90 arbres, 30 par engrais, sans ciblage.
- **Coût** : 20 + 90 × 7 = 650 DL, solde 370 DL.
- **Justification** : M4 exige l'attribution au hasard de l'engrais (confusion avec l'âge et l'irrigation dans l'échantillon d'appel). 30 par engrais détectent 4 kg (80 %, Bonferroni, σ ajusté = 4,65 kg). Les mêmes arbres servent à M5.
- **Envoyée en même temps que la commande 1** : elle ne dépend pas de ses résultats.
- **Livraison** : reçue le 21/12/2026 (`commande_32310008-32622155_2.csv`) : 90 arbres, 30 par engrais, identifiants uniques, aucune valeur manquante. 27 arbres irrigués (environ 30 attendus), donc l'association irrigation/rendement sera chiffrable pour M5. Seuls 5 arbres sont proches du profil de M5 (12 à 18 ans, 350 à 450 m) : altitudes plutôt basses (moyenne 311 m), à signaler dans le rapport.

## Analyse de la livraison 1 et décision pour la commande 3 (#8)
Seules les quantités utilisées par les règles du plan ont été calculées. **Aucun test de M2 ni de M3** n'a été fait à ce stade : chaque test est fait une seule fois, sur tous les arbres.
- **Tavelure** : 4 arbres atteints sur 60, donc au plus 8 : plan inchangé (la commande 4 reste prévue pour M2).
- **Écart-type du sucre** : 1,46 °Brix, sous le seuil de 1,94 : M1 est déjà atteinte avec 60 arbres (marge 0,38 °Brix).
- **Variétés** : 25 Metz, 35 Nancy. Cibler Metz dans la commande 3 a été écarté : le ciblage coûte 2 DL de plus par arbre et, au même budget, 40 arbres au hasard donnent une répartition (environ 42 Metz et 58 Nancy) plus favorable au test de M3.

## Commande 3
- **Contenu** : 40 arbres tirés au hasard, analyse en laboratoire + inspection.
- **Coût** : 20 + 40 × (1 + 4 + 1) = 260 DL, solde 110 DL.
- **Justification** : M2 et M3. Porte l'échantillon aléatoire à 100 arbres (environ 40 Metz et 60 Nancy). M1 étant déjà atteinte, ces arbres servent surtout à la puissance de M2 et de M3.
- **Changement de plan** : aucun, d'après l'analyse de la livraison 1 ci-dessus.
- **Envoi** : prévu le 22/12/2026, après validation par Nathan.
