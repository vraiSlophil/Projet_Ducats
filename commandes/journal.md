# Journal des commandes

| n° | Envoi | Type | Arbres | Mesures | Ciblage | Coût (DL) | Solde (DL) | Missions |
|----|-------|------|--------|---------|---------|-----------|------------|----------|
| 1 | 21/12/2026 | observation | 60 | laboratoire, inspection | aucun | 380 | 1 020 | M1, M2, M3 |
| 2 | 21/12/2026 | expérience | 90 (30 par engrais) | rendement (inclus) | aucun | 650 | 370 | M4, M5 |
| 3 | 23/12/2026 | observation | 40 | laboratoire, inspection | aucun | 260 | 110 | M2, M3 |
| 4 | 30/12/2026 | observation | 45 | inspection | aucun | 110 | 0 | M2 |

Budget entièrement dépensé : 1 400 DL en 4 commandes.

## Commande 1
- **Contenu** : 60 arbres tirés au hasard, analyse en laboratoire + inspection.
- **Coût** : 20 + 60 × (1 + 4 + 1) = 380 DL, solde 1 020 DL.
- **Justification** : échantillon représentatif de la Lorraine pour M1, M2 et M3. 60 arbres suffisent pour M1 si s ≤ 1,94 °Brix ; complété par la commande 3.
- **Changement de plan** : le plan initial prévoyait une expérience ciblée. Abandonnée : l'ajustement sur la fiche réduit autant la variabilité (4,65 contre 4,86 kg) sans surcoût, et le ciblage « non irrigué » empêchait d'étudier l'irrigation dans M5.

## Commande 2
- **Contenu** : expérience, 90 arbres, 30 par engrais, sans ciblage.
- **Coût** : 20 + 90 × 7 = 650 DL, solde 370 DL.
- **Justification** : M4 exige que l'engrais soit attribué au hasard (dans l'échantillon d'appel, il est lié à l'âge et à l'irrigation). 30 arbres par engrais détectent un écart de 4 kg (puissance 80 %, Bonferroni, écart-type ajusté 4,65 kg). Les mêmes arbres servent à M5.
- **Envoi** : en même temps que la commande 1, dont elle ne dépend pas.

## Commande 3
- **Contenu** : 40 arbres tirés au hasard, analyse en laboratoire + inspection.
- **Coût** : 20 + 40 × (1 + 4 + 1) = 260 DL, solde 110 DL.
- **Justification** : M2 et M3. Porte l'échantillon aléatoire à 100 arbres.
- **Changement de plan** : aucun. Après la livraison 1, seules les quantités prévues par les règles du plan ont été calculées, sans aucun test :
    - 4 arbres tavelés sur 60 (au plus 8) : plan inchangé ;
    - écart-type du sucre de 1,46 °Brix : M1 déjà atteinte (marge 0,38 °Brix) ;
    - 25 Metz et 35 Nancy : cibler Metz a été écarté, car 40 arbres au hasard donnent une meilleure répartition pour M3 au même budget.

## Commande 4
- **Contenu** : 45 arbres tirés au hasard, inspection seule.
- **Coût** : 20 + 45 × (1 + 1) = 110 DL, solde 0 DL.
- **Justification** : M2. Porte l'échantillon inspecté à 145 arbres : le test binomial exact rejette H0 si au plus 14 arbres sont tavelés, avec une puissance de 82 % si 8 % des arbres le sont (59 % avec 100 arbres).
- **Changement de plan** : aucun. Après la livraison 3, 7 arbres tavelés sur 100, donc moins de 15 : la règle du plan prévoit la commande 4. Le test de M2 n'a pas été fait à 100 arbres : le plan n'autorise que des arrêts quand une mission ne peut plus conclure, et le test est fait une seule fois, sur les 145 arbres.
