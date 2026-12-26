# Sujet 6 : Analyseur de factures d'électricité — Rapport

**INF24031, programmation fonctionnelle (Scala 3.10.1)** — Cheikh Ahmadou Bamba Mbow (Lecture),
Mamadou Bathily (Facturation, bords impurs), Oulimata Badji (Analyse).

## 1. Problème

Un abonné conteste sa facture d'août. À partir des relevés bruts du compteur
(`releves-electricite.csv`, 3 abonnés, 12 mois), le programme recalcule chaque
facture mensuelle selon le barème par tranches, produit un récapitulatif annuel
par abonné et signale les mois anormaux. Contraintes : ne jamais planter sur une
ligne mal formée, dire quelle ligne a été rejetée et pourquoi, et traiter un
index remis à zéro, signe d'un compteur remplacé.

## 2. Conception

La question centrale du sujet — *comment représenter une ligne qui n'a pas pu
être lue ?* — est tranchée par `Either[Rejet, Releve]` : une ligne valide est un
`Right(Releve(...))`, une ligne illisible un `Left(Rejet(numeroLigne, contenu,
motif))`, où le motif est une enum typée de 9 cas. Ni exception, ni `null` :
l'erreur est une valeur ordinaire, affichable et testable.

Le programme est découpé en fonctions pures, effets repoussés aux bords :
`Lecture` valide, `Facturation` calcule, `Analyse` récapitule et détecte,
`produireRapport` assemble sans lire ni afficher ; seul `Entrees.scala` touche
au fichier et à la console. Aucun `var`, `while`, `return`, `.get` ni
collection mutable.

Deux décisions portent le reste. D'abord, les anomalies sont détectées sur tous
les relevés valides **avant** le retrait des doublons : sinon le compteur
remplacé d'Aminata SARR (août, ligne 44, index 0) disparaîtrait avec le doublon
écarté, et la contestation resterait sans explication. Ensuite, les montants
sont des FCFA entiers : tranches à partir de 0 / 50 / 150 kWh à 90 / 110 /
135 FCFA le kWh, redevance fixe 1 000 FCFA, TVA 18 %, troncature à l'entier —
43 kWh donnent 5 746 FCFA, comme au TP de la séance 1, sans aucun `Double`.

La détection des consommations anormales compare chaque mois à la médiane de
l'abonné (facteur 2) plutôt qu'à la moyenne, que le mois anormal tirerait vers
le haut. Chaque anomalie porte une explication chiffrée, par exemple
« 117 kWh = 2,57 × la médiane 45,5 ».

## 3. Résultats sur le fichier fourni

37 relevés valides, 7 lignes rejetées (une par motif), 36 factures après retrait
du doublon. Chaque abonné a ses 12 mois.

| Abonné | Consommation annuelle | Montant annuel |
|---|---|---|
| Fatou NDIAYE | 622 kWh | 81 958 FCFA |
| Ousmane FALL | 1 630 kWh | 216 347 FCFA |
| Aminata SARR | 2 864 kWh | 403 128 FCFA |

Cinq anomalies, toutes en août : les trois consommations d'août sont
anormalement élevées (2,57 ×, 2,49 × et 2,56 × la médiane), et Aminata SARR
cumule le compteur remplacé et le doublon écarté, tous deux ligne 44.
Réponse à la contestation : la facture d'août d'Aminata (546 kWh, 82 552 FCFA)
est calculée sur le relevé de la ligne 38 ; la ligne 44 (index 0, 205 kWh) est
le nouveau compteur, écartée comme doublon mais signalée. L'écart vient donc
d'une consommation réellement anormale le mois du remplacement, pas d'une
erreur de barème.

## 4. Tests

Chaque fonction publique a au moins trois tests, dont un cas limite : champ vide
final, 29 février bissextile ou non, un cas par motif de rejet, valeurs de
contrôle du barème (43 → 5 746 ; 200 → 27 435), et le test d'intégration
exigeant les deux anomalies d'août d'Aminata, ligne 44.

## 5. Limites

Le filtrage par année écarte en silence un relevé d'une autre année ; le format
exact de l'explication des anomalies reste libre, ce qui rend les tests qui la
comparent fragiles ; et la question de savoir si la consommation d'août
d'Aminata doit être 546 ou 205 kWh reste à trancher avec l'enseignant.
