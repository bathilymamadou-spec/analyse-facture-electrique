# Sujet 6 : Analyseur de factures d'électricité

Projet de programmation fonctionnelle **INF24031** (Scala 3.10.1), UAM — Polytech Diamniadio.

Un abonné conteste sa facture d'août. À partir des relevés bruts du compteur
(`releves-electricite.csv` : abonné, date, index, consommation), le programme
recalcule les douze mois de factures selon le barème par tranches, produit un
récapitulatif annuel par abonné et signale les mois anormaux. Il ne plante
jamais sur une ligne mal formée : chaque ligne rejetée est rapportée avec son
numéro et son motif, et un index remis à zéro est détecté comme un compteur
remplacé.

## Trinôme

| Partie | Responsable | Fichier |
|---|---|---|
| (a) Lecture et validation des lignes | Cheikh Ahmadou Bamba Mbow | `src/Lecture.scala` |
| (b) Barème et calcul des factures | Mamadou Bathily | `src/Facturation.scala` |
| (c) Récapitulatif annuel et anomalies | Oulimata Badji | `src/Analyse.scala` |
| Types partagés | à trois | `src/Modeles.scala` |
| Bords impurs (fichier, paramètres, `main`) | Mamadou Bathily | `src/Entrees.scala` |

## Structure

```
src/     Modeles.scala  Lecture.scala  Facturation.scala  Analyse.scala  Entrees.scala
tests/   TestsLecture.scala  Facturation.test.scala  Analyse.test.scala  Entrees.test.scala
```

## Conception

- Une ligne illisible devient une valeur `Left(Rejet(numeroLigne, contenu, motif))`,
  une ligne valide `Right(Releve(...))` — ni exception, ni `null`.
- Les motifs de rejet et les types d'anomalie sont des enums typées.
- `produireRapport` est la fonction pure centrale : elle prend le résultat de
  lecture et les paramètres, et rend le rapport complet, sans lire ni afficher.
- Les anomalies sont détectées sur tous les relevés valides **avant** le retrait
  des doublons, sinon le compteur remplacé disparaîtrait avec le doublon écarté.
- Montants en FCFA entiers. Barème de la séance 1 : tranches à partir de
  0 / 50 / 150 kWh à 90 / 110 / 135 FCFA le kWh, redevance fixe 1 000 FCFA,
  TVA 18 %, troncature à l'entier (43 kWh → 5 746 FCFA).
- Règles du module : aucun `var`, `while`, `return`, `.get`, aucune collection mutable.

## Lancer le programme

Avec [scala-cli](https://scala-cli.virtuslab.org/) :

```bash
scala-cli run src --main-class lancer -- releves-electricite.csv
```

## Lancer les tests

```bash
scala-cli run src tests/TestsLecture.scala --main-class testerLecture
scala-cli test src tests/Facturation.test.scala tests/Entrees.test.scala
```

Les tests Analyse ont un `@main`, mais scala-cli réserve les fichiers
`.test.scala` au mode test : on lance donc une copie renommée.

```bash
cp tests/Analyse.test.scala tests/TestsAnalyse.scala
scala-cli run src tests/TestsAnalyse.scala --main-class testsAnalyse
```

Sur le fichier de données fourni : 37 relevés valides, 7 lignes rejetées,
36 factures après retrait du doublon.

## Jalons

- **J1** — signatures des fonctions publiques et répartition : envoyé le 21 décembre 2026.
- **J2** — code qui compile, fonctions testées : en cours.
- **J3** — programme qui tourne sur un cas complet.
