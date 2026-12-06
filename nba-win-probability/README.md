# Probabilité de victoire en NBA

Reconstruction d'un modèle de probabilité de victoire à partir du play-by-play
ESPN publié par `hoopR`. L'objectif est de mesurer, dans le dernier quart-temps,
à quel point l'issue d'un match est déjà prévisible.

## Reproduire

Installer R, puis les packages `hoopR`, `data.table` et `ggplot2`. Depuis ce
dossier :

```sh
Rscript tests/test_nba.R
Rscript fetch_pbp.R
Rscript analyse_nba.R
```

Le téléchargement porte sur les saisons 2002 à 2025, saison régulière et
playoffs. La saison 2025-2026 en cours est exclue. Les données sont téléchargées
et réduites saison par saison ; seuls les événements du quatrième quart-temps,
le dernier état avant ce quart-temps et le score final sont conservés. Les
fichiers sont stockés localement dans `data/raw/` et ne sont pas versionnés.
Le script d'analyse traite chaque saison séparément, puis produit les états de
match, les métriques et les graphiques dans `graphs/`.
Le fichier `etats-quatrieme-quart.csv`, volumineux et dérivé des données
brutes, reste local et n'est pas versionné.
La carte de probabilités utilise des tranches orange et bleues, plutôt que
rouges et vertes, pour faciliter la lecture en cas de daltonisme. Des courbes
de niveau indiquent les seuils 5 %, 25 %, 50 %, 75 % et 95 %, et les valeurs
à 4 et 1 minute sont inscrites directement. Les probabilités inférieures à 1 %
et supérieures à 99 % sont respectivement notées « <1 % » et « >99 % ».

## Données et définition des états

La source est le play-by-play ESPN nettoyé par
[`hoopR`](https://hoopr.sportsdataverse.org/reference/load_nba_pbp.html), qui
publie les événements par match depuis 2002. Les scores par événement sont
reconstruits à partir des actions de score lorsque cette reconstruction rejoint
le score final officiel. Le temps est calculé à partir de l'horloge affichée
dans chaque quart-temps, et non du compteur absolu ESPN qui présente des sauts
à certaines transitions historiques.

Pour limiter la dépendance entre les états successifs d'un même match, le
script prend un état toutes les quinze secondes, puis toutes les cinq secondes
dans la dernière minute du quatrième quart-temps. Chaque match fournit ainsi
57 états. Le résultat à prédire est le vainqueur final, y compris après
prolongation. Les matchs avec un score final absent, une égalité non résolue,
ou une horloge insuffisante sont exclus et consignés dans
`graphs/matchs-exclus.csv` ; le nombre retenu et exclu par saison est enregistré
dans `graphs/couverture-saisons.csv`.

Deux modèles sont comparés :

1. **Score et temps** : spline naturelle de l'écart de points à domicile et du
   temps restant, avec leur interaction.
2. **Score, temps et spread pré-match** : même base, enrichie du spread ESPN
   (positif lorsque l'équipe à domicile est favorite) et de son interaction
   avec le temps restant.

Le spread pré-match aide à tenir compte du niveau initial des équipes. Le
second modèle est évalué uniquement sur les matchs où ce spread est disponible ; le
premier est également évalué sur exactement ce sous-échantillon pour permettre
une comparaison équitable. La possession n'est pas incluse dans cette première
version : elle n'est pas fournie comme état explicite dans le fichier de
play-by-play extrait. Elle ne sera ajoutée que si une source et une règle de
reconstitution vérifiables sont établies.

L'entraînement utilise les saisons jusqu'à 2022 inclus ; les saisons 2023 à
2025 sont réservées au test chronologique. Les scores de Brier et la
log-vraisemblance sont calculés par match, puis moyennés entre matchs. Les
intervalles décrivent la variation entre matchs, pas une indépendance des états
successifs d'un même match.

Sur le test chronologique 2023–2025, le modèle score-temps obtient un score de
Brier de **0,0841** (IC 95 % entre **0,0795 et 0,0886**) et une log-loss de
**0,2626** (IC 95 % entre **0,2493 et 0,2759**) sur **3 942 matchs**. Ajouter le
spread n'améliore pas ces scores dans cette évaluation : Brier **0,0842**,
log-loss **0,2628**. Les intervalles se chevauchent ; on ne conclut donc pas que
cette petite différence est significative. L'analyse couvre **29 679 matchs** et
**1 691 703 états** ; **106 matchs** sont exclus pour une égalité finale, une
horloge du quatrième quart-temps incomplète, un score du troisième quart absent
ou l'absence d'événements du quatrième quart-temps.

## Travaux antérieurs

- [Inpredictable](https://www.inpredictable.com/2015/02/updated-nba-win-probability-calculator.html)
  modélise le temps, l'écart au score, la possession et la cote pré-match,
  avec une régression logistique localement pondérée et une évaluation hors
  échantillon par log-vraisemblance.
- [FiveThirtyEight](https://github.com/fivethirtyeight/data/tree/master/nba-winprobs)
  a publié des probabilités par minute pour la saison 2014-2015.

Cette analyse ne prétend donc pas inventer la probabilité de victoire en direct.
Elle propose une extraction reproductible, une validation chronologique récente
et une réponse lisible à la question du moment où un match devient très
improbable à renverser.
