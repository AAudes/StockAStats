# Changer de file à la caisse ?

Une expérience de simulation fictive, pas une mesure de supermarchés réels.
Depuis ce dossier, avec R et les packages `ggplot2` et `ragg`, et `ffmpeg`
accessible dans le PATH :

```sh
Rscript tests/test_files.R
Rscript illustrer.R
```

Le script produit deux graphiques, une animation et un tableau de synthèse
dans `graphs/`. La graine fixe est `20261219` et le nombre de situations
simulées est de 10 000.

## Modèle

Deux caisses indépendantes et un client observé qui rejoint la fin de la
file A à l'instant zéro. Les deux files initiales comptent chacune de 3 à 8
clients, nombres uniformes indépendants. Les clients ont `1 + rnbinom(2, mu=12)`
articles. Leur temps de passage suit une loi gamma de forme 4, dont la moyenne
vaut 15 secondes plus 3 secondes par article. Les paniers, les temps de
passage et les files sont générés indépendamment, sauf la relation indiquée
entre panier et temps moyen. La durée du client observé suit la même loi avec
12 articles. Entre 0 et 60 secondes, des arrivants rejoignent la file B selon
un nombre de Poisson de moyenne 0,6 et des dates uniformes ; aucun ne double
le client observé. Aucune arrivée n'est modélisée après la décision, y compris
pendant les 10 secondes de déplacement.

À 60 secondes, si son passage en caisse n'a pas commencé, le client décide
une seule fois : rester, changer pour la file comportant strictement moins
de clients, ou comparer les temps estimés. Pour cette dernière règle, le nombre
d'articles est supposé visible et le temps déjà passé à la caisse connu.
Le temps restant estimé de chaque client vaut `max(0, 15 + 3 × articles -
temps déjà passé)` ; pour les clients encore en file, ce temps passé vaut zéro.
On change seulement si l'estimation de B plus 10 secondes de déplacement est
strictement inférieure à l'estimation de A. Changer prend 10 secondes ; si la
caisse B devient libre entre-temps, le client commence à son arrivée. Toutes
les stratégies sont évaluées sur les mêmes situations. Une égalité conduit à
rester. Si le client a déjà commencé, il reste.

L'« oracle » connaît les durées futures et choisit le meilleur résultat entre
rester et changer à 60 secondes. C'est une borne théorique irréaliste, pas une
stratégie applicable. Aucun client ne change de file en dehors du client
observé, et les services ne sont pas interrompus ; aucun coût d'hésitation,
incident, ouverture de caisse ou comportement d'autres clients n'est modélisé.
Ces choix déterminent les résultats : ils ne permettent pas de tirer une
conclusion générale sur les véritables files.

L'animation est un exemple fabriqué séparément : en A, quatre clients prennent
30 secondes chacun ; en B, un seul client prend 190 secondes. À 60 secondes,
la file B compte une personne contre deux en A, mais changer augmente ici le
temps total de 150 à 220 secondes, service du client observé inclus. Les
chiffres dans les cases représentent des articles, pas les durées.
