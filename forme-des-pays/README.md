# La forme des pays

À quel point les silhouettes des pays ressemblent-elles à un hexagone régulier,
un carré ou d'autres formes simples ? Pour chaque entité, on conserve son plus
grand polygone continu, puis on ajuste une forme en faisant varier sa position,
sa taille et son orientation. Pour le rectangle uniquement, le rapport entre
ses côtés varie aussi. Le cercle est approché par un polygone régulier à 128 côtés.

## Reproduire

Depuis ce répertoire, avec R et les packages `sf`, `ggplot2`, `scales` et `curl` :

```sh
Rscript tests/test_formes.R
Rscript collecter_petits.R
Rscript calculer.R hexagone
Rscript preciser.R hexagone
Rscript cartes.R
Rscript tops.R hexagone
Rscript comparer_france.R
```

Le calcul peut être long. Les résultats et un cache par entité sont enregistrés
dans `resultats/`, les graphiques dans `graphs/`. Le cache vérifie l'empreinte
du code de calcul et des données : en cas de modification, utiliser un nouveau
répertoire de résultats. Pour les autres formes, remplacer `hexagone` par
`triangle`, `carre`, `rectangle`, `pentagone`, `heptagone`, `octogone` ou `cercle`.
On peut aussi calculer des tranches disjointes en parallèle, par exemple
`Rscript calculer.R rectangle 1 60` puis `Rscript calculer.R rectangle 61 120`.
Elles ne produisent pas le tableau final ; une exécution sans indices relit le
cache et rassemble tous les résultats. `preciser.R` accepte aussi des tranches,
dont les indices correspondent à sa présélection plutôt qu'à la liste mondiale.
`tops.R` prend le même nom de forme et produit une figure des trois meilleurs
ajustements détaillés parmi la présélection ainsi que le tableau correspondant.
Pour un contour non simplifié, `Rscript affiner.R rectangle GNQ` relance par
exemple ce pays avec une limite de 2 000 itérations. Relancer ensuite
`preciser.R rectangle` pour rassembler les valeurs et `tops.R rectangle` pour
refaire la figure.
`preciser.R` recalcule les 30 premiers pays du classement à 1:50m, tous les
petits pays retenus et la France avec des contours plus détaillés. Son
classement est limité à cette présélection : il ne garantit pas que d'autres
pays ne remonteraient pas avec les données détaillées.

Pour comparer les formes, exécuter `Rscript contrastes.R hexagone` après les
calculs mondiaux et détaillés de toutes les formes. Le script compare le score
de la forme étudiée au cercle ; pour le rectangle et le cercle, la référence
est le carré. Il classe les écarts en points de pourcentage et exige un score
d'au moins 70 % pour la forme étudiée. Pour chaque comparaison, les candidats
sont les dix meilleurs écarts mondiaux à 1:50m satisfaisant ce seuil et les
pays déjà recalculés en détail pour les deux formes. Les deux ajustements sont
recalculés sur le même contour détaillé ; les candidats dont l'un ne converge
pas sont signalés et exclus. La présélection, le seuil et les références sont
des choix exploratoires, pas une preuve de classement mondial. Les figures et
les scores sont dans `graphs/`, avec les sources des pays illustrés ; le
tableau complet est dans `resultats/`. Les comparaisons entre polygones à
nombreux côtés et cercle sont particulièrement sensibles aux petits écarts.

## Mesure et limites

Le score est l'aire commune au territoire et à la forme, divisée par l'aire
de leur union. Il vaut 100 % si les deux coïncident et pénalise à la fois
les parties manquantes et les débordements. L'optimisation numérique part de
plusieurs orientations et, pour le rectangle, de plusieurs rapports de côtés ;
elle recherche un bon ajustement sans garantir l'optimum mondial. Le code de
convergence est conservé dans les tableaux : une valeur non nulle signale un
calcul ayant atteint la limite d'itérations.

Pour les rectangles uniquement, les contours détaillés geoBoundaries dépassant
20 000 sommets sont simplifiés avec une tolérance de 5 m pendant l'optimisation,
à condition de conserver au moins 99,8 % de recouvrement avec le contour original.
Le score final utilise toujours le contour complet. Cette approximation est
signalée dans le tableau et ne garantit pas non plus un optimum mondial.

Le plus grand polygone est choisi par son aire géographique parmi les morceaux
de chaque entité. Il exclut notamment les îles et territoires lointains : ce
choix peut fortement modifier la silhouette, surtout pour les archipels.
Les côtes font partie du contour, pas seulement les frontières terrestres.
Chaque morceau est projeté dans une projection de Lambert azimutale équivalente
centrée sur son centroïde : les aires y sont comparables, mais la forme dépend
de la projection, particulièrement pour les grands territoires. Le découpage
à l'antiméridien peut aussi séparer un territoire continu.

Les données sont la copie figée `data/pays.gpkg` de la couche des pays et
territoires [Natural Earth 1:50m](https://www.naturalearthdata.com/downloads/50m-cultural-vectors/50m-admin-0-countries/),
domaine public, préparée avec `sf::st_make_valid`. L'Antarctique est exclu ;
des dépendances et entités disputées restent présentes. Les résultats sont
sensibles aux contours, à leur résolution et au choix du plus grand morceau ;
ils ne constituent pas une prise de position sur les frontières.

Pour les tops, on retient les entités dont le nom `admin` est identique au nom
`sovereignt` dans cette couche, et l'on exclut l'Antarctique et Chypre du Nord.
C'est un filtre
pratique de la source, pas une définition juridique universelle des pays : il
exclut par exemple la Palestine dans ce jeu de données. Les scores complets
de toutes les entités, y compris les dépendances, restent dans `resultats/`.
La généralisation des petits territoires à 1:50m peut modifier fortement leur
score : les classements doivent être vérifiés avec des contours plus précis.

La vérification utilise `data/pays-10m.gpkg`, issue de Natural Earth 1:10m et
préparée pour le projet voisin `voyager-ligne-droite`. Pour les pays dont l'aire
totale est inférieure à 10 000 km² selon cette couche, `collecter_petits.R`
télécharge le contour détaillé ADM0 de [geoBoundaries](https://www.geoboundaries.org/).
Le fichier `data/geoboundaries-manifest.csv` fixe les URL des versions utilisées,
leurs empreintes, sources, dates et licences. Les géométries sont enregistrées
dans `resultats/geoboundaries/` et vérifiées par rapport au manifeste.
Les contours peuvent provenir de sources et d'années différentes.
Certains sont issus d'OpenStreetMap, © contributeurs OpenStreetMap, licence ODbL.
Le fichier `graphs/top3-*-sources.csv` précise la source et la licence de chaque
contour illustré ; vérifier ces conditions avant publication. Le seuil de
10 000 km² est une convention de travail, non une garantie de précision.
