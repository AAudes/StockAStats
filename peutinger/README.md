# Table de Peutinger : comparer les villes

Analyse de quatorze lieux en Gaule, comparant leur position sur le fac-similé de
Konrad Miller (1887) à leur localisation moderne estimée. Les positions et leurs
indices de confiance proviennent du projet Peutinger Map, à partir d'OmnesViae et
de Pleiades : ce ne sont pas des mesures relevées ou vérifiées indépendamment ici.

## Reproduire

Installer R et les packages `sf`, `ggplot2`, `ggrepel`, `jsonlite` et `jpeg` :

```r
install.packages(c("sf", "ggplot2", "ggrepel", "jsonlite", "jpeg"))
```

Depuis ce dossier :

```sh
Rscript analyse_peutinger.R
Rscript tests/test_peutinger.R
```

Le script lit les données figées dans `data/`, sans accès réseau, et produit trois
figures ainsi que `graphs/villes.csv`, `graphs/mesure.csv` et
`graphs/sensibilite.csv`.

## Ce que mesure le chiffre

Nous retenons 14 villes françaises identifiées précisément par la source et dont
la position sur le fac-similé reçoit un score de confiance d'au moins 85. Les
scores sont ceux du projet source : ils ne représentent pas des probabilités.
Le choix des villes est illustratif, pas un échantillon aléatoire.

Sur chaque représentation, le rectangle minimal à côtés horizontaux et verticaux
est calculé à partir de ces 14 positions. Nous divisons sa largeur par sa hauteur
sur le fac-similé, puis sur la carte moderne en Lambert-93. Le rapport entre ces
deux résultats est d'environ **5,5**. Autrement dit, ramené à la même largeur,
le rectangle de points du fac-similé est environ 5,5 fois moins haut.

Il s'agit d'une comparaison globale des emprises, sensible aux villes extrêmes,
au choix des lieux, à leur placement et au cadrage. Ce n'est pas une échelle
uniforme, une mesure des distances routières ou une correction géographique
de l'ensemble de la table. Les points sur le fac-similé repèrent généralement
les inscriptions ou symboles tels qu'identifiés par le projet source, pas des
coordonnées archéologiques exactes. Les localisations modernes restent des
identifications historiques susceptibles d'être discutées.
Le tableau de sensibilité recalcule ce facteur en retirant successivement chacune
des villes ; avec ces données, il varie entre environ 5,0 et 5,7.

## Sources et licences

- `data/places.json` et `data/strip_00.jpg` à `strip_02.jpg` sont une copie
  figée du projet [cyberhirsch/peutinger-map](https://github.com/cyberhirsch/peutinger-map/tree/109ad06fa4b5ae0d0c2de659ca6ea7e5fa2c045a),
  révision `109ad06fa4b5ae0d0c2de659ca6ea7e5fa2c045a`. Le projet documente la
  méthode de placement, les niveaux de confiance et les sources de chaque lieu.
  Les positions et noms dérivent notamment d'[OmnesViae](https://omnesviae.org/),
  René Voorburg, licence MIT : voir `data/LICENSE-omnesviae.txt`. Les données
  peuvent également inclure des identifications et coordonnées issues de
  [Pleiades](https://pleiades.stoa.org/), © contributeurs de Pleiades,
  [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/). Notre script
  sélectionne 14 lieux et calcule les coordonnées Lambert-93 et les emprises.
- Les trois fragments reproduisent le fac-similé de Konrad Miller, *Tabula quae
  dicitur Peutingeriana* (1887), domaine public. Ils utilisent le même repère
  pixel que le fichier `places.json`.
- `data/vue-ensemble.jpg` est une réduction à 7 000 pixels de large du même
  [fac-similé sur Wikimedia Commons](https://commons.wikimedia.org/wiki/File:TabulaPeutingeriana.jpg),
  dont la page décrit le statut de domaine public. Elle a été obtenue avec
  `magick TabulaPeutingeriana.jpg -resize 7000x -quality 90 vue-ensemble.jpg`.
  Le fac-similé est une reproduction du XIXe siècle, pas une photographie du
  parchemin médiéval ; la partie occidentale perdue est indiquée en marge.
- `data/ne_50m_pays.gpkg` est une copie figée des pays et territoires
  [Natural Earth 1:50 millions](https://www.naturalearthdata.com/downloads/50m-cultural-vectors/50m-admin-0-countries/),
  domaine public, préparée avec `sf::st_make_valid`. Le contour métropolitain
  sert uniquement de fond à la carte moderne.

Les limites actuelles de la France sont un repère de lecture : elles ne
représentent pas les frontières de la Gaule ou de l'Empire romain.
