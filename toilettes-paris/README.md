# Toilettes publiques à Paris

Reprise de l'[article de 2020](https://stockastats.blogspot.com/2020/04/carte-des-toilettes-publiques-de-paris.html) :
carte des équipements et estimation des temps de marche sur un réseau approché.

## Reproduire

Installer R et les packages `sf`, `ggplot2`, `dplyr`, `igraph`, `scales` et `ragg`.
Depuis ce dossier, sans accès réseau :

```sh
Rscript tests\test_toilettes.R
Rscript analyse_toilettes.R
```

Le calcul construit un graphe de plusieurs centaines de milliers de sommets ;
il nécessite plusieurs gigaoctets de mémoire. Les figures et les tableaux sont
écrits dans `graphs/`.

## Données figées

Les données municipales sont publiées par la Ville de Paris / Paris Data sous
[ODbL](https://opendatacommons.org/licenses/odbl/) :

- `data/toilettes.geojson` : export du jeu [Toilettes publiques](https://opendata.paris.fr/explore/dataset/sanisettesparis/),
  téléchargé le 5 décembre 2026 ; 611 enregistrements, dernière mise à jour
  indiquée par le portail le 5 décembre 2026.
- `data/arrondissements.geojson` : export des [arrondissements](https://opendata.paris.fr/explore/dataset/arrondissements/),
  téléchargé le 5 décembre 2026.
- `data/reseau.gpkg` : extraction filtrée des voies
  [OpenStreetMap](https://www.openstreetmap.org/copyright), contributeurs
  OpenStreetMap, ODbL. Elle est préparée depuis l'extrait
  [Paris de BBBike](https://download.bbbike.org/osm/bbbike/Paris/), fichier
  `Paris.osm.pbf` daté du 28 novembre 2026, téléchargé le 5 décembre 2026.
  SHA-256 de ce fichier : `eca86b561634a8860348d41c3e89612c6779e7f91c3e89612c14fa67e3f0ad897`.
  L'extrait complet n'est pas conservé ici ; la couche filtrée suffit à
  reproduire l'analyse. Pour la régénérer depuis le même PBF :

```sh
Rscript preparer_reseau.R chemin-vers-Paris.osm.pbf
```

Les données sources, l'extraction des voies et les tableaux dérivés restent
soumis à l'ODbL et aux obligations applicables de partage à l'identique.

## Périmètre et méthode

Parmi les 611 équipements, on retient les Sanisette, WC et Lavatory indiqués
« En service » et situés dans les limites administratives de Paris : 573
équipements. Les 10 urinoirs et les 28 WC hors service sont exclus. Les six
Lavatory sont des toilettes payantes selon la description du jeu. L'affectation
géographique et les surfaces sont calculées en Lambert-93. Les bois de
Boulogne et de Vincennes restent inclus dans les arrondissements.

Pour le réseau, `preparer_reseau.R` sélectionne les voies du PBF intersectant
le rectangle 2,22–2,48° E et 48,80–48,92° N. Il exclut les autoroutes,
routes assimilées et voies en construction, ainsi que plusieurs valeurs
restrictives des attributs `foot` et `access`. Les autres voies sont supposées
parcourables dans les deux sens. Ce filtre n'interprète pas tous les attributs
OSM ni leurs conditions ; il ne constitue pas un profil piéton officiel.

En Lambert-93, les voies sont découpées en segments de 25 m maximum ; leurs
sommets aux mêmes coordonnées arrondies au centimètre sont réunis. Les
équipements et les points d'échantillonnage sont raccordés à leur sommet de
réseau le plus proche par un segment à vol d'oiseau. Un calcul de plus court
chemin relie chaque point au plus proche équipement retenu. La distance est
convertie en temps à 4 km/h. Les raccords peuvent traverser un obstacle ; les
superpositions ou séparations de voies peuvent être mal représentées.

La carte découpe Paris selon une grille de 250 m : on choisit un point à
l'intérieur de chaque fragment de maille et d'arrondissement, puis on attribue
son résultat au fragment entier. Les parts par arrondissement sont pondérées
par la surface de ces fragments, et non par leur population ou fréquentation.
`sensibilite.csv` refait le calcul sur une grille de 125 m ; ce contrôle
n'évalue pas l'incertitude du réseau ou des horaires.

Un fragment « Non relié » est rattaché à une composante du graphe sans
équipement : il ne prouve pas qu'aucun chemin réel n'existe. Seuls les
équipements parisiens du fichier sont pris en compte, même à proximité de la
limite communale. L'accès aux parcs, les horaires, fermetures temporaires,
travaux, obstacles, escaliers, files d'attente et conditions d'accessibilité ne
sont pas modélisés. Les étiquettes PMR du fichier ne sont pas vérifiées. Les
résultats ne sont ni un itinéraire utilisable en temps réel ni une mesure de
temps pour les personnes à mobilité réduite.

Le précédent article utilisait d'autres données et un autre calcul de trajet ;
ses chiffres ne constituent pas une série chronologique comparable.
