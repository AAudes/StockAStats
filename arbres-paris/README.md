# Les arbres recensés à Paris

Reprise de l'[article de 2020](https://stockastats.blogspot.com/2020/04/cartes-de-paris-des-arbres-et-des.html) :
carte des arbres, densités par arrondissement et principaux genres botaniques.

## Reproduire

Installer R et les packages `sf`, `ggplot2`, `dplyr`, `readr`, `scales` et `ragg` :

```r
install.packages(c("sf", "ggplot2", "dplyr", "readr", "scales", "ragg"))
```

Depuis ce dossier, sans accès réseau :

```sh
Rscript tests/test_arbres.R
Rscript analyse_arbres.R
```

Les trois figures et les tableaux `arrondissements.csv`, `genres.csv`,
`domaines.csv` et `indicateurs.csv` sont produits dans `graphs/`.

## Données figées et licences

Les trois jeux proviennent de la Ville de Paris / Paris Data, licence
[ODbL](https://opendatacommons.org/licenses/odbl/), téléchargés le 5 décembre
2026 :

- `data/arbres.csv.gz` : export complet compressé du jeu [Arbres](https://opendata.paris.fr/explore/dataset/les-arbres/),
  Direction des Espaces Verts et de l'Environnement. L'export comprend 220 299
  enregistrements ; le portail indiquait une mise à jour le 4 décembre 2026.
- `data/arrondissements.geojson` : export des [arrondissements](https://opendata.paris.fr/explore/dataset/arrondissements/),
  Direction de l'Urbanisme.
- `data/bois.geojson` : extraction des deux objets « BOIS DE BOULOGNE » et
  « BOIS DE VINCENNES » du jeu [Espaces verts et assimilés](https://opendata.paris.fr/explore/dataset/espaces_verts/),
  Direction des Espaces Verts et de l'Environnement. Le portail indiquait une
  mise à jour le 5 décembre 2026.

Les données sources, l'extraction des bois et les tableaux dérivés restent
soumis à l'ODbL et aux obligations applicables de partage à l'identique.

## Méthode et limites

Les coordonnées des arbres sont projetées en Lambert-93 et affectées par
intersection aux polygones administratifs : une valeur textuelle de localisation
ne suffit pas à définir le territoire. Les points hors Paris sont exclus.
Une éventuelle ambiguïté à une limite interrompt le calcul plutôt que de compter
deux fois. L'emprise retenue pour chaque arrondissement est sa géométrie
administrative diminuée des deux polygones de bois ; les points à l'intérieur de
ces mêmes polygones sont aussi exclus. La densité est le nombre restant divisé
par la surface restante en km². Les petites zones représentées comme des objets
distincts dans la couche d'espaces verts peuvent rester incluses même si elles
se trouvent à l'intérieur du contour général d'un bois.

Les tableaux fournissent également les nombres et densités avec les bois, pour
illustrer l'effet du périmètre : ils ne recensent pas les arbres forestiers
manquants. Les calculs dépendent de ces contours, de leurs dates et de la
précision des coordonnées.

Le jeu ne recense qu'une partie des arbres relevant de la Ville : les ensembles
forestiers, les bosquets et les arbres privés sont notamment absents ; il n'est
pas actualisé en temps réel. Densité d'arbres recensés, couverture arborée,
nombre total d'arbres et accès aux espaces verts sont des notions différentes.
La comparaison avec 2020 ne mesure pas une évolution nette des arbres : les
périmètres, données et méthodes peuvent différer.

La carte distingue les huit genres les plus fréquents de cette sélection ;
les autres genres et les genres manquants sont regroupés en gris. L'ordre des
points est mélangé avec une graine fixe pour ne pas placer systématiquement un
genre au-dessus des autres. Les graphiques classent les **genres**, pas les espèces ; leurs pourcentages
utilisent tous les arbres du périmètre, y compris ceux dont le genre est absent.
La hauteur médiane utilise uniquement les hauteurs strictement positives : zéro
et valeurs absentes sont exclus et la qualité des mesures n'est pas vérifiée
indépendamment.
