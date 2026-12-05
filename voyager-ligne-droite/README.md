# Voyager en ligne droite

Reprise de l'[article de 2020](https://stockastats.blogspot.com/2020/02/voyager-en-ligne-droite.html) :
combien de pays et territoires peut-on rencontrer en suivant un parallèle,
un méridien ou un grand cercle ?

## Reproduire

Installer R et les packages nécessaires :

```r
install.packages(c("sf", "dplyr", "ggplot2", "ragg"))
```

Depuis ce dossier :

```sh
Rscript tests/test_voyage.R
Rscript analyse_voyage.R
```

Ces commandes utilisent les contours figés dans `data/pays.gpkg` et ne
nécessitent pas de réseau. Le calcul complet peut prendre quelques minutes.
Il produit quatre images et les tableaux CSV dans `graphs/`.

Pour reconstruire la couche géographique, télécharger et décompresser
[Natural Earth Admin 0 Countries 1:10m](https://naturalearth.s3.amazonaws.com/10m_cultural/ne_10m_admin_0_countries.zip),
puis exécuter :

```sh
Rscript preparer_donnees.R chemin/vers/ne_10m_admin_0_countries.shp
```

## Ce qui est compté

La couche correspond à Natural Earth **5.1.1**, domaine public, avec
géométries réparées et seuls les champs utiles conservés. Une entité
`ADMIN` est comptée une seule fois même si le trajet entre plusieurs fois
sur son territoire. Elle peut être un pays, une dépendance ou une entité
disputée ; les entités distinctes sont comptées séparément. La France et
la Guyane française appartiennent ainsi à une même entité ; le Groenland est
distinct du Danemark. Les contours et les noms ne sont pas une prise de
position juridique. L'Antarctique est retiré, mais les autres entités
figurant dans la couche restent éligibles.

On compte une intersection même si une ligne touche une frontière sans
entrer dans le territoire. Pour les quatre trajets retenus comme exemples,
un contrôle vérifie toutefois que chaque entité comptée est aussi traversée
à l'intérieur. Les cartes colorent toute l'entité rencontrée, même si seule
une petite partie de son territoire est traversée.

## Calculs

- **Parallèles** : latitude échantillonnée entre les pôles, au pas de 0,1° ;
  intersection d'une ligne de latitude constante et des polygones. Les
  points aux pôles sont exclus.
- **Demi-méridiens** : 3 600 longitudes de -180° à 179,9° au pas de 0,1°,
  du pôle Sud au pôle Nord. Un **méridien complet** associe deux
  demi-méridiens opposés et compte chaque entité une fois au total.
- Les trois maxima sont recalculés au pas de 0,25° pour montrer l'effet de
  l'échantillonnage. L'égalité des maxima observés ne prouve pas qu'aucune
  valeur intermédiaire ne fasse mieux.
- **Grands cercles** : sur une sphère, chaque trajectoire est définie par son
  point de passage à l'équateur et son cap initial. Une grille de longitudes
  et de caps au pas de 5° teste 2 592 trajets, discrétisés tous les 1° d'arc.
  Autour du premier meilleur résultat, une grille locale de 1° dans chaque
  paramètre est testée avec un pas de tracé de 0,1° d'arc. Le trajet retenu
  est revérifié avec un pas de 0,05° et la même liste d'entités.

Les intersections sont calculées avec GEOS dans le plan longitude-latitude.
Pour les grands cercles, les sommets sont calculés sur la sphère, reliés par
de courts segments dans ce plan et séparés à l'antiméridien. Ils approchent
donc les trajectoires sphériques ; la résolution des traits, des frontières
et des grilles peut modifier les résultats. La recherche locale n'explore
qu'un voisinage du meilleur candidat grossier : **elle ne démontre pas un
maximum mondial**.

`graphs/maxima.csv` contient les meilleurs résultats trouvés ;
`entites.csv` liste les entités rencontrées pour chacun ; `sensibilite.csv`
compare les deux pas des parallèles et méridiens ; `cercles-grille.csv` et
`cercles-local.csv` conservent les candidats de grands cercles testés.
Dans `maxima.csv`, `position` est la latitude pour le parallèle, la longitude
pour les méridiens, ou la longitude du passage à l'équateur pour le grand
cercle. Les degrés sont signés (nord et est positifs) ; `cap_initial` est
mesuré depuis le nord, dans le sens des aiguilles d'une montre.
