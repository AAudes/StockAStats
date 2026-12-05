# Couleur moyenne des drapeaux

Reprise de l'[article de 2020](https://stockastats.blogspot.com/2020/04/average-color-of-national-flags.html) :
une carte mondiale et une comparaison des couleurs présentes dans quelques
drapeaux.

## Reproduire

Installer R et les packages `sf`, `ggplot2`, `dplyr`, `rsvg` et `ragg` :

```r
install.packages(c("sf", "ggplot2", "dplyr", "rsvg", "ragg"))
```

Depuis ce dossier :

```sh
Rscript tests/test_drapeaux.R
Rscript analyse_drapeaux.R
```

La commande principale reproduit les figures et le tableau à partir des
résultats figés dans `data/`, sans réseau. Pour recalculer ces résultats à
partir des SVG, utiliser :

```sh
Rscript analyse_drapeaux.R --recalculer
```

Cette option télécharge l'archive de [country-flags](https://github.com/hampusborgos/country-flags)
à la révision exacte `c09927e63705529bbf59ca6684cd9b23225dddad`, rend les SVG
localement puis supprime les fichiers temporaires. Le dépôt ne contient pas les
images des drapeaux. Le rendu peut varier légèrement selon les versions de
librsvg et les polices disponibles ; les résultats publiés restent figés.

## Calcul

Les SVG sont rendus à **600 pixels de large**, en conservant leurs proportions.
Pour chaque image, nous faisons la moyenne des canaux **sRGB encodés**, pondérée
par l'alpha. Le rendu de `rsvg` fournit des canaux déjà prémultipliés : il faut
donc diviser leur somme par la somme des alphas, sans multiplier une deuxième
fois. Les pixels transparents ne contribuent pas, notamment autour du drapeau
non rectangulaire du Népal. Le code hexadécimal est arrondi sur 8 bits par canal.
Ce n'est ni un mélange de peinture ni une moyenne perceptuelle ou en lumière
linéaire.

Pour les exemples, nous classons les couleurs RGB exactes des pixels visibles,
après désassociation de l'alpha et arrondi sur 8 bits. Les parts sont pondérées
par l'alpha. Le graphique indique au plus quatre nuances et regroupe le reste,
y compris les teintes d'anticrénelage. Les segments sont rangés par fréquence,
ils ne reconstruisent pas les motifs des drapeaux. Les résultats peuvent varier
légèrement avec la résolution et le rendu.

Les fichiers `data/couleurs.csv` et `data/dominantes.csv` sont les valeurs
dérivées figées ; `graphs/couleurs-par-territoire.csv` est leur jointure avec
les noms et codes géographiques. La carte et le graphique des exemples sont
produits dans `graphs/`.

## Sources et limites

- Contours : [Natural Earth, Admin 0 Countries 1:50m](https://www.naturalearthdata.com/downloads/50m-cultural-vectors/50m-admin-0-countries/),
  version 5.1.1, domaine public ; copie simplifiée aux champs utilisés et
  géométries réparées dans `data/pays.gpkg`.
- Images analysées : [hampusborgos/country-flags](https://github.com/hampusborgos/country-flags/tree/c09927e63705529bbf59ca6684cd9b23225dddad/svg),
  révision `c09927e63705529bbf59ca6684cd9b23225dddad` du 10 mars 2026,
  téléchargée le 5 décembre 2026. La collection indique utiliser notamment
  Wikimedia Commons ; l'utilisation des drapeaux peut être soumise à des règles
  particulières. Les rendus des SVG ne sont pas redistribués ici.

La jointure utilise le champ `ISO_A2_EH` de Natural Earth, incluant le code
`XK` pour le Kosovo, qui n'est pas un code ISO attribué. Elle associe des
couleurs à **238 entités géographiques**, y compris des territoires dépendants
et des entités disputées : ce n'est pas une liste de 238 États indépendants.
Trois entités sans code associé (Somaliland, Chypre du Nord et glacier du
Siachen) sont grisées ; l'Antarctique est exclu de la carte. Certaines petites
îles et frontières ne sont pas visibles à cette échelle. Les contours et les
choix de drapeaux ne constituent pas une prise de position juridique.

Les résultats décrivent les images du jeu figé, pas nécessairement les couleurs
officielles, tous les usages ou les derniers changements. Par exemple, la
collection utilise le drapeau tricolore de l'ancienne République afghane ;
les autorités de fait utilisent un drapeau blanc. La moyenne perd les motifs,
les proportions de chaque couleur et l'ordre des bandes : des drapeaux très
différents peuvent produire une couleur comparable.
