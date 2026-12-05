# La chèvre et le champ carré

Reprise de l'[article de 2019](https://stockastats.blogspot.com/2019/05/que-faire-de-votre-chevre.html) :
quelle longueur de corde donne accès à la moitié d'un champ carré ?

## Reproduire

Installer R et les packages `ggplot2`, `sf`, `ragg`, `scales` et `gridExtra`.
La création du GIF nécessite aussi `ffmpeg` dans le `PATH`. Depuis ce dossier :

```sh
Rscript tests/test_chevre.R
Rscript analyse_chevre.R
```

Le calcul a été exécuté avec R 4.4.1. Le dossier `graphs/` contient les trois
figures, l'animation et les fichiers CSV pour les trois cas, les 201 positions
du bord et les 101 × 101 positions de la carte. Les coordonnées, les longueurs
et les aires sont normalisées par le côté du carré et son aire.

## Méthode et limites

Le champ est le carré unité, sans obstacle ; la zone accessible est
l'intersection avec un disque centré au piquet. Il s'agit d'un modèle
géométrique, pas d'une recommandation pour attacher un animal.

L'aire est calculée analytiquement en sommant les contributions des quatre
quadrants. La primitive de `sqrt(r^2 - t^2)` est
`(t * sqrt(r^2 - t^2) + r^2 * asin(t / r)) / 2`. La longueur pour une aire
donnée est trouvée avec `uniroot`. Les tests comparent notamment l'aire à une
intégration numérique indépendante. Les disques des figures sont approximés
par des polygones `sf` ; les calculs des longueurs n'utilisent pas ces polygones.

Pour la moitié du carré, les longueurs divisées par le côté valent environ
0,7979 au coin, 0,5828 au milieu d'un côté et 0,3989 au centre. Cette
dernière valeur est le minimum global : un disque de rayon inférieur ne peut
pas couvrir la moitié du carré. Le disque de rayon `sqrt(0.5 / pi)` tient dans
le champ pour tous les points de `[r, 1-r] × [r, 1-r]`, qui constituent
exactement la zone optimale.
