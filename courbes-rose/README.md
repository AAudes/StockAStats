# Courbes de Rose

Recréation modernisée de l'[article de 2019](https://stockastats.blogspot.com/2019/02/les-courbes-de-rose.html).

## Reproduire

Installer R et les packages `ggplot2` et `ragg`, ainsi que `ffmpeg` dans le
`PATH` pour produire le GIF. Depuis ce dossier :

```sh
Rscript tests/test_rose.R
Rscript analyse_rose.R
```

Le script calcule les 36 couples d'entiers `n,d` entre 1 et 6 et les courbes
correspondantes `x = cos((n/d) theta) cos(theta)`,
`y = cos((n/d) theta) sin(theta)`. Les angles couvrent `[0, 2 pi d]`, ce qui
garantit le retour au point initial. Les fractions équivalentes figurent
volontairement plusieurs fois : elles tracent la même forme, mais pas
nécessairement le même nombre de tours.

Les fichiers `graphs/courbes.csv`, `graphs/grille-rose.png` et
`graphs/animation-rose.gif` sont générés par le script. Les calculs sont
déterministes ; l'animation montre progressivement les courbes de la grille.
