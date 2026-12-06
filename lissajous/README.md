# Courbes de Lissajous

Recréation modernisée de l'[article de 2019](https://stockastats.blogspot.com/2019/02/les-courbes-de-lissajous.html).

## Reproduire

Installer R et les packages `ggplot2` et `ragg`, ainsi que `ffmpeg` dans le
`PATH` pour produire le GIF. Depuis ce dossier :

```sh
Rscript tests/test_lissajous.R
Rscript analyse_lissajous.R
```

Pour les 49 couples de fréquences entières `a,b` entre 1 et 7, le script trace
`x = cos(a t)`, `y = sin(b t)` sur `[0, 2 pi]`. L'amplitude vaut 1 sur les deux
axes et le déphasage entre sinus est fixé à `pi/2`, comme dans l'animation
d'origine. Les fractions de fréquences équivalentes sont conservées dans la
grille : elles dessinent la même forme, parcourue un nombre différent de fois.

Les fichiers `graphs/courbes.csv`, `graphs/grille-lissajous.png` et
`graphs/animation-lissajous.gif` sont générés par le script. Les calculs sont
déterministes ; l'animation révèle progressivement chaque trajectoire.
