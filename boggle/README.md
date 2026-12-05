# Boggle : simulation de grilles

Reprise de l'[article de 2020](https://stockastats.blogspot.com/2020/09/boggle.html) :
un million de grilles simulées, leur score théorique et leurs mots.

## Reproduire

Installer R, un compilateur C++ compatible avec R (Rtools sur Windows) et les
packages `Rcpp`, `ggplot2`, `dplyr`, `stringi`, `scales` et `ragg`.
Depuis ce dossier, sans accès réseau :

```sh
Rscript tests\test_boggle.R
Rscript analyse_boggle.R 1000000 20201226
```

Le nombre de grilles et la graine sont optionnels et valent respectivement
1 000 000 et 20201226 par défaut. Le générateur est Mersenne-Twister avec
`RNGkind("Mersenne-Twister", "Inversion", "Rejection")`. Les résultats publiés
correspondent à R 4.4.1. La simulation peut prendre plusieurs minutes.

Le dossier `graphs/` contient les quatre figures, les indicateurs, les scores
de toutes les grilles (`scores.csv.gz`), les résultats par nombre de E, les
fréquences des mots de sept et huit lettres, la meilleure grille et ses mots.

## Source et licence du lexique

`data/Lexique383.rds`, `README-Lexique.txt` et `CC.BY.SA.txt` sont extraits de
[Lexique 3.83](https://www.lexique.org/databases/Lexique383/Lexique383.zip),
de Boris New, Christophe Pallier et contributeurs, sous licence
[CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/). Le fichier
`README-Lexique.txt` contient la liste des contributeurs et les publications de
référence ; `CC.BY.SA.txt` fournit le texte de la licence. L'archive a été
téléchargée le 5 décembre 2026 ; son SHA-256 est
`8555c3b726ae74f83a1866f3690843f2b7e609b6270189cc5b1d5bac96c7d3ac`.

Nous adaptons la source en sélectionnant les graphies composées exclusivement
de lettres, en retirant accents et signes diacritiques, puis en passant en
majuscules et en dédupliquant. On conserve les graphies de 3 à 17 lettres :
115 331 dans cet export. Les données dérivées et figures issues du lexique
sont mises à disposition sous la même licence CC BY-SA 4.0, avec attribution à
Lexique 3.83 et ses auteurs. Ce lexique **n'est pas l'ODS**, ne garantit pas
la validité en tournoi et ne contient pas tous les mots du français.

## Simulation et limites

Les 16 dés utilisés sont ceux de la version internationale décrite par
[Wikipédia : Boggle](https://fr.wikipedia.org/wiki/Boggle), contributeurs de
Wikipédia, CC BY-SA 4.0. D'autres versions des dés existent et nous ne savons
pas si l'article de 2020 utilisait exactement la même configuration.
Chaque face est tirée avec une probabilité 1/6, puis les dés sont placés
uniformément au hasard dans la grille. La face notée `Q` dans le code représente
la case `QU` : elle fournit deux lettres en occupant une seule case.

Le solveur C++ construit un arbre de préfixes à partir des graphies normalisées,
parcourt les cases voisines dans les huit directions et interdit de réutiliser
une case dans un mot. Chaque graphie trouvée est comptée une seule fois même
si elle possède plusieurs parcours. Le score attribue 1 point aux mots de 3 ou
4 lettres, 2 aux mots de 5, 3 aux mots de 6, 5 aux mots de 7 et 11 aux mots
de 8 lettres ou plus. Les deux lettres de `QU` comptent pour la longueur.

Il s'agit du score obtenu en trouvant tous les mots du lexique, sans limite de
temps et sans suppression des mots trouvés par d'autres joueurs : ce n'est pas
un score réaliste de partie multijoueur. La distribution exacte du nombre de
E est calculée séparément à partir des faces des dés ; le graphique des scores
selon le nombre de E est descriptif et ne prouve pas une relation causale.

Le maximum de la simulation dépend du nombre de grilles, de la graine, des dés
et du lexique : il ne prouve aucun record global. Les résultats ne sont pas
directement comparables à ceux de 2020, qui utilisaient l'ODS 5 et une
configuration dont la correspondance avec ces dés n'est pas établie.
