# Friends : cooccurrences des personnages

Reprise actualisée de l'[article de 2020](https://stockastats.blogspot.com/2020/05/friends.html), qui compare les scènes parlées par les six personnages principaux.

## Reproduire

Installer R et les packages `friends`, `ggplot2` et `ragg` depuis CRAN. Depuis
ce dossier :

```r
install.packages(c("friends", "ggplot2", "ragg"))
```

```sh
Rscript tests/test_friends.R
Rscript analyse_friends.R
```

Le calcul utilise les colonnes de scène et de locuteur du package `friends`
(version 0.1.0, vérifiée par le script), sans analyser ni enregistrer les répliques. Il identifie les
scènes avec la combinaison saison-épisode-scène, puis ne conserve que la
présence ou l'absence de réplique des six personnages principaux. Une même
personne ne compte qu'une fois par scène.

Le package annonce 67 373 répliques et 3 107 scènes. L'article de 2020 en
comptait 2 857 : les sources et découpages ne sont donc pas identiques, et les
chiffres ne sont pas directement comparables.

Les fichiers `graphs/` ne contiennent que des agrégats : cooccurrences par
paire, scènes parlées par personnage, trios et indicateurs, ainsi que les
graphiques. Aucun dialogue ou texte de transcription n'est redistribué.

## Définitions

- **Scènes communes** : les deux personnages ont au moins une réplique dans
  la même scène, même si d'autres personnages principaux parlent également.
- **Scènes à deux** : exactement deux des six personnages principaux parlent.
  Des personnages secondaires peuvent aussi avoir des répliques.
- **Scènes à trois** : exactement trois des six principaux parlent.
- **Indice de Jaccard** : scènes communes divisées par le nombre de scènes où
  au moins l'un des deux parle. C'est une mesure de chevauchement, pas une
  mesure d'amitié.

Sources : [package `friends` sur CRAN](https://cran.r-project.org/package=friends),
basé sur le corpus [Character Mining d'Emory NLP](https://github.com/emorynlp/character-mining).
Les transcriptions sous-jacentes sont protégées par le droit d'auteur ; cette
analyse n'en publie que des résultats agrégés.
