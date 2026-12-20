# Yahtzee : optimiser une partie entière

Quelle est la meilleure espérance de score en remplissant une grille Yahtzee
complète ? Le calcul optimise le score moyen d'un joueur seul, pas la
probabilité de battre un adversaire dont le score est connu.

## Reproduire

Il faut Python 3.12, NumPy 2.1.3, R et les packages R `ggplot2`. Depuis ce
répertoire :

```sh
python -m pip install -r requirements.txt
python calculer_table.py
python -m unittest discover -s tests -v
python simuler.py --parties 2000 --graine 20261219
Rscript graphiques.R
```

Le calcul exact de la table peut prendre plusieurs minutes. Il refuse
d'écraser une table existante ; celle-ci est ignorée par Git et doit être
recalculée à partir du code. Les simulations produisent les parties et cases
dans `resultats/`, ignoré par Git, et les figures et synthèses dans `graphs/`.
Le résultat est reproductible avec la graine et les versions indiquées.
Le fichier `resultats/ouvertures.csv` comprend aussi une situation de dernier
tour, pour comparer le choix avec le même lancer sur une grille vierge.

## Règles et méthode

Grille de 13 cases : six faces, brelan, carré, full, petites et grandes suites,
Yahtzee et chance. Un tour comprend un lancer initial et jusqu'à deux
relances. Le bonus supérieur de 35 points est accordé à partir de 63 points ;
un Yahtzee supplémentaire peut donner 100 points et impose les règles du
joker. La règle retenue est décrite dans les [instructions Hasbro](https://www.hasbro.com/common/instruct/yahtzee.pdf).

La programmation dynamique calcule l'espérance future selon les cases remplies,
le total supérieur plafonné à 63 et l'éligibilité au bonus Yahtzee. Elle
énumère les 252 résultats distincts de cinq dés et les 462 ensembles possibles
à conserver. L'action maximise l'espérance du score final, et non une garantie
de gagner chaque partie. La valeur de départ calculée est proche de 254,59,
cohérente avec l'étude de [Tom Verhoeff](https://www.researchgate.net/profile/Tom-Verhoeff/publication/255658521_How_to_Maximize_Your_Score_in_Solitaire_Yahtzee/links/5fe06743299bf140882f9ef6/How-to-Maximize-Your-Score-in-Solitaire-Yahtzee.pdf).

La comparaison utilise une seconde stratégie programmée, volontairement
simple, qui poursuit notamment les brelans et privilégie des gains immédiats.
Elle est une référence artificielle, **pas** une mesure des performances
humaines. Chaque stratégie utilise sa propre suite reproductible de dés ;
les parties ne sont pas appariées. Les résultats simulés comportent une
incertitude d'échantillonnage.

## Code tiers et licence

Les modules dans `vendor/yahtzee/` proviennent du dépôt
[jeeshofone/yahtzee](https://github.com/jeeshofone/yahtzee), commit
`5a2bf9a4ff6816ebe986de1e2eb897f2c85e0ccd`, auteur Will Laws. Ils sont
reproduits sans modification sous licence MIT, dont le texte et l'avis de
copyright figurent dans `vendor/LICENSE`. Ils sont utilisés pour les règles,
le solveur et les stratégies ; les scripts d'analyse et les figures sont
propres à ce projet.
