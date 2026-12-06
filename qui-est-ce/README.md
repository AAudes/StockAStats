# Qui-est-ce ? stratégie de questions

Reprise de l'[article publié en 2019](https://stockastats.blogspot.com/2019/12/comment-battre-votre-neveu-qui-est-ce.html).
L'analyse compare quatre façons de réduire les 24 personnages du plateau
classique à partir des caractéristiques physiques publiées dans le billet.

## Reproduire

Installer R et `ggplot2`, puis lancer depuis ce dossier :

```sh
Rscript tests\test_qui_est_ce.R
Rscript analyse_qui_est_ce.R 10000 20261206
```

Le script écrit les distributions, les indicateurs, les comparaisons de
parties, la liste des répartitions simples et l'arbre des trois premières
questions dans `graphs/`, avec trois graphiques. Les simulations des méthodes 1
et 2 utilisent une graine fixe ; la méthode 3 évalue les 24 personnages.
Le générateur est fixé à Mersenne-Twister avec les méthodes d'inversion et de
rejet afin de rendre les tirages reproductibles sur les versions récentes de R.

## Modèle et limites

Les caractéristiques du fichier `data/personnages.csv` sont retranscrites du
tableau de l'article d'origine. Les cinq couleurs de cheveux sont modélisées
comme des questions oui/non distinctes, pour un total de 15 attributs.

La méthode 0 demande les noms un par un. La méthode 1 tire un attribut simple
au hasard ; la méthode 2 choisit l'attribut restant qui partage le plus
équitablement les personnages possibles. La méthode 3 autorise une question
combinant plusieurs attributs par un « ou » inclusif et choisit le partage le
plus équilibré. Les égalités de la méthode 3 sont départagées par le plus petit
nombre d'attributs, puis par un ordre fixe.

Il s'agit d'un modèle de questions, pas d'une simulation complète des règles
ou des comportements humains. Les règles et les plateaux varient selon les
éditions ; le nombre de questions ne prédit pas directement qui gagnera un
match en plusieurs manches. Le traitement des égalités et le calcul « premier
à cinq » du billet d'origine ne sont pas suffisamment définis pour reprendre
son estimation de victoire en match. Les questions combinées peuvent aussi
être moins naturelles à formuler que des questions simples. Aucune image de
personnage n'est reprise.
