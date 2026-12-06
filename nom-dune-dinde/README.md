# Nom d'une dinde

Une sélection de mots pour la dinde, leurs références et une carte indicative des langues recensées par territoire. Les flèches représentent des rapprochements étymologiques, **pas** des trajets commerciaux.

## Reproduire

Depuis ce répertoire, avec R et les paquets `sf`, `ggplot2` et `jsonlite` :

```sh
Rscript tests/test_dinde.R
Rscript analyse_dinde.R
```

Le script lit les données locales et écrit les deux PNG, `graphs/pays-langues.csv` et `graphs/diagnostic-geo.csv`. Il ne télécharge rien. `data/mots.csv` contient les formes, leurs sources et leur catégorie ; `data/renvois.csv` fournit les exemples du graphique. Les noms non latins sont accompagnés d'une translittération. La sélection est illustrative, pas représentative.

## Méthode et limites

On croise les codes des langues du référentiel `countries.json` et ceux du lexique. Pour chaque catégorie, on colore un polygone quand au moins une langue associée à son code territorial apparaît dans la sélection. Un territoire peut donc apparaître dans plusieurs panneaux. Le gris signifie seulement qu'aucune correspondance n'a été trouvée pour ce panneau, pas qu'une langue est absente. La catégorie « Autres références » réunit des motifs différents, y compris le Rûm historique, qui ne se réduit pas à un État actuel.

Le référentiel recense des langues présentées comme officielles, mais comporte des omissions et des erreurs : pour l'Autriche, il indique notamment `bar` et non `deu`. Aucune correction manuelle n'est appliquée. Les langues pratiquées localement et les variantes ne sont pas toutes représentées, et une langue attribuée à un territoire n'est pas nécessairement utilisée partout sur celui-ci. Le code `zho` recouvre le chinois en général : la forme mandarine du lexique reste consultable mais n'est pas associée aux territoires.

Le fond 1:110m comprend 176 polygones hors Antarctique, dont 173 ont un code correspondant au référentiel ; le Kosovo, Chypre du Nord et le Somaliland n'ont pas de code utilisable ici. Sur les 250 entrées du référentiel, 77 ne sont pas représentées par un polygone correspondant. Le fichier `diagnostic-geo.csv` détaille ces cas ; notamment de petites îles sont absentes du fond. Les délimitations et appellations ne sont pas une prise de position politique.

Le regroupement « Inde » inclut aussi le terme historique « Indes » ; celui-ci ne correspond pas nécessairement à l'Inde actuelle. Pour *peru*, le lien au Pérou est hypothétique. Pour le hindi *pīrū*, l'emprunt au portugais est lui-même concurrencé par une autre hypothèse : le lien avec le Pérou est donc doublement incertain.

## Sources et licences

- [mledoze/countries, instantané du commit 5d15c0ff8c87ef2f1f8e944093522d4b2de2dd5b](https://github.com/mledoze/countries/tree/5d15c0ff8c87ef2f1f8e944093522d4b2de2dd5b), licence [ODbL 1.0](https://opendatacommons.org/licenses/odbl/1-0/). Le fichier `countries.json` est l'instantané d'origine ; `pays-langues.csv` est une base dérivée publiée sous la même licence.
- [Natural Earth](https://www.naturalearthdata.com/), fond géographique 1:110m, domaine public ; extraction sans l'Antarctique.
- Les sources linguistiques mot par mot figurent dans `data/mots.csv`. Voir aussi l'[article](https://stockastats.github.io/articles/nom-dune-dinde/) pour les précautions d'interprétation et la source sur l'origine de l'oiseau.
