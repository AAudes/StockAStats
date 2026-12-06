# Réchauffement climatique

Reprise actualisée de l'[article Blogspot de 2019](https://stockastats.blogspot.com/2019/07/rechauffement-climatique.html).

## Reproduire

Installer R et `ggplot2`, puis, depuis ce dossier :

```sh
Rscript tests/test_climat.R
Rscript analyse_climat.R
```

Le script télécharge les fichiers publics de NASA GISTEMP et les séries LSH
de Météo-France, puis crée les graphiques et CSV dans `graphs/`. Les archives
brutes sont mises en cache dans `data/raw/` et ne sont pas nécessaires au dépôt.

## Méthode

- **Monde** : anomalies annuelles de température terre-océan de NASA GISTEMP
  v4, calculées à partir des 12 moyennes mensuelles.
- **France métropolitaine** : séries mensuelles homogénéisées de températures
  minimales et maximales de Météo-France. Les deux séries sont appariées par
  station ; les années avec moins de dix mois appariés sont écartées.
- Seules les observations marquées `Q_HOM = 1` sont retenues. Une moyenne
  annuelle est calculée par station, puis chaque station est ramenée à son
  anomalie par rapport à sa normale 1991-2020. Les anomalies sont moyennées
  dans des mailles de 1° et pondérées par le cosinus de la latitude. Une année
  n'est affichée que si au moins 75 % des mailles du réseau ont des données.
- Dans les fichiers de station, `Q_HOM = 1` identifie la période homogénéisée ;
  les extensions ultérieures marquées `Q_HOM = 0` sont non homogénéisées et
  exclues.
- Les deux séries sont exprimées par rapport à 1991-2020. Le graphique ajoute
  une moyenne mobile centrée sur 11 ans pour faire ressortir la tendance sans
  masquer la variabilité annuelle.

La série française est un **indice exploratoire du réseau de stations**, pas
l'indicateur national officiel de Météo-France : le nombre et l'emplacement des
stations, la maille choisie et la pondération influencent le résultat. Les
fichiers LSH contiennent des prolongements récents non homogénéisés ; ils sont
écartés par le filtre `Q_HOM = 1`. Dans la version consultée, les dernières
valeurs retenues vont jusqu'en 2022, même si les fichiers contiennent des mois
ultérieurs.
Pour l'estimation nationale plus récente, voir la synthèse de
[Météo-France](https://meteofrance.com/changement-climatique/comment-le-climat-de-la-france-a-t-il-evolue-depuis-1900).

Les résultats mondiaux et français proviennent de jeux de données différents ;
les comparer donne un ordre de grandeur, pas une mesure parfaitement
homogène. Ces séries montrent l'évolution des températures, mais ne suffisent
pas à elles seules à attribuer les causes du réchauffement.

## Sources et licences

- NASA Goddard Institute for Space Studies, [GISTEMP v4](https://data.giss.nasa.gov/gistemp/),
  anomalies globales mensuelles mises à jour par la NASA.
- Météo-France, [Longues Séries Homogénéisées](https://www.data.gouv.fr/datasets/donnees-changement-climatique-lsh-longues-series-homogeneisees),
  Licence Ouverte / Open Licence 2.0.
- Source de l'article initial : [Stock à Stats, 21 juillet 2019](https://stockastats.blogspot.com/2019/07/rechauffement-climatique.html).

Météo-France indique une hausse d'environ 2,2 °C sur 2016-2025 par rapport au
début du XXe siècle dans sa synthèse publiée en décembre 2026. Cette estimation
officielle porte sur une autre série et une autre période que le calcul
exploratoire présenté ici.
