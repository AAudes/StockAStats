# Les générations de députés

Reprise de l'[article de 2021](https://stockastats.blogspot.com/2021/03/quelles-generations-de-deputes-ont.html),
pour les dix-sept législatures de la Ve République, avec une répartition par
décennie de naissance et un indicateur d'âge.

## Reproduire les graphiques

Installer R et les packages nécessaires :

```r
install.packages(c("dplyr", "ggplot2", "scales", "ragg", "rvest", "jsonlite"))
```

Depuis ce dossier :

```sh
Rscript tests/test_deputes.R
Rscript analyse_deputes.R
```

Ces commandes utilisent les données figées dans `data/` et fonctionnent hors
ligne. Les figures et les tableaux agrégés sont produits dans `graphs/`.
Pour télécharger à nouveau les données et remplacer l'instantané :

```sh
Rscript collecter_donnees.R
Rscript analyse_deputes.R
```

La collecte lit les pages Sycomore et télécharge l'archive JSON de l'Assemblée ;
elle nécessite une connexion et les résultats peuvent changer si les données
ou la structure des pages sont modifiées. L'archive est extraite dans un
répertoire temporaire puis supprimée.

## Sources

- Législatures I à XV : listes historiques
  [Sycomore](https://www2.assemblee-nationale.fr/sycomore/liste/48)
  de l'Assemblée nationale, une page par législature (identifiants de pages
  48 à 62). La page 63 sert aussi à relever le début de la XVIe législature.
- Législatures XVI et XVII : archive JSON
  [Historique des députés](https://data.assemblee-nationale.fr/acteurs/historique-des-deputes)
  de l'Assemblée nationale, sous [licence ouverte](https://data.assemblee-nationale.fr/licence-ouverte-open-licence).
  Nous retenons les mandats `ASSEMBLEE` avec une date de prise de fonction
  renseignée et non postérieure au jour de collecte ; les mandats multiples
  d'une même personne sont regroupés par législature.

L'instantané a été téléchargé le **5 décembre 2026**. Lors de la vérification
de la XVIe législature, les deux sources recensent chacune 618 personnes, mais
une date de naissance diffère : la liste Sycomore indique 1971 pour
Anne-Sophie Frigout, tandis que le fichier individuel et sa
[fiche parlementaire](https://www.assemblee-nationale.fr/dyn/deputes/PA794286)
indiquent 1991. Nous retenons les données individuelles pour les deux
législatures récentes. Ce contrôle ne garantit pas l'absence d'autres erreurs.

`data/deputes.csv` conserve uniquement la législature, l'identifiant public,
la date de naissance et la source ; `data/legislatures.csv` donne les dates de
référence et `data/date-collecte.txt` la date d'extraction.

## Méthode et limites

Chaque personne est comptée **une fois par législature où elle a siégé**, y
compris les remplaçants, quelle que soit sa durée de présence. Ce sont donc
des personnes ayant siégé au cours de la législature, et non les occupants
simultanés des 577 sièges. La XVIIe législature est encore en cours à la date
de collecte : elle peut accueillir de nouvelles personnes.

Les parts par décennie utilisent les seules dates de naissance renseignées.
Trois dates manquent dans les 657 entrées de la XIe législature ; les autres
sont renseignées dans notre instantané. Le découpage en décennies est un choix
descriptif, pas une définition sociologique des générations. Les petites
parts ne sont pas chiffrées sur la figure.

L'**âge de référence** est l'âge en années révolues à la date de début de la
législature, calculé pour toutes les personnes qui y ont siégé, y compris
celles arrivées plus tard. Il s'agit donc, pour ces dernières, d'un calcul
rétroactif : la médiane ne décrit pas l'âge des seuls députés en fonction à
cette date, ni leur âge durant tout leur mandat. La référence du 8 juillet
2024 pour la XVIIe correspond au début des mandats issus du second tour, non à
la première séance du 18 juillet. Les résultats décrivent les données retenues
et non les opinions ou la représentativité de chaque groupe d'âge.
