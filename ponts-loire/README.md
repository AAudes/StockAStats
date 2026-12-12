# Franchir la Loire en voiture : premier essai

Essai exploratoire entre les centres de Couëron et du Pellerin. Deux trajets sont calculés
en imposant successivement un passage par le pont de Cheviré et par celui de Saint-Nazaire.
Le programme refuse tout itinéraire contenant une étape qui n'est pas en voiture, notamment
un bac. Il vérifie également le raccordement des points au réseau.

Depuis ce répertoire, avec R et les packages `curl`, `jsonlite`, `sf`, `ggplot2`,
`rvest`, `xml2` et `png` :

```sh
Rscript test_analyse.R
Rscript inventaire.R
Rscript analyse.R
Rscript controle_ign.R
Rscript couverture_rhone.R
Rscript verification_rhone.R
Rscript cartes.R
```

Le calcul nécessite une connexion et utilise le serveur public de démonstration OSRM,
qui fournit un itinéraire optimisé pour chaque passage imposé. Les résultats, le tracé
GeoJSON et une carte schématique sont écrits dans `resultats/`. Les données de routage
peuvent évoluer ; lorsque le serveur ne précise pas leur date, celle-ci reste vide.

Les centres utilisés proviennent de [Nominatim/OpenStreetMap](https://nominatim.openstreetmap.org/),
et les points sur les ponts de leur position géographique. Le serveur recale chaque point
sur une route proche. La date de consultation est enregistrée en UTC.
L'itinéraire le plus rapide n'est pas nécessairement le plus court. Les durées sont des
estimations sans trafic en temps réel. Un passage imposé n'établit pas à lui seul que le
trajet est optimal parmi tous les itinéraires routiers possibles. Ce premier essai ne
constitue ni un inventaire exhaustif des ponts de la Loire ni un classement des détours.

Données cartographiques et itinéraires : © les contributeurs d'OpenStreetMap, ODbL.

## Repérage exploratoire des ponts

`inventaire.R` lit les listes Wikipédia des ponts sur la
[Loire](https://fr.wikipedia.org/wiki/Liste_des_ponts_sur_la_Loire),
la [Seine](https://fr.wikipedia.org/wiki/Liste_des_ponts_sur_la_Seine) et le
[Rhône](https://fr.wikipedia.org/wiki/Liste_des_ponts_sur_le_Rh%C3%B4ne).
Il enregistre les ouvrages géolocalisés, puis repère ceux dont la voie commence par un numéro
de route A, N ou D. Il calcule la distance **à vol d'oiseau**, en Lambert-93, entre deux
ouvrages successifs ainsi sélectionnés, dans l'ordre de la liste.

Ce tri ne démontre ni l'absence de pont intermédiaire ni l'accessibilité en voiture :
les voies sans numéro sont ignorées, la liste peut être incomplète ou décrire des ouvrages
anciens, et plusieurs bras peuvent se superposer, notamment à Nantes. Les grands écarts
ne sont donc que des candidats à vérifier, pas un classement des vraies distances sans pont.
La distance calculée ne suit pas le lit du fleuve. Les données factuelles sont issues de la
liste Wikipédia consultée au moment de l'exécution.

La liste du Rhône comprend la Suisse et la France et est ordonnée d'amont en aval,
contrairement aux deux autres. Très peu de ses ouvrages sont géolocalisés dans le
tableau source : elle ne permet pas de comparaison fiable des espacements à ce stade.
`couverture-inventaires.csv` permet de constater les différences de couverture ; les
chiffres ne constituent pas une estimation du nombre réel de ponts.

`cartes.R` télécharge et conserve dans `resultats/` des fonds Plan IGN (WMS, CRS:84),
puis superpose les inventaires de la Loire et de la Seine et les itinéraires enregistrés.
Pour rafraîchir un fond,
supprimer uniquement le fichier concerné dans `resultats/`. Les points de l'inventaire
incluent aussi des ouvrages non routiers ; la couleur indique uniquement si la source
mentionne un numéro de route.

`controle_ign.R` interroge le WFS de la [BD TOPO IGN](https://geoservices.ign.fr/bdtopo)
sur deux rectangles : Sully–Gien et une portion du Rhône aval. Il sélectionne les tronçons
hydrographiques par code BD CARTHAGE, puis les routes en service dont la position par
rapport au sol vaut 1. Leurs intersections géométriques constituent des candidats ; le
champ d'accès voiture est conservé. La date de consultation est enregistrée en UTC.
Le script refuse les réponses WFS tronquées. Les tronçons peuvent représenter plusieurs
parties d'un même pont. La méthode ne garantit pas de trouver tous les passages : codes
hydrographiques différents, bras, routes non codées en surélévation, ouvrages décalés ou
informations d'accès insuffisantes peuvent notamment conduire à des omissions. Elle ne
prouve donc pas l'absence de pont entre deux ouvrages.

`couverture_rhone.R` applique cette sélection sur une emprise autour du Rhône, de
la région genevoise à la Méditerranée. L'emprise n'est pas une frontière nationale
et ne couvre pas l'ensemble du Rhône suisse. Une grille de 30 km est limitée aux
mailles intersectant les lignes d'eau retenues ; les routes téléchargées avec marge
sont dédupliquées par identifiant avant leur croisement avec l'hydrographie. Le cache
`resultats/cache-rhone-ign-v2/` associe chaque réponse à l'URL exacte de sa requête
et conserve la date de téléchargement. Pour renouveler la collecte, utiliser un
nouveau répertoire de cache ; un cache ne correspondant pas à la requête est refusé.
Les résultats sont des tronçons, non des ponts uniques ; ils restent incomplets et
peuvent ne concerner qu'un bras.

`verification_rhone.R` compare les intersections détectées à deux repères de ponts
routiers : le pont du Teil (coordonnées Nominatim/OpenStreetMap) et le
[pont de la Guillotière](https://fr.wikipedia.org/wiki/Pont_de_la_Guilloti%C3%A8re).
Il exige, pour chaque nom dans la BD TOPO, un croisement indiqué en accès libre à
moins de 100 m du repère. Ce contrôle ponctuel ne démontre pas l'exhaustivité.
