# Le soleil se couche-t-il partout ?

Une expérience géographique sur les lieux français, britanniques et
américains. Le code calcule la hauteur du soleil chaque minute en 2025 sur
36 points de référence, puis compte les lieux où le jour est levé.

## Reproduire

Installer R et les packages `ggplot2`, `sf`, `rnaturalearth` et
`rnaturalearthdata`. Depuis ce dossier :

```sh
Rscript tests/test_soleil.R
Rscript analyse_soleil.R
```

Le calcul et les figures sont produits à partir de `data/lieux.csv`. Les
résultats, profils de quatre dates, minima quotidiens et graphiques sont
enregistrés dans `graphs/`. Les coordonnées sont des points de référence
arrondis au millième de degré, pas des frontières ou des zones éclairées.

## Méthode et limites

La position solaire suit les équations approchées de la
[NOAA](https://gml.noaa.gov/grad/solcalc/solareqns.PDF) : année fractionnaire,
équation du temps, déclinaison et angle horaire calculés à l'instant UTC. La
hauteur est géométrique : le jour commence lorsque le centre solaire dépasse
−0,833°, seuil conventionnel approximant la réfraction et le rayon du Soleil.
Le relief, les conditions météorologiques et la réfraction réelle ne sont pas
modélisés. Les tests comparent notamment les levers et couchers à Papeete et à
Londres le 21 juin 2025 avec les tables de
[Papeete](https://www.sunrise-and-sunset.com/en/sun/french-polynesia/papeete/2025)
et [Londres](https://www.sunrise-and-sunset.com/en/sun/united-kingdom/london/2025/june/21),
avec une tolérance de 8 minutes pour l'approximation et les coordonnées arrondies.

Les 12 points français couvrent la métropole et les 11 collectivités et
territoires d'outre-mer habités retenus. Les 15 points britanniques incluent
trois points dans Sainte-Hélène, Ascension et Tristan da Cunha, ainsi que la
base de Diego Garcia dans l'archipel des Chagos. Les neuf points américains
sont un échantillon comprenant les cinq territoires insulaires habités et
quatre villes dans les États ; ils ne représentent pas tous les États, côtes
ou îles. Les points sont des approximations et certaines îles n'apparaissent
pas à l'échelle du fond de carte Natural Earth 1:110m. Les superficies ne
sont pas calculées.

Le traitement des Chagos est présenté explicitement comme un **scénario**
d'administration, pas comme une prise de position sur leur souveraineté. Le
[traité signé en 2025](https://commonslibrary.parliament.uk/research-briefings/cbp-10512/)
reconnaît la souveraineté mauricienne mais n'est pas encore entré en vigueur
selon la source ; les Chagossiens ont été déplacés. Un second scénario exclut
Diego Garcia.

Le résultat est propre aux points choisis et à 2025. Un point éclairé prouve
seulement, dans le modèle, que ce point est éclairé : un zéro ne prouve pas
que l'ensemble d'un pays et de ses îles est dans la nuit. L'échantillonnage
minute par minute peut manquer des interruptions plus courtes et l'approximation
solaire ne garantit pas une précision à la minute.

Les découpages géographiques et le choix des points ne constituent pas une
prise de position sur les frontières ou les revendications territoriales.
Fond de carte : [Natural Earth](https://www.naturalearthdata.com/), domaine
public.
