# Monopoly : prototype de simulation

Prototype exploratoire **non validé pour publication**. Son but est d'étudier
les plafonds de trois maisons, quatre maisons et hôtels, avec et sans échanges
entre joueurs. Il ne démontre ni une stratégie optimale ni un taux de victoire
réel.

## Vérification

Avec R, depuis ce répertoire :

```sh
Rscript tests/test_simulation.R
Rscript experimenter.R 3 sans 400
Rscript experimenter.R 4 sans 400
Rscript experimenter.R 5 sans 400
Rscript experimenter.R 3 avec 400
Rscript experimenter.R 4 avec 400
Rscript experimenter.R 5 avec 400
Rscript graphiques.R
```

Chaque commande `experimenter.R` produit deux fichiers de 400 parties, avec
32 et 1 000 maisons respectivement ; elle refuse d'écraser les résultats.
Le stock de 1 000 est un scénario hypothétique destiné à éclairer l'effet de
la pénurie, pas une règle officielle. Les calculs peuvent durer plusieurs
minutes. Les fichiers de simulation sont dans `resultats/`, ignoré par Git ;
les résumés et figures sont dans `graphs/`.

Le code représente les prix et loyers du plateau classique, deux dés, les
enchères des terrains refusés, les hypothèques, les constructions réparties
équitablement, les faillites, la prison et les cartes. Les tests couvrent
certains cas et invariants, mais **pas encore l'ensemble des règles**.

## Choix provisoires

- Quatre joueurs. Un joueur étudié adopte un plafond de 3 ou 4 maisons ou
  l'hôtel ; les trois autres sont plafonnés à 3 maisons. Le siège du joueur
  étudié tourne de façon équilibrée. Chacun essaie d'acheter et de construire
  en conservant une réserve de 200 ; les offres aux enchères ne dépassent
  ni le prix affiché ni l'argent disponible après cette réserve.
- Dans le scénario avec échanges, deux joueurs échangent un terrain chacun,
  sans paiement supplémentaire, uniquement si chaque terrain complète
  immédiatement une couleur de son nouveau propriétaire. Les deux couleurs
  doivent être sans hypothèque ni construction. Les opportunités sont
  examinées dans un ordre fixe à la fin de chaque tour. Cette règle très
  restrictive ne représente pas toutes les négociations humaines.
- Les joueurs essaient de sortir par un double, sauf s'ils possèdent une carte
  de sortie ; ils paient au plus tard au troisième essai.
- Les constructions et levées d'hypothèque sont décidées seulement au début
  du tour, et les couleurs sont examinées dans l'ordre du plateau. Les règles
  permettent davantage de souplesse ; les ventes de bâtiments sont ici
  simplifiées par liquidation de la couleur entière.
- Quand plusieurs joueurs ont la même offre maximale pour un terrain, la
  priorité suit l'ordre à partir du joueur concerné. Les enchères de
  bâtiments sont absentes : la demande n'est examinée qu'au tour du joueur.
- Les effets des cartes sont adaptés des effets de l'édition américaine
  2025 documentée ci-dessous, transposés aux cases correspondantes du plateau
  français. Ils ne prétendent pas reproduire une édition française précise.
  Les cartes ne sont pas reproduites textuellement.
- En cas de faillite, les cartes de sortie de prison sont remises à leur
  paquet, y compris si le créancier est un joueur. Les règles peuvent au
  contraire prévoir leur transfert au créancier.
- Les parties non terminées après 1 000 tours de table sont signalées. Les
  graphiques de victoires portent sur les victoires *avant cette limite* :
  une partie inachevée n'est pas assimilée à une défaite finale. Les barres
  d'incertitude sont des intervalles de Wilson à 95 % pour cet indicateur,
  et ne corrigent pas les différences entre le modèle et une vraie partie.

Une première exploration, sur 100 parties avec la graine 2026 et un plafond
de 1 000 tours, en a terminé 37 ; 48 ont comporté des constructions et 11
au moins une tentative de construction bloquée par le manque de maisons.
Ces chiffres sont **un diagnostic préliminaire de ce prototype**, pas une estimation
fiable de parties réelles. En particulier, l'absence d'échanges peut laisser
les groupes de couleurs partagés entre joueurs pendant longtemps.

## Références

- [Règles Hasbro, version française](https://www.hasbro.com/common/instruct/Monopoly%28French%29.pdf).
- [Effets des cartes de l'édition américaine 2025](https://monopolyclub.com/rules/classic/chance-community-chest-cards).
- [Contraintes de construction et analyse des trois maisons](https://monopolyclub.com/strategy/house-building-strategy).
- [Noms et prix du plateau français](https://monopolyclub.com/editions/france).
