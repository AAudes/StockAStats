# Influence du clignotant

Reprise de l'[expérience publiée en avril 2020](https://stockastats.blogspot.com/2020/04/votre-conduite-influence-t-elle-les.html).
L'auteur avait observé le comportement du véhicule qui le suivait selon qu'il
actionnait ou non son propre clignotant à un carrefour.

## Reproduire

Installer R et `ggplot2`, puis lancer depuis ce dossier :

```sh
Rscript tests/test_clignotant.R
Rscript analyse_clignotant.R
```

Le billet d'origine publie les effectifs agrégés : 52 et 48 observations quand
l'auteur ne signalait pas, 36 et 64 quand il signalait. Les 200 observations
ont été conservées dans `data/tableau_2x2.csv`. Les observations individuelles
n'étant plus disponibles, le script ne peut pas vérifier l'ordre de
randomisation, les dates ni les exclusions détaillées.

Le script calcule les taux, leurs intervalles binomiaux exacts à 95 %, la
différence de proportions et un test bilatéral sans correction de continuité.
Il calcule aussi le test unilatéral dans le sens « le signal du premier
conducteur augmente le taux de signalisation du suivant » : c'est cette
convention qui reproduit la p-value proche de 0,011 citée dans le billet. La
valeur bilatérale est proche de 0,023.

Il génère aussi un schéma simplifié du carrefour et des deux phases de feux dans
`graphs/schema-carrefour.png`.

Les résultats concernent un seul carrefour et les hypothèses du protocole
original. Ils ne démontrent pas que le même effet se produirait ailleurs et ne
permettent pas d'affirmer que des personnes précises ont été « influencées ».
Il s'agit d'une réanalyse rétrospective : ne pas reproduire l'expérience en
négligeant la sécurité routière ou l'usage requis des clignotants.

## Sources

- Données agrégées et description du protocole : [Stock à Stats, 12 avril 2020](https://stockastats.blogspot.com/2020/04/votre-conduite-influence-t-elle-les.html).
- Seuls les comptes agrégés sont enregistrés dans ce dépôt ; aucune donnée
  permettant d'identifier les conducteurs n'est disponible.
