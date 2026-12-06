source("analyse_friends.R")

donnees_test <- data.frame(
  speaker = c(
    "Monica Geller", "Chandler Bing", "Chandler Bing",
    "Monica Geller", "Chandler Bing", "Joey Tribbiani",
    "Monica Geller", "Ross Geller", "Phoebe Buffay",
    "Rachel Green", "Scene Directions", "Scene Directions"
  ),
  season = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1),
  episode = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 3, 3, 4),
  scene = c(1, 1, 1, 2, 2, 2, 1, 1, 1, 1, 1, 1),
  text = rep("synthetic test line", 12),
  stringsAsFactors = FALSE
)

resultat <- calculer_relations(donnees_test)
stopifnot(nrow(resultat$presence) == 5)
stopifnot(resultat$scenes_personnage[["Monica"]] == 3)
stopifnot(resultat$scenes_personnage[["Chandler"]] == 2)

paire <- resultat$paires[
  resultat$paires$personnage_1 == "Monica" &
    resultat$paires$personnage_2 == "Chandler", ]
stopifnot(paire$scenes_communes == 2)
stopifnot(paire$scenes_a_deux == 1)
stopifnot(abs(paire$indice_jaccard - 2 / 3) < 1e-12)
stopifnot(resultat$personnages$scenes_avec_replique[
  resultat$personnages$personnage == "Monica"
] == 3)

trio <- resultat$trios[resultat$trios$personnages == "Monica – Chandler – Joey", ]
stopifnot(trio$scenes_a_trois == 1)
stopifnot(resultat$indicateurs$valeur[1] == 5)
stopifnot(resultat$indicateurs$valeur[2] == 4)
stopifnot(resultat$indicateurs$valeur[3] == 1)
stopifnot(resultat$indicateurs$valeur[4] == 2)

attend_erreur <- function(expr) {
  erreur <- tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
  if (!erreur) stop("Une entrée invalide aurait dû produire une erreur.")
}
attend_erreur(calculer_relations(data.frame(speaker = "Monica Geller")))
attend_erreur(calculer_relations(data.frame(
  speaker = character(), season = integer(), episode = integer(), scene = integer()
)))
message("Tests des cooccurrences Friends réussis.")
