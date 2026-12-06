source("analyse_qui_est_ce.R", encoding = "UTF-8")

personnages <- lire_personnages()
questions <- construire_questions(personnages)
stopifnot(nrow(personnages) == 24L, ncol(questions) == 15L)
stopifnot(!anyDuplicated(personnages$personnage), !anyDuplicated(questions))
stopifnot(all(colSums(questions) <= 5L))
stopifnot(sum(personnages$cheveux == "marron") == 4L)
stopifnot(sum(personnages$barbe == "oui") == 4L)

questions_simples <- tableau_questions_simples(questions)
stopifnot(nrow(questions_simples) == 15L)
stopifnot(sum(questions_simples$oui == 5L) == 13L,
          sum(questions_simples$oui == 4L) == 2L)
stopifnot(all(questions_simples$oui + questions_simples$non == 24L))

reference <- distribution_questions(seq_len(24L), noms_methodes[1])
stopifnot(abs(sum(reference$questions * reference$proportion) - 12.5) < 1e-12)

set.seed(123)
aleatoire <- simuler_partie(1L, questions, "aleatoire")
set.seed(123)
aleatoire_rejoue <- simuler_partie(1L, questions, "aleatoire")
stopifnot(identical(aleatoire, aleatoire_rejoue), aleatoire >= 1L)
stopifnot(simuler_partie(1L, questions, "equilibree") >= 1L)

combinee <- simuler_methode_combinee(questions)
stopifnot(length(combinee) == 24L, all(combinee >= 1L),
          all(combinee <= ncol(questions)))
arbre <- construire_arbre_decision(questions)
stopifnot(sum(arbre$noeuds$type == "question") == 7L,
          sum(arbre$noeuds$type == "reste") == 8L)
stopifnot(setequal(
  arbre$branches$candidats[arbre$branches$de == "racine"],
  c(12L, 12L)
))
for (niveau in 0:2) {
  id_noeuds <- arbre$noeuds$id[arbre$noeuds$niveau == niveau]
  tailles <- lapply(id_noeuds, function(id) {
    arbre$branches$candidats[arbre$branches$de == id]
  })
  attendues <- c(12L, 6L, 3L)[niveau + 1L]
  stopifnot(all(vapply(
    tailles, function(x) identical(sort(x), rep(attendues, 2L)), logical(1)
  )))
}
stopifnot(inherits(graphe_arbre_decision(arbre), "ggplot"))

set.seed(42)
premier <- analyser(100L, 20261206L)
second <- analyser(100L, 20261206L)
stopifnot(identical(premier, second))
stopifnot(all(abs(rowSums(as.matrix(premier$matchs[, c("victoire", "nul", "defaite")])) - 1) < 1e-12))
stopifnot(all(premier$matchs$victoire > 0),
          all(premier$matchs$defaite > 0),
          all(premier$matchs$nul > 0))
stopifnot(nrow(premier$questions_simples) == 15L,
          identical(premier$arbre$noeuds, arbre$noeuds))

message("Tests des personnages, des stratégies et des simulations réussis.")
