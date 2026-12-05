source("analyse_boggle.R")
compilateur()

grille <- c("C", "A", "T", "X", "X", "R", "X", "X",
            "QU", "A", "I", "X", "X", "X", "X", "X")
mots <- c("CAT", "CAR", "TAC", "CACA", "QUAI", "QUA", "QUART", "QAT", "XXX")
trouves <- resoudre_cpp(grille, mots)
stopifnot(setequal(trouves, c("CAT", "CAR", "TAC", "QUAI", "QUA", "QUART", "XXX")),
          !anyDuplicated(trouves), score_mots(trouves) == 8L)
stopifnot(setequal(resoudre_cpp(rep("A", 16), c("AAA", "AAAA", paste(rep("A", 17), collapse = ""))),
                   c("AAA", "AAAA")))
mot_qu <- paste(rep("QU", 9), collapse = "")
stopifnot(identical(resoudre_cpp(c(rep("QU", 9), rep("X", 7)), mot_qu), mot_qu))
stopifnot(isTRUE(all.equal(distribution_e(c("EABCDE", "AAAAAA"))$probabilite_exacte,
                           c(2 / 3, 1 / 3, 0))))

existe <- function(mot, cases) {
  chercher <- function(position, reste, utilises) {
    valeur <- cases[position]
    if (!startsWith(reste, valeur)) return(FALSE)
    reste <- substring(reste, nchar(valeur) + 1)
    if (!nzchar(reste)) return(TRUE)
    ligne <- (position - 1L) %/% 4L
    colonne <- (position - 1L) %% 4L
    candidats <- setdiff(seq_len(16), c(utilises, position))
    lignes <- (candidats - 1L) %/% 4L
    colonnes <- (candidats - 1L) %% 4L
    candidats <- candidats[abs(lignes - ligne) <= 1 & abs(colonnes - colonne) <= 1]
    any(vapply(candidats, function(i) chercher(i, reste, c(utilises, position)), logical(1)))
  }
  any(vapply(seq_len(16), function(i) chercher(i, mot, integer()), logical(1)))
}
set.seed(42)
for (i in 1:15) {
  cases <- sample(c("A", "C", "I", "R", "T", "QU", "X"), 16, replace = TRUE)
  reference <- mots[vapply(mots, existe, logical(1), cases = cases)]
  stopifnot(setequal(resoudre_cpp(cases, mots), reference))
}

RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(123)
premier <- simuler_cpp(mots, des_internationaux, 100L)
set.seed(123)
second <- simuler_cpp(mots, des_internationaux, 100L)
stopifnot(identical(premier, second),
          all(premier$scores$nombre_e <= 12),
          score_mots(premier$meilleurs_mots) == max(premier$scores$score),
          setequal(resoudre_cpp(premier$meilleure_grille, mots), premier$meilleurs_mots))
message("Tests du solveur et des simulations réussis.")
