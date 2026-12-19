source("simulation.R", encoding = "UTF-8")
set.seed(42)
e <- creer_partie()
stopifnot(e$maisons == 32, e$hotels == 12, length(e$sortie) == 4)
e$proprietaire[cases_groupe(4) + 1] <- 1
stopifnot(groupe_complet(e, 1, 4), loyer_case(e, 16, 7) == 28)
construire(e, 1)
stopifnot(all(e$niveau[cases_groupe(4) + 1] == 3), e$maisons == 23,
          loyer_case(e, 16, 7) == 550)
verifier_partie(e)

e <- creer_partie(c(5, 3, 3, 3))
e$proprietaire[cases_groupe(4) + 1] <- 1
e$argent[1] <- 2000
construire(e, 1)
stopifnot(all(e$niveau[cases_groupe(4) + 1] == 5),
          e$maisons == 32, e$hotels == 9)
verifier_partie(e)

e <- creer_partie()
e$proprietaire[c(5, 15) + 1] <- 2
stopifnot(loyer_case(e, 5, 7) == 50, loyer_case(e, 5, 7, "gare") == 100)
e$hypotheque[6] <- TRUE
stopifnot(loyer_case(e, 5, 7) == 0)
e$argent[2] <- 1000
construire(e, 2)
stopifnot(!e$hypotheque[6], e$argent[2] == 890)

e <- creer_partie()
e$argent[1] <- 0
e$sortie[[1]] <- "chance"
e$chance <- e$chance[e$chance != 9]
regler(e, 1, 100)
stopifnot(!e$actif[1], length(e$sortie) == 4, tail(e$chance, 1) == 9)
verifier_partie(e)

e <- creer_partie()
e$proprietaire[c(1, 9) + 1] <- 1
e$proprietaire[c(3, 6) + 1] <- 2
echanger(e, 1)
stopifnot(!groupe_complet(e, 1, 1), !groupe_complet(e, 2, 2),
          e$echanges == 0)
e$proprietaire[c(8, 9) + 1] <- 2
e$proprietaire[6 + 1] <- 1
echanger(e, 1)
stopifnot(groupe_complet(e, 1, 1), groupe_complet(e, 2, 2),
          e$echanges == 1)
verifier_partie(e)

set.seed(2026)
for (i in seq_len(25)) jouer(c(3L, 4L, 5L)[1L + (i %% 3L)],
                             max_tours = 300L, verifier = TRUE,
                             siege = 1L + (i %% 4L), echanges = i %% 2L == 0L)
cat("Tests du prototype : OK\n")
