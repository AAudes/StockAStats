source("analyse_clignotant.R", encoding = "UTF-8")

comptages <- lire_effectifs(file.path("data", "tableau_2x2.csv"))
resultats <- calculer_resultats(comptages)

stopifnot(sum(resultats$tableau) == 200L)
stopifnot(resultats$frequences$signal_suiveur[1] == 48L)
stopifnot(resultats$frequences$signal_suiveur[2] == 64L)
stopifnot(all(resultats$frequences$total == 100L))
stopifnot(abs(resultats$effet$difference_points - 16) < 1e-12)
stopifnot(abs(resultats$effet$p_bilaterale - 0.02265) < 0.0001)
stopifnot(abs(resultats$effet$p_unilaterale - 0.01133) < 0.0001)
stopifnot(resultats$effet$ic95_inferieur_points < 16,
          resultats$effet$ic95_superieur_points > 16)
stopifnot(inherits(graphique_schema_carrefour(), "ggplot"))

attend_erreur <- function(expr) {
  erreur <- tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
  if (!erreur) stop("Une entrée invalide aurait dû produire une erreur.")
}

attend_erreur(valider_effectifs(comptages[-1, ]))
negatifs <- comptages
negatifs$effectif[1] <- -1
attend_erreur(valider_effectifs(negatifs))
duplicates <- rbind(comptages, comptages[1, ])
attend_erreur(valider_effectifs(duplicates))
attend_erreur(calculer_resultats(transform(comptages, effectif = 0)))

message("Tests du tableau et des proportions réussis.")
