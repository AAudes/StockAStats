source("analyse_nba.R", encoding = "UTF-8")

creer_match_test <- function(game_id, score_final_domicile,
                             score_final_exterieur, saison = 2020L,
                             avec_prolongation = FALSE) {
  if (avec_prolongation) {
    periode <- c(1L, 2L, 3L, 4L, 4L, 5L)
    temps <- c(2880, 2160, 1440, 720, 0, -300)
    horloge <- c("12:00", "12:00", "0:00", "12:00", "0:00", "5:00")
    score_domicile <- c(0L, 10L, 20L, 30L, 40L,
                        score_final_domicile)
    score_exterieur <- c(0L, 8L, 18L, 30L, 40L,
                         score_final_exterieur)
  } else {
    periode <- c(1L, 2L, 3L, 4L, 4L)
    temps <- c(2880, 2160, 1440, 720, 0)
    horloge <- c("12:00", "12:00", "0:00", "12:00", "0:00")
    score_domicile <- c(0L, 10L, 20L, 30L, score_final_domicile)
    score_exterieur <- c(0L, 8L, 18L, 28L, score_final_exterieur)
  }
  data.frame(
    game_id = game_id,
    season = saison,
    season_type = 2L,
    game_play_number = seq_along(periode),
    period_number = periode,
    clock_display_value = horloge,
    home_score = score_domicile,
    away_score = score_exterieur,
    game_spread = 1.5,
    game_date = "2024-01-01",
    stringsAsFactors = FALSE
  )
}

pbp <- rbind(
  creer_match_test(1L, 101L, 99L, avec_prolongation = TRUE),
  creer_match_test(2L, 95L, 100L)
)
resultat <- construire_etats(pbp)
etats <- resultat$etats
temps_attendus <- sort(
  unique(c(seq(720, 60, by = -15), seq(60, 0, by = -5))),
  decreasing = TRUE
)

stopifnot(nrow(etats) == 2L * length(temps_attendus))
stopifnot(all(table(etats$game_id) == length(temps_attendus)))
stopifnot(all(etats$seconds_remaining[1:length(temps_attendus)] == temps_attendus))
stopifnot(all(etats$home_win[etats$game_id == "1"] == 1L))
stopifnot(all(etats$home_win[etats$game_id == "2"] == 0L))
stopifnot(all(etats$game_spread == 1.5))
stopifnot(nrow(resultat$exclusions) == 0L)
stopifnot(identical(horloge_en_secondes(c("12:00", "0:05", "invalide")),
                    c(720, 5, NA_real_)))

mesure <- evaluer_modele(
  data.frame(
    game_id = c("a", "a", "b", "b"),
    home_win = c(1L, 1L, 0L, 0L)
  ),
  c(0.9, 0.8, 0.1, 0.2),
  "test"
)
stopifnot(mesure$matchs == 2L)
stopifnot(mesure$etats == 4L)
stopifnot(mesure$brier > 0, mesure$brier < 0.1)

stopifnot(identical(
  etiquette_probabilite(c(0, 0.009, 0.01, 0.5, 0.99, 0.991, 1)),
  c("<1 %", "<1 %", "1 %", "50 %", "99 %", ">99 %", ">99 %")
))
stopifnot(inherits(try(etiquette_probabilite(1.1), silent = TRUE), "try-error"))

message("Tests NBA réussis.")
