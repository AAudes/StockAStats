seasons <- 2002:2025
directory <- file.path("data", "raw")
columns <- c(
  "game_id", "season", "season_type", "game_play_number", "period_number",
  "clock_display_value", "home_score", "away_score", "game_spread", "game_date"
)

if (!requireNamespace("hoopR", quietly = TRUE)) {
  stop("Le package hoopR est requis. Installez-le avec install.packages('hoopR').")
}
if (!requireNamespace("data.table", quietly = TRUE)) {
  stop("Le package data.table est requis. Installez-le avec install.packages('data.table').")
}

dir.create(directory, recursive = TRUE, showWarnings = FALSE)

for (season in seasons) {
  message("Téléchargement de la saison ", season, "…")
  pbp <- hoopR::load_nba_pbp(seasons = season)
  if (nrow(pbp) == 0L) {
    stop("Aucun événement NBA téléchargé pour la saison ", season, ".")
  }
  missing_columns <- setdiff(columns, names(pbp))
  if (length(missing_columns) > 0L) {
    stop(
      "Schéma hoopR inattendu pour ", season, ". Colonnes absentes : ",
      paste(missing_columns, collapse = ", ")
    )
  }

  events <- data.table::as.data.table(pbp)[, ..columns]
  events <- events[season_type %in% c(2L, 3L)]
  if (nrow(events) == 0L) {
    stop("Aucun match de saison régulière ou de playoffs en ", season, ".")
  }
  data.table::setorder(events, game_id, game_play_number)

  fourth_quarter <- events[period_number == 4L]
  last_before_fourth <- events[
    period_number < 4L,
    .SD[.N],
    by = game_id
  ]
  final_scores <- events[
    !is.na(home_score) & !is.na(away_score),
    .SD[.N],
    by = game_id
  ]
  relevant <- data.table::rbindlist(
    list(fourth_quarter, last_before_fourth, final_scores),
    use.names = TRUE
  )
  data.table::setorder(relevant, game_id, game_play_number)
  relevant <- unique(relevant, by = c("game_id", "game_play_number"))

  output <- file.path(directory, sprintf("nba_pbp_%d.rds", season))
  saveRDS(as.data.frame(relevant), output, compress = "gzip")
  message(
    nrow(relevant), " événements conservés pour ",
    length(unique(relevant$game_id)), " matchs ; fichier : ", output
  )
  rm(pbp, events, fourth_quarter, last_before_fourth, final_scores, relevant)
  invisible(gc())
}
