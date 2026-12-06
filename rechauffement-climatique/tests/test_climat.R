source("analyse_climat.R", encoding = "UTF-8")

reference <- data.frame(
  annee = 1991:2020,
  anomalie = seq(-0.2, 0.2, length.out = 30)
)
rebase <- rebaser(reference, 1991, 2020)
stopifnot(abs(mean(rebase$anomalie)) < 1e-12)
stopifnot(inherits(
  try(rebaser(reference[-1, ], 1991, 2020), silent = TRUE),
  "try-error"
))

fichier_station <- tempfile(fileext = ".csv")
writeLines(c(
  "# Periode homogeneisee : 200001 200012 : Q_HOM=1",
  "YYYYMM;VALEUR;Q_HOM",
  "200001;10;1",
  "200002;20;0"
), fichier_station)
mesures_station <- lire_mesures_station(fichier_station, "A")
unlink(fichier_station)
stopifnot(nrow(mesures_station) == 1L,
          mesures_station$temperature == 10,
          mesures_station$mois == 1L)

mensuel <- expand.grid(
  station = "A",
  annee = c(2000L, 2001L),
  mois = 1:12,
  stringsAsFactors = FALSE
)
mensuel$tn <- 5
mensuel$tx <- 15
mensuel <- mensuel[!(mensuel$annee == 2000L & mensuel$mois %in% 1:3), ]
annuel <- annueliser_stations(mensuel)
stopifnot(nrow(annuel) == 1L, annuel$annee == 2001L,
          annuel$temperature == 10, annuel$mois_valides == 12L)

annees <- 1991:2020
annuel_test <- do.call(rbind, lapply(c("A", "B", "C"), function(station) {
  data.frame(
    station = station,
    annee = c(annees, 2021:2022),
    temperature = c(rep(10, length(annees)), 11, 12)
  )
}))
inventaire <- data.frame(
  station = c("A", "B", "C"),
  latitude = c(45.1, 45.2, 46.1),
  longitude = c(2.1, 2.2, 3.1)
)
france <- calculer_anomalies_stations(
  annuel_test, inventaire, debut_analyse = 2021L,
  couverture_minimale = 1
)
stopifnot(nrow(france) == 2L,
          all(abs(france$anomalie - c(1, 2)) < 1e-12),
          all(france$couverture == 1))

cat("Rebasage, complétude annuelle et agrégation spatiale : OK\n")
