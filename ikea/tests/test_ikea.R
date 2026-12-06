source("analyse_ikea.R", encoding = "UTF-8")

magasins <- data.frame(longitude = c(0, 1), latitude = c(0, 0))
d <- distances_km(c(0, 1), c(0, 0), magasins)
stopifnot(identical(dim(d), c(2L, 2L)), abs(d[1, 1]) < 1e-8,
          abs(d[1, 2] - 111.195) < 0.01, abs(d[2, 1] - d[1, 2]) < 1e-8,
          abs(d[2, 2]) < 1e-8)
stopifnot(identical(dim(distances_km(0, 0, magasins)), c(1L, 2L)))
stopifnot(abs(distances_km(180, 0, magasins[1, ]) - pi * 6371.0088) < 0.01)

p <- st_as_sf(data.frame(x = c(0, 2), y = c(0, 2)), coords = c("x", "y"), crs = 4326)
carre <- st_as_sfc("POLYGON((-1 -1,1 -1,1 1,-1 1,-1 -1))", crs = 4326)
stopifnot(identical(couverture(p, carre, 1), c(TRUE, FALSE)))

magasins <- read.csv("data/magasins.csv", fileEncoding = "UTF-8")
for (i in seq_len(nrow(magasins))) {
  for (minutes in c(30L, 60L, 90L)) {
    chemin <- sprintf("data/isochrones/%s-%02d.json", magasins$id[i], minutes)
    x <- fromJSON(chemin, simplifyVector = FALSE)
    point <- as.numeric(strsplit(x$point, ",", fixed = TRUE)[[1]])
    stopifnot(length(point) == 2L,
              all(abs(point - c(magasins$longitude[i], magasins$latitude[i])) < 1e-8),
              x$costValue == minutes * 60L,
              identical(x$direction, "arrival"), identical(x$profile, "car"))
  }
}
resultats <- read.csv("graphs/communes-resultats.csv",
                      colClasses = c(code = "character"), fileEncoding = "UTF-8")
stopifnot(
  all(resultats$route_90 == (resultats$route_90_brut | resultats$route_60)),
  all(resultats$route_90_sans_compacts ==
        (resultats$route_90_sans_compacts_brut | resultats$route_60_sans_compacts))
)
freterive <- resultats[resultats$code == "73120", ]
stopifnot(nrow(freterive) == 1L, freterive$route_60, !freterive$route_90_brut,
          freterive$route_90)
cat("Tests IKEA : OK\n")
