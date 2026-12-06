library(sf)
library(ggplot2)
library(jsonlite)

distances_km <- function(lon, lat, magasins) {
  if (length(lon) != length(lat) || !length(lon) || !nrow(magasins)) {
    stop("Points ou magasins absents ou incompatibles")
  }
  rad <- pi / 180
  valeurs <- vapply(seq_len(nrow(magasins)), function(i) {
    dlat <- (lat - magasins$latitude[i]) * rad
    dlon <- (lon - magasins$longitude[i]) * rad
    a <- sin(dlat / 2)^2 +
      cos(lat * rad) * cos(magasins$latitude[i] * rad) * sin(dlon / 2)^2
    6371.0088 * 2 * asin(sqrt(pmin(1, pmax(0, a))))
  }, numeric(length(lon)))
  matrix(valeurs, nrow = length(lon), ncol = nrow(magasins))
}

lecture_isochrone <- function(id, minutes) {
  x <- fromJSON(sprintf("data/isochrones/%s-%02d.json", id, minutes),
                simplifyVector = FALSE)
  if (!identical(x$direction, "arrival") || !identical(x$profile, "car") ||
      x$costValue != minutes * 60 || is.null(x$resourceVersion)) {
    stop("Isochrone invalide : ", id, " ", minutes)
  }
  g <- st_as_sfc(as.character(toJSON(x$geometry, auto_unbox = TRUE, digits = 12)),
                 GeoJSON = TRUE, crs = 4326)
  list(geom = st_make_valid(g), version = x$resourceVersion)
}

couverture <- function(points, isochrones, indices) {
  lengths(st_intersects(points, isochrones[indices])) > 0L
}

main <- function() {
  dir.create("graphs", showWarnings = FALSE)
  communes <- read.csv("data/communes.csv", colClasses = c(code = "character",
    departement = "character"), fileEncoding = "UTF-8")
  magasins <- read.csv("data/magasins.csv", fileEncoding = "UTF-8")
  if (anyDuplicated(communes$code) || anyDuplicated(magasins$id) ||
      anyNA(communes) || anyNA(magasins) || any(communes$population < 0)) {
    stop("Donnees des communes ou magasins invalides")
  }
  points <- st_as_sf(communes, coords = c("longitude", "latitude"), crs = 4326,
                     remove = FALSE)
  points <- st_transform(points, 2154)
  distances <- distances_km(communes$longitude, communes$latitude, magasins)
  meilleur <- max.col(-distances, ties.method = "first")
  communes$distance_km <- distances[cbind(seq_len(nrow(communes)), meilleur)]
  communes$magasin_id <- magasins$id[meilleur]
  communes$magasin <- magasins$nom[meilleur]

  versions <- character()
  for (minutes in c(30L, 60L, 90L)) {
    fiches <- lapply(magasins$id, lecture_isochrone, minutes = minutes)
    versions <- c(versions, vapply(fiches, `[[`, character(1), "version"))
    zones <- do.call(c, lapply(fiches, `[[`, "geom"))
    zones <- st_transform(zones, 2154)
    communes[[paste0("route_", minutes)]] <-
      couverture(points, zones, seq_len(nrow(magasins)))
    communes[[paste0("route_", minutes, "_sans_compacts")]] <-
      couverture(points, zones, which(magasins$format != "compact"))
  }
  if (any(communes$route_30 & !communes$route_60) ||
      any(communes$route_30_sans_compacts & !communes$route_60_sans_compacts)) {
    stop("Les isochrones 30 et 60 minutes ne sont pas emboitees pour certains centres")
  }
  communes$route_90_brut <- communes$route_90
  communes$route_90_sans_compacts_brut <- communes$route_90_sans_compacts
  cat("Centres dans une zone 60 min mais hors des zones 90 min :",
      sum(communes$route_60 & !communes$route_90), "\n")
  communes$route_90 <- communes$route_90 | communes$route_60
  communes$route_90_sans_compacts <- communes$route_90_sans_compacts |
    communes$route_60_sans_compacts
  communes$continental <- !(communes$departement %in% c("2A", "2B"))

  population <- sum(communes$population[communes$continental])
  indicateurs <- do.call(rbind, lapply(c(30L, 60L, 90L), function(m) {
    do.call(rbind, lapply(c("magasins", "avec_compacts"), function(scenario) {
      champ <- if (scenario == "magasins") paste0("route_", m, "_sans_compacts") else paste0("route_", m)
      couverts <- communes$continental & communes[[champ]]
      data.frame(minutes = m, scenario = scenario,
                 population = sum(communes$population[couverts]),
                 population_totale = population,
                 part = sum(communes$population[couverts]) / population,
                 communes = sum(couverts))
    }))
  }))

  write.csv(communes, "graphs/communes-resultats.csv", row.names = FALSE,
            fileEncoding = "UTF-8")
  write.csv(indicateurs, "graphs/couverture-routiere.csv", row.names = FALSE,
            fileEncoding = "UTF-8")
  bassins <- aggregate(population ~ magasin_id + magasin, communes, sum)
  bassins <- bassins[order(-bassins$population), ]
  write.csv(bassins, "graphs/bassins.csv", row.names = FALSE, fileEncoding = "UTF-8")
  cat("Versions IGN :", paste(sort(unique(versions)), collapse = ", "), "\n")
  print(indicateurs)
  print(head(bassins, 8))
  print(head(communes[order(-communes$distance_km),
                      c("nom", "departement", "population", "magasin", "distance_km")], 8))
  for (d in c(25, 50, 100)) {
    cat("Part population metropolitaine <=", d, "km :",
        sum(communes$population[communes$distance_km <= d]) / sum(communes$population), "\n")
  }

  contours <- st_read("/vsigzip/data/communes-2026-100m.geojson.gz", quiet = TRUE)
  contours <- contours[contours$code %in% communes$code, c("code", "geometry")]
  if (anyDuplicated(contours$code) || nrow(contours) != nrow(communes)) {
    stop("Jointure des contours incomplete ou non unique")
  }
  contours <- st_transform(contours, 2154)
  contours <- contours[match(communes$code, contours$code), ]
  if (!identical(contours$code, communes$code)) stop("Ordre des contours incoherent")
  contours$distance <- cut(communes$distance_km, c(-Inf, 25, 50, 75, 100, Inf),
    labels = c("0–25 km", "25–50 km", "50–75 km", "75–100 km", "Plus de 100 km"),
    right = TRUE)
  contours$temps <- factor(ifelse(!communes$continental, "Corse : non étudiée",
    ifelse(communes$route_30, "30 min ou moins",
      ifelse(communes$route_60, "30 à 60 min",
        ifelse(communes$route_90, "60 à 90 min", "Plus de 90 min ou non couvert")))),
    levels = c("30 min ou moins", "30 à 60 min", "60 à 90 min",
               "Plus de 90 min ou non couvert", "Corse : non étudiée"))
  stores <- st_as_sf(magasins, coords = c("longitude", "latitude"), crs = 4326)
  stores <- st_transform(stores, 2154)
  theme_carte <- theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 20),
          plot.subtitle = element_text(size = 11),
          plot.caption = element_text(hjust = 0, size = 9),
          legend.position = "bottom", legend.title = element_blank())
  palette <- c("#f7f3c6", "#d9d087", "#a9aa70", "#6a7990", "#243e68")
  carte_distance <- ggplot(contours) +
    geom_sf(aes(fill = distance), colour = NA) +
    geom_sf(data = stores, shape = 21, size = 1.8, fill = "white", colour = "#202020",
            stroke = 0.4) +
    scale_fill_manual(values = palette, drop = FALSE) +
    coord_sf(datum = NA) +
    labs(title = "À quelle distance du magasin IKEA le plus proche ?",
         subtitle = "Distance à vol d’oiseau depuis le centre de chaque commune",
         caption = "Cercles : magasins et formats compacts IKEA en France · Sources : IKEA, API Géo, contours Etalab") +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) + theme_carte
  ggsave("graphs/distance-communes.png", carte_distance, width = 11, height = 10, dpi = 150,
         bg = "white")

  carte_temps <- ggplot(contours) +
    geom_sf(aes(fill = temps), colour = NA) +
    geom_sf(data = stores, shape = 21, size = 1.8, fill = "white", colour = "#202020",
            stroke = 0.4) +
    scale_fill_manual(values = c("#285d79", "#82b8ba", "#f0d99c", "#b46a20", "#dadada"),
                      drop = FALSE) +
    coord_sf(datum = NA) +
    labs(title = "À combien de temps en voiture ?",
         subtitle = "Classement approximatif du centre de chaque commune · magasins et formats compacts",
         caption = "Zones d’accès IGN / BD TOPO®, sans trafic réel · Corse non étudiée") +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) + theme_carte
  ggsave("graphs/acces-routier.png", carte_temps, width = 11, height = 10, dpi = 150,
         bg = "white")

  courbes <- do.call(rbind, lapply(seq(0, 250, by = 1), function(d) {
    data.frame(distance = d, part = sum(communes$population[communes$distance_km <= d]) /
                 sum(communes$population))
  }))
  write.csv(courbes, "graphs/courbe-distance.csv", row.names = FALSE, fileEncoding = "UTF-8")
  courbe <- ggplot(courbes, aes(distance, part * 100)) +
    geom_line(linewidth = 1.2, colour = "#285f83") +
    scale_x_continuous(breaks = seq(0, 250, 50)) +
    scale_y_continuous(breaks = seq(0, 100, 20), limits = c(0, 100)) +
    labs(title = "La population et les distances",
         subtitle = "Part cumulée, en attribuant à chaque habitant le centre de sa commune",
         x = "Distance à vol d’oiseau (km)", y = "Population métropolitaine (%)",
         caption = "Magasins et formats compacts français · API Géo et IKEA") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 18),
          panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0))
  ggsave("graphs/courbe-distance.png", courbe, width = 10, height = 6.5, dpi = 150,
         bg = "white")

  top <- head(bassins, 10)
  top$magasin <- factor(top$magasin, levels = rev(top$magasin))
  classement <- ggplot(top, aes(x = population / 1e6, y = magasin)) +
    geom_col(fill = "#285f83", width = 0.72) +
    geom_text(aes(label = sprintf("%.2f", population / 1e6)), hjust = -0.15, size = 4) +
    scale_x_continuous(limits = c(0, 3.9), breaks = 0:3) +
    labs(title = "Les plus grands bassins théoriques",
         subtitle = "Population des communes dont le magasin est le plus proche à vol d’oiseau",
         x = "Millions d’habitants", y = NULL,
         caption = "Ce ne sont pas des clients observés · Magasins et formats compacts français") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 18),
          panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
          plot.caption = element_text(hjust = 0))
  ggsave("graphs/bassins.png", classement, width = 10, height = 6.5, dpi = 150,
         bg = "white")
}

if (sys.nframe() == 0L) main()
