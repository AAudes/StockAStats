library(curl)
library(jsonlite)
library(sf)
library(ggplot2)

verifier_itineraire <- function(reponse) {
  if (!identical(reponse$code, "Ok") || length(reponse$routes) != 1L) {
    stop("Reponse OSRM sans itineraire exploitable.")
  }
  trajet <- reponse$routes[[1]]
  if (!is.finite(trajet$distance) || !is.finite(trajet$duration) ||
      length(trajet$legs) != 2L) {
    stop("Distance, duree ou nombre d'etapes invalide.")
  }
  etapes <- unlist(lapply(trajet$legs, function(x) x$steps), recursive = FALSE)
  if (!length(etapes)) stop("La reponse ne contient pas les modes de transport.")
  modes <- vapply(etapes, function(x) {
    if (is.null(x$mode) || length(x$mode) != 1L) stop("Mode de transport absent.")
    x$mode
  }, character(1))
  if (any(modes != "driving")) {
    stop("Itineraire refuse : modes non routiers : ",
         paste(unique(modes[modes != "driving"]), collapse = ", "))
  }
  ecarts <- vapply(reponse$waypoints, function(x) x$distance, numeric(1))
  if (length(ecarts) != 3L || any(!is.finite(ecarts)) || any(ecarts > 100)) {
    stop("Un point est raccorde a plus de 100 m du reseau routier.")
  }
  trajet
}

calculer_itineraire <- function(pont) {
  url <- sprintf(paste0(
    "https://router.project-osrm.org/route/v1/driving/",
    "-1.7271466,47.2115054;%.6f,%.6f;-1.7550364,47.1999241",
    "?overview=full&steps=true&geometries=geojson"
  ), pont$longitude, pont$latitude)
  reponse <- curl_fetch_memory(url, new_handle(
    timeout = 60, useragent = "StockAStats-Ponts/1.0 (https://stockastats.github.io/)"
  ))
  if (reponse$status_code != 200L) {
    stop("OSRM HTTP ", reponse$status_code, " : ", rawToChar(reponse$content))
  }
  objet <- fromJSON(rawToChar(reponse$content), simplifyVector = FALSE)
  trajet <- verifier_itineraire(objet)
  coords <- do.call(rbind, lapply(trajet$geometry$coordinates, unlist))
  if (!is.matrix(coords) || nrow(coords) < 2L || ncol(coords) != 2L ||
      any(!is.finite(coords))) {
    stop("Geometrie de l'itineraire invalide.")
  }
  list(
    ligne = st_linestring(coords),
    tableau = data.frame(
      pont = pont$nom, distance_km = trajet$distance / 1000,
      duree_min = trajet$duration / 60,
      raccordement_max_m = max(vapply(objet$waypoints, function(x) x$distance, numeric(1))),
      date_osm = if (is.null(objet$data_version)) NA_character_ else objet$data_version,
      consulte_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      stringsAsFactors = FALSE
    )
  )
}

executer_analyse <- function() {
  ponts <- data.frame(
    nom = c("Chevire", "Saint-Nazaire"),
    longitude = c(-1.61361, -2.17056),
    latitude = c(47.19278, 47.28500)
  )
  trajets <- lapply(seq_len(nrow(ponts)), function(i) {
    if (i > 1L) Sys.sleep(1)
    calculer_itineraire(ponts[i, ])
  })
  tableaux <- do.call(rbind, lapply(trajets, `[[`, "tableau"))
  geometries <- st_sfc(lapply(trajets, `[[`, "ligne"), crs = 4326)
  lignes <- st_sf(tableaux, geometry = geometries)
  points <- st_as_sf(data.frame(
    lieu = c("Coueron", "Le Pellerin"),
    longitude = c(-1.7271466, -1.7550364),
    latitude = c(47.2115054, 47.1999241)
  ), coords = c("longitude", "latitude"), crs = 4326)
  carte <- ggplot() +
    geom_sf(data = lignes, aes(colour = pont), linewidth = 1) +
    geom_sf(data = points, size = 2) +
    geom_sf_text(data = points, aes(label = lieu), nudge_y = -0.008, size = 3) +
    coord_sf(datum = NA) +
    labs(title = "Deux trajets routiers entre Coueron et Le Pellerin",
         subtitle = "Passage impose par Chevire ou Saint-Nazaire ; sans bac",
         colour = "Pont", x = NULL, y = NULL,
         caption = "Itineraires : OSRM / OpenStreetMap contributors") +
    theme_minimal()
  dir.create("resultats", showWarnings = FALSE)
  write.csv(tableaux, file.path("resultats", "trajets.csv"), row.names = FALSE,
            fileEncoding = "UTF-8")
  st_write(lignes, file.path("resultats", "trajets.geojson"), delete_dsn = TRUE, quiet = TRUE)
  ggsave(file.path("resultats", "trajets.png"), carte, width = 9, height = 6, dpi = 150)
  print(tableaux)
}

if (sys.nframe() == 0L) executer_analyse()
