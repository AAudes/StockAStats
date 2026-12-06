source("analyse_ikea.R", encoding = "UTF-8")
library(curl)

args <- commandArgs(trailingOnly = TRUE)
seuil <- if (length(args)) as.integer(args[1]) else 60L
if (length(args) > 1L || is.na(seuil) || !seuil %in% c(60L, 90L)) {
  stop("Seuil attendu : 60 ou 90 minutes")
}
communes <- read.csv("graphs/communes-resultats.csv",
                     colClasses = c(code = "character", departement = "character"),
                     fileEncoding = "UTF-8")
magasins <- read.csv("data/magasins.csv", fileEncoding = "UTF-8")
zones <- do.call(c, lapply(magasins$id, function(id) lecture_isochrone(id, seuil)$geom))
zones <- st_transform(zones, 2154)
points <- st_as_sf(communes, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
points <- st_transform(points, 2154)
intersection <- st_intersects(points, zones)
couvert <- communes[[if (seuil == 90L) "route_90_brut" else "route_60"]]
couvert_precedent <- communes[[paste0("route_", seuil - 30L)]]
stopifnot(identical(lengths(intersection) > 0L, couvert))

set.seed(20261206)
eligible <- communes$continental & !(couvert_precedent & !couvert)
dedans <- which(eligible & couvert & !couvert_precedent)
dehors <- which(eligible & !couvert)
selection <- c(sample(dedans, 20), sample(dehors, 20))
resultats <- lapply(selection, function(i) {
  magasin <- if (length(intersection[[i]])) intersection[[i]][1] else {
    match(communes$magasin_id[i], magasins$id)
  }
  url <- sprintf(paste0("https://data.geopf.fr/navigation/itineraire?",
    "resource=bdtopo-valhalla&start=%.8f,%.8f&end=%.8f,%.8f",
    "&profile=car&optimization=fastest&timeUnit=minute&distanceUnit=kilometer"),
    communes$longitude[i], communes$latitude[i],
    magasins$longitude[magasin], magasins$latitude[magasin])
  reponse <- curl_fetch_memory(url, new_handle(useragent =
    "StockAStats-Ikea/1.0 (https://stockastats.github.io/)"))
  if (reponse$status_code != 200L) stop("Itineraire HTTP ", reponse$status_code, " : ", url)
  x <- fromJSON(rawToChar(reponse$content))
  if (is.null(x$duration) || !is.finite(x$duration) || x$timeUnit != "minute") {
    stop("Reponse d'itineraire invalide : ", url)
  }
  Sys.sleep(0.3)
  data.frame(code = communes$code[i], commune = communes$nom[i],
             magasin = magasins$id[magasin], dans_isochrone = couvert[i],
             duree_min = x$duration, version = x$resourceVersion)
})
resultats <- do.call(rbind, resultats)
chemin <- if (seuil == 60L) "graphs/validation-itineraires.csv" else {
  "graphs/validation-itineraires-90.csv"
}
write.csv(resultats, chemin, row.names = FALSE,
          fileEncoding = "UTF-8")
print(table(isochrone = resultats$dans_isochrone,
            sous_seuil = resultats$duree_min <= seuil))
