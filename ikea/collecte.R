library(curl)
library(jsonlite)
library(xml2)

dir.create("data", showWarnings = FALSE)
dir.create("data/isochrones", showWarnings = FALSE)

telecharger <- function(url) {
  handle <- new_handle(useragent = "StockAStats-Ikea/1.0 (https://stockastats.github.io/)")
  response <- curl_fetch_memory(url, handle)
  if (response$status_code != 200L) {
    stop("HTTP ", response$status_code, " : ", url)
  }
  rawToChar(response$content)
}

if ("--isochrones" %in% commandArgs(trailingOnly = TRUE)) {
  mag <- read.csv("data/magasins.csv", fileEncoding = "UTF-8")
} else {
  magasins <- c(
    "paris-italie-deux", "evry", "paris-franconville", "paris-nord-roissy",
    "plaisir", "paris-rivoli", "paris-sud-thiais", "velizy", "paris-villiers",
    "clermont-ferrand", "orleans-ardon", "tours", "avignon", "bayonne-ametzondo",
    "marseille-la-valentine", "marseille-vitrolles", "montpellier",
    "nice-saint-isidore", "toulon", "toulouse", "caen-fleury-sur-orne",
    "henin-beaumont", "lille", "rouen", "dijon", "grenoble", "grand-parilly",
    "metz", "mulhouse", "reims", "saint-etienne", "strasbourg", "bordeaux",
    "brest", "nantes", "rennes", "angers", "le-mans", "limoges"
  )

  if (length(unique(magasins)) != 39L) stop("Liste de magasins inattendue")
  liste <- lapply(magasins, function(id) {
    url <- paste0("https://www.ikea.com/fr/fr/stores/", id, "/")
    page <- read_html(telecharger(url), encoding = "UTF-8")
    scripts <- xml_find_all(page, "//script[@type='application/ld+json']")
    objets <- lapply(xml_text(scripts), fromJSON, simplifyVector = FALSE)
    objets <- Filter(function(x) identical(x[["@type"]], "FurnitureStore"), objets)
    if (length(objets) != 1L) stop("Metadonnees magasin non uniques : ", id)
    x <- objets[[1]]
    lon <- as.numeric(x$geo$longitude)
    lat <- as.numeric(x$geo$latitude)
    if (length(lon) != 1L || length(lat) != 1L ||
        is.na(lon) || is.na(lat) || lon < -6 || lon > 10 || lat < 41 || lat > 52) {
      stop("Coordonnees invalides : ", id)
    }
    Sys.sleep(0.3)
    data.frame(id = id, nom = x$name, longitude = lon, latitude = lat,
               format = if (id %in% c("angers", "le-mans", "limoges")) "compact" else "magasin",
               url = url)
  })
  mag <- do.call(rbind, liste)
  write.csv(mag, "data/magasins.csv", row.names = FALSE, fileEncoding = "UTF-8")

  url_communes <- paste0(
    "https://geo.api.gouv.fr/communes?zone=metro&",
    "fields=nom,code,codeDepartement,population,centre&format=json"
  )
  communes <- fromJSON(telecharger(url_communes), simplifyVector = FALSE)
  table <- do.call(rbind, lapply(communes, function(x) {
    if (is.null(x$centre$coordinates) || is.null(x$population)) {
      stop("Centre ou population absent pour ", x$code)
    }
    data.frame(code = x$code, nom = x$nom, departement = x$codeDepartement,
               population = x$population, longitude = x$centre$coordinates[[1]],
               latitude = x$centre$coordinates[[2]])
  }))
  if (anyDuplicated(table$code) || nrow(table) < 30000L) stop("Communes invalides")
  write.csv(table, "data/communes.csv", row.names = FALSE, fileEncoding = "UTF-8")
}

for (i in seq_len(nrow(mag))) {
  for (minutes in c(30L, 60L, 90L)) {
    chemin <- sprintf("data/isochrones/%s-%02d.json", mag$id[i], minutes)
    if (file.exists(chemin)) {
      ancien <- fromJSON(chemin, simplifyVector = FALSE)
      coordonnees <- as.numeric(strsplit(ancien$point, ",", fixed = TRUE)[[1]])
      if (length(coordonnees) != 2L || anyNA(coordonnees) ||
          any(abs(coordonnees - c(mag$longitude[i], mag$latitude[i])) > 1e-8) ||
          ancien$costValue != minutes * 60L ||
          !identical(ancien$direction, "arrival")) {
        stop("Isochrone existante incompatible : ", chemin)
      }
      next
    }
    url <- sprintf(
      paste0("https://data.geopf.fr/navigation/isochrone?resource=bdtopo-valhalla",
             "&point=%.8f,%.8f&direction=arrival&costType=time&costValue=%d",
             "&profile=car&timeUnit=second&geometryFormat=geojson&crs=EPSG:4326"),
      mag$longitude[i], mag$latitude[i], minutes * 60L
    )
    contenu <- telecharger(url)
    resultat <- fromJSON(contenu, simplifyVector = FALSE)
    if (!identical(resultat$direction, "arrival") || is.null(resultat$geometry$type) ||
        !identical(resultat$profile, "car") || is.null(resultat$resourceVersion)) {
      stop("Isochrone invalide : ", chemin)
    }
    writeLines(contenu, chemin, useBytes = TRUE)
    message(i, "/", nrow(mag), " ", mag$id[i], " ", minutes, " min")
    Sys.sleep(0.3)
  }
}
