library(sf)

lire_referentiels <- function() {
  pays <- st_read("data/pays-10m.gpkg", quiet = TRUE)
  base <- st_read("data/pays.gpkg", quiet = TRUE)
  eligibles <- base$adm0_a3[base$admin == base$sovereignt &
                              !base$adm0_a3 %in% c("ATA", "CYN")]
  candidats <- pays[pays$ADM0_A3 %in% eligibles, ]
  petits <- candidats$ADM0_A3[as.numeric(st_area(candidats)) < 10000 * 1e6]
  list(pays = pays, eligibles = eligibles, petits = petits)
}

lire_contour <- function(code, referentiels) {
  if (code %in% referentiels$petits) {
    chemin <- file.path("resultats", "geoboundaries", paste0(code, ".geojson"))
    if (!file.exists(chemin)) stop("Contour detaille manquant pour ", code)
    objet <- st_read(chemin, quiet = TRUE)
    if (nrow(objet) != 1L || is.na(st_crs(objet)) || any(st_is_empty(objet))) {
      stop("Geometrie inattendue pour ", code)
    }
    objet <- st_make_valid(objet)
    return(list(objet = objet, fichier = chemin, source = "geoBoundaries"))
  }
  objet <- referentiels$pays[referentiels$pays$ADM0_A3 == code, ]
  if (nrow(objet) != 1L) stop("Contour Natural Earth manquant pour ", code)
  list(objet = objet, fichier = "data/pays-10m.gpkg", source = "Natural Earth 1:10m")
}
