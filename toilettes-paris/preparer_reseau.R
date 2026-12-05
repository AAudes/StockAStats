library(sf)

preparer_reseau <- function(source, sortie = file.path("data", "reseau.gpkg")) {
  if (!file.exists(source)) stop("Extrait OpenStreetMap introuvable : ", source)
  temporaire <- tempfile(fileext = ".gpkg")
  on.exit(unlink(temporaire), add = TRUE)
  gdal_utils(
    "vectortranslate", source, temporaire,
    options = c("-f", "GPKG", "-spat", "2.22", "48.80", "2.48", "48.92",
                "-where", "highway IS NOT NULL", "lines")
  )
  voies <- st_read(temporaire, quiet = TRUE)
  interdites <- c("motorway", "motorway_link", "trunk", "trunk_link",
                  "construction", "proposed", "raceway")
  tags <- ifelse(is.na(voies$other_tags), "", voies$other_tags)
  exclure <- voies$highway %in% interdites |
    grepl('"foot"=>"(no|private|customers|permit|destination|use_sidepath)"', tags) |
    grepl('"access"=>"(no|private|customers|permit|delivery|destination|agricultural|forestry|emergency|military)"', tags)
  voies <- voies[!exclure, c("osm_id", "highway")]
  if (nrow(voies) == 0 || anyDuplicated(voies$osm_id)) {
    stop("Réseau vide ou identifiants OSM dupliqués.")
  }
  st_write(voies, sortie, quiet = TRUE, delete_dsn = TRUE)
  message(nrow(voies), " voies retenues dans ", sortie)
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1) stop("Usage : Rscript preparer_reseau.R chemin-vers-extrait.osm.pbf")
  preparer_reseau(args[[1]])
}
