library(sf)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !file.exists(args[1])) {
  stop("Usage : Rscript preparer_donnees.R chemin_vers_ne_10m_admin_0_countries.shp")
}
pays <- st_read(args[1], quiet = TRUE)
colonnes <- c("ADMIN", "SOVEREIGNT", "ADM0_A3", "NAME_FR", "NAME_EN", "TYPE")
if (!all(colonnes %in% names(pays)) || anyDuplicated(pays$ADM0_A3)) {
  stop("Couche Natural Earth incomplète ou identifiants dupliqués.")
}
pays <- pays[, colonnes]
sf_use_s2(FALSE)
pays <- st_make_valid(pays)
if (any(!st_is_valid(pays))) stop("Géométries invalides après réparation.")
dir.create("data", showWarnings = FALSE)
st_write(pays, file.path("data", "pays.gpkg"), delete_dsn = TRUE, quiet = TRUE)
cat(nrow(pays), "entités Natural Earth enregistrées.\n")
