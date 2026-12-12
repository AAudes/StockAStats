library(curl)
source("sources.R", encoding = "UTF-8")

referentiels <- lire_referentiels()
manifest <- read.csv("data/geoboundaries-manifest.csv", fileEncoding = "UTF-8")
if (anyDuplicated(manifest$code) || !setequal(manifest$code, referentiels$petits)) {
  stop("Le manifeste ne correspond pas aux petits pays retenus.")
}
dir.create("resultats", showWarnings = FALSE)
repertoire <- "resultats/geoboundaries"
dir.create(repertoire, showWarnings = FALSE)

telecharger <- function(url, fichier) {
  if (file.exists(fichier)) return(invisible(NULL))
  reponse <- curl_fetch_memory(url, new_handle(
    timeout = 120, useragent = "StockAStats-forme-des-pays/1.0"
  ))
  if (reponse$status_code != 200L) stop("HTTP ", reponse$status_code, " : ", url)
  writeBin(reponse$content, fichier)
}

for (code in referentiels$petits) {
  cat(code, "\n")
  details <- manifest[manifest$code == code, ]
  geometrie <- file.path(repertoire, paste0(code, ".geojson"))
  if (anyNA(details[, c("url", "md5", "source", "licence", "url_source")])) {
    stop("Metadonnees incompletes pour ", code)
  }
  telecharger(details$url, geometrie)
  if (unname(tools::md5sum(geometrie)) != details$md5) {
    stop("Le contour ne correspond pas au manifeste : ", code)
  }
  objet <- st_read(geometrie, quiet = TRUE)
  if (nrow(objet) != 1L || is.na(st_crs(objet)) || any(st_is_empty(objet))) {
    stop("Geometrie inattendue pour ", code)
  }
}
cat("Contours detailles disponibles :", length(referentiels$petits), "\n")
