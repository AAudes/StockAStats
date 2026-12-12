library(curl)
library(jsonlite)
library(sf)

lire_wfs <- function(couche, filtre, cache = NULL, vide_autorise = FALSE) {
  url <- paste0(
    "https://data.geopf.fr/wfs/ows?SERVICE=WFS&VERSION=2.0.0&REQUEST=GetFeature",
    "&TYPENAMES=BDTOPO_V3%3A", couche,
    "&SRSNAME=CRS%3A84&COUNT=5000&OUTPUTFORMAT=application%2Fjson&CQL_FILTER=",
    URLencode(filtre, reserved = TRUE)
  )
  if (!is.null(cache) && file.exists(cache)) {
    cache_url <- paste0(cache, ".url")
    if (!file.exists(cache_url) ||
        !identical(paste(readLines(cache_url, warn = FALSE), collapse = ""), url)) {
      stop("Le cache ne correspond pas a la requete WFS : ", cache)
    }
    contenu_brut <- readBin(cache, "raw", n = file.info(cache)$size)
  } else {
    reponse <- curl_fetch_memory(url, new_handle(
      timeout = 120, useragent = "StockAStats-Ponts/1.0 (https://stockastats.github.io/)"
    ))
    if (reponse$status_code != 200L) {
      stop("IGN WFS HTTP ", reponse$status_code, " : ", rawToChar(reponse$content))
    }
    contenu_brut <- reponse$content
  }
  contenu <- rawToChar(contenu_brut)
  meta <- fromJSON(contenu, simplifyVector = FALSE)
  if (is.null(meta$numberMatched) || is.null(meta$numberReturned) ||
      meta$numberReturned != meta$numberMatched) {
    stop("Reponse WFS potentiellement tronquee pour ", couche, ".")
  }
  if (!is.null(cache) && !file.exists(cache)) {
    writeBin(contenu_brut, cache)
    writeLines(url, paste0(cache, ".url"), useBytes = TRUE)
  }
  if (!meta$numberReturned) {
    if (vide_autorise) {
      message("Aucun objet pour ", couche, " : ", filtre)
      return(NULL)
    }
    stop("Aucun objet WFS pour ", couche, ".")
  }
  chemin <- tempfile(fileext = ".geojson")
  on.exit(unlink(chemin), add = TRUE)
  writeBin(contenu_brut, chemin)
  st_zm(st_read(chemin, quiet = TRUE))
}

selectionner_croisements <- function(routes, eau) {
  if (st_crs(routes) != st_crs(eau)) stop("Les projections doivent correspondre.")
  routes[lengths(st_intersects(routes, eau)) > 0L, ]
}

controler_secteur <- function(nom, bbox, code_eau) {
  if (length(bbox) != 4L || any(!is.finite(bbox)) ||
      bbox[1] >= bbox[3] || bbox[2] >= bbox[4]) stop("Emprise invalide.")
  zone <- sprintf("BBOX(geometrie,%.5f,%.5f,%.5f,%.5f,'CRS:84')",
                  bbox[1], bbox[2], bbox[3], bbox[4])
  eau <- lire_wfs("troncon_hydrographique", paste(
    zone, "AND code_du_cours_d_eau_bdcarthage =", shQuote(code_eau, type = "sh")
  ))
  routes <- lire_wfs("troncon_de_route", paste(
    zone, "AND position_par_rapport_au_sol = '1' AND etat_de_l_objet = 'En service'"
  ))
  eau <- st_transform(eau, 2154)
  routes <- st_transform(routes, 2154)
  ponts <- selectionner_croisements(routes, eau)
  if (!nrow(ponts)) stop("Aucun croisement detecte : controlez les donnees IGN.")
  eau$consulte_utc <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  ponts$consulte_utc <- eau$consulte_utc[1]
  dir.create("resultats", showWarnings = FALSE)
  st_write(st_transform(eau, 4326), file.path("resultats", paste0("ign-eau-", nom, ".geojson")),
           delete_dsn = TRUE, quiet = TRUE)
  st_write(st_transform(ponts, 4326), file.path("resultats", paste0("ign-croisements-", nom, ".geojson")),
           delete_dsn = TRUE, quiet = TRUE)
  print(st_drop_geometry(ponts)[, c("cleabs", "nature", "acces_vehicule_leger",
                                   "cpx_numero", "nom_collaboratif_gauche")],
        row.names = FALSE)
  cat(nom, ": troncons d'eau :", nrow(eau), "; troncons croisant l'eau :", nrow(ponts), "\n")
}

if (sys.nframe() == 0L) {
  controler_secteur("sully-gien", c(2.34, 47.66, 2.67, 47.81), "----0000")
  controler_secteur("rhone-aval", c(4.45, 44.10, 4.95, 44.70), "V---0000")
}
