library(curl)
library(rvest)
library(sf)

extraire_inventaire <- function(document) {
  table <- html_element(document, "table.wikitable")
  if (inherits(table, "xml_missing")) stop("Table des ponts introuvable.")
  lignes <- html_elements(table, "tr")
  resultats <- lapply(seq_along(lignes), function(i) {
    cellules <- html_elements(lignes[[i]], xpath = "./td")
    if (length(cellules) < 9L) return(NULL)
    carte <- html_element(cellules[[7]], ".mw-kartographer-maplink")
    if (inherits(carte, "xml_missing")) return(NULL)
    lon <- as.numeric(html_attr(carte, "data-lon"))
    lat <- as.numeric(html_attr(carte, "data-lat"))
    if (!is.finite(lon) || !is.finite(lat)) stop("Coordonnees invalides ligne ", i)
    data.frame(
      ligne_source = i, pont = html_text2(cellules[[2]]),
      voie = html_text2(cellules[[9]]), longitude = lon, latitude = lat,
      stringsAsFactors = FALSE
    )
  })
  resultats <- do.call(rbind, resultats)
  if (is.null(resultats) || nrow(resultats) < 2L) {
    stop("Inventaire vide ou incomplet.")
  }
  resultats$voie_numero <- grepl("^[DAN][0-9]",
    gsub("[^A-Za-z0-9]", "", resultats$voie))
  resultats
}

calculer_ecarts_candidats <- function(inventaire) {
  x <- inventaire[inventaire$voie_numero, ]
  if (nrow(x) < 2L) stop("Moins de deux ponts avec voie numerotee.")
  points <- st_transform(st_as_sf(x, coords = c("longitude", "latitude"),
                                 crs = 4326), 2154)
  n <- nrow(x)
  ecarts <- as.numeric(st_distance(points[-n, ], points[-1, ], by_element = TRUE))
  data.frame(
    pont_aval_candidat = x$pont[-n], pont_amont_candidat = x$pont[-1],
    distance_directe_km = ecarts / 1000,
    stringsAsFactors = FALSE
  )
}

executer_inventaire <- function() {
  dir.create("resultats", showWarnings = FALSE)
  sources <- c(
    loire = "https://fr.wikipedia.org/wiki/Liste_des_ponts_sur_la_Loire",
    seine = "https://fr.wikipedia.org/wiki/Liste_des_ponts_sur_la_Seine",
    rhone = "https://fr.wikipedia.org/wiki/Liste_des_ponts_sur_le_Rh%C3%B4ne"
  )
  bilans <- lapply(names(sources), function(fleuve) {
    reponse <- curl_fetch_memory(sources[[fleuve]], new_handle(
      timeout = 60, useragent = "StockAStats-Ponts/1.0 (https://stockastats.github.io/)"
    ))
    if (reponse$status_code != 200L) stop(fleuve, " : HTTP ", reponse$status_code)
    document <- xml2::read_html(reponse$content)
    lignes <- html_elements(html_element(document, "table.wikitable"), "tr")
    total <- sum(vapply(lignes, function(x) length(html_elements(x, xpath = "./td")) >= 9L,
                        logical(1)))
    inventaire <- extraire_inventaire(document)
    inventaire$consulte_utc <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
    suffixe <- if (fleuve == "loire") "" else paste0("-", fleuve)
    write.csv(inventaire, file.path("resultats", paste0("ponts-candidats", suffixe, ".csv")),
              row.names = FALSE, fileEncoding = "UTF-8")
    if (sum(inventaire$voie_numero) >= 2L) {
      ecarts <- calculer_ecarts_candidats(inventaire)
      ecarts <- ecarts[order(ecarts$distance_directe_km, decreasing = TRUE), ]
      write.csv(ecarts, file.path("resultats", paste0("ecarts-candidats", suffixe, ".csv")),
                row.names = FALSE, fileEncoding = "UTF-8")
      cat("\n", fleuve, ": premiers ecarts candidats non verifies\n")
      print(head(ecarts, 5), row.names = FALSE)
    } else {
      message(fleuve, " : trop peu de voies numerotees geolocalisees pour calculer des ecarts.")
    }
    data.frame(fleuve = fleuve, lignes_ouvrages = total,
               geolocalises = nrow(inventaire),
               voies_numerotees_geolocalisees = sum(inventaire$voie_numero))
  })
  bilan <- do.call(rbind, bilans)
  write.csv(bilan, file.path("resultats", "couverture-inventaires.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  print(bilan, row.names = FALSE)
}

if (sys.nframe() == 0L) executer_inventaire()
