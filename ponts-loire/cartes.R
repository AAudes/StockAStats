library(curl)
library(ggplot2)
library(png)
library(sf)

fond_ign <- function(bbox, chemin, largeur = 1600, hauteur = 900) {
  if (!file.exists(chemin)) {
    url <- sprintf(paste0(
      "https://data.geopf.fr/wms-r/wms?SERVICE=WMS&VERSION=1.3.0&REQUEST=GetMap",
      "&LAYERS=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLES=&CRS=CRS%%3A84",
      "&BBOX=%.6f,%.6f,%.6f,%.6f&WIDTH=%d&HEIGHT=%d&FORMAT=image%%2Fpng"
    ), bbox[1], bbox[2], bbox[3], bbox[4], largeur, hauteur)
    reponse <- curl_fetch_memory(url, new_handle(
      timeout = 120, useragent = "StockAStats-Ponts/1.0 (https://stockastats.github.io/)"
    ))
    if (reponse$status_code != 200L) stop("Fond IGN HTTP ", reponse$status_code)
    if (!identical(reponse$content[1:8], as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)))) {
      stop("Le service IGN n'a pas renvoye une image PNG.")
    }
    writeBin(reponse$content, chemin)
  }
  png::readPNG(chemin)
}

carte_inventaire <- function(fichier, emprise, nom_fond, titre) {
  inventaire <- read.csv(file.path("resultats", fichier), fileEncoding = "UTF-8")
  if (nrow(inventaire) < 2L || anyNA(inventaire$longitude) || anyNA(inventaire$latitude)) {
    stop("Inventaire geolocalise invalide : ", fichier)
  }
  lieux <- st_as_sf(inventaire, coords = c("longitude", "latitude"), crs = 4326)
  fond <- fond_ign(emprise, file.path("resultats", nom_fond))
  ggplot() +
    annotation_raster(fond, xmin = emprise[1], xmax = emprise[3],
                      ymin = emprise[2], ymax = emprise[4]) +
    geom_sf(data = lieux, aes(colour = voie_numero), size = 1.5, alpha = 0.85) +
    scale_colour_manual(values = c("TRUE" = "#be123c", "FALSE" = "#1d4ed8"),
      labels = c("TRUE" = "Voie A, N ou D mentionn\u00e9e", "FALSE" = "Autre ou non pr\u00e9cis\u00e9e"),
      breaks = c("TRUE", "FALSE")) +
    coord_sf(crs = st_crs(4326), xlim = emprise[c(1, 3)], ylim = emprise[c(2, 4)],
             expand = FALSE, datum = NA) +
    labs(title = titre,
         subtitle = "Le type de voie indiqu\u00e9 ne garantit pas l'acc\u00e8s en voiture",
         caption = "Fond : Plan IGN / G\u00e9oplateforme \u00a9 IGN | Donn\u00e9es : Wikip\u00e9dia",
         colour = NULL, x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), legend.position = "bottom")
}

carte_controle_ign <- function(nom, emprise, titre) {
  eau <- st_read(file.path("resultats", paste0("ign-eau-", nom, ".geojson")), quiet = TRUE)
  routes <- st_read(file.path("resultats", paste0("ign-croisements-", nom, ".geojson")),
                    quiet = TRUE)
  if (!nrow(eau) || !nrow(routes)) stop("Donnees IGN absentes pour ", nom)
  routes$categorie <- ifelse(!is.na(routes$acces_vehicule_leger) &
                               routes$acces_vehicule_leger == "Libre",
                             "Libre", "Autre ou non renseigne")
  eau <- st_transform(eau, 2154)
  routes <- st_transform(routes, 2154)
  croisements <- suppressWarnings(st_intersection(routes, st_union(eau)))
  if (!nrow(croisements)) stop("Aucun croisement geometrique pour ", nom)
  fond <- fond_ign(emprise, file.path("resultats", paste0("fond-", nom, ".png")))
  ggplot() +
    annotation_raster(fond, xmin = emprise[1], xmax = emprise[3],
                      ymin = emprise[2], ymax = emprise[4]) +
    geom_sf(data = eau, colour = "#0284c7", linewidth = 0.8) +
    geom_sf(data = croisements, aes(colour = categorie), size = 2.8) +
    scale_colour_manual(values = c("Libre" = "#be123c", "Autre ou non renseigne" = "#404040"),
      labels = c("Libre" = "Acc\u00e8s voiture : libre",
                 "Autre ou non renseigne" = "Autre ou non renseign\u00e9")) +
    coord_sf(crs = st_crs(4326), xlim = emprise[c(1, 3)], ylim = emprise[c(2, 4)],
             expand = FALSE, datum = NA) +
    labs(title = titre,
         subtitle = "Croisements g\u00e9om\u00e9triques : routes en sur\u00e9l\u00e9vation et lit identifi\u00e9",
         caption = "Fond Plan IGN et donn\u00e9es BD TOPO\u00ae : \u00a9 IGN | Croisements non exhaustifs",
         colour = NULL, x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), legend.position = "bottom")
}

dessiner_cartes <- function() {
  dir.create("resultats", showWarnings = FALSE)
  emprise <- c(-2.27, 47.10, -1.50, 47.40)
  fond <- fond_ign(emprise, file.path("resultats", "fond-estuaire-v2.png"))
  trajets <- st_read(file.path("resultats", "trajets.geojson"), quiet = TRUE)
  if (nrow(trajets) != 2L) stop("Les deux trajets de l'estuaire sont requis.")
  trajet_bbox <- st_bbox(trajets)
  if (trajet_bbox["xmin"] < emprise[1] || trajet_bbox["ymin"] < emprise[2] ||
      trajet_bbox["xmax"] > emprise[3] || trajet_bbox["ymax"] > emprise[4]) {
    stop("L'emprise de la carte ne contient pas les trajets.")
  }
  carte <- ggplot() +
    annotation_raster(fond, xmin = emprise[1], xmax = emprise[3],
                      ymin = emprise[2], ymax = emprise[4]) +
    geom_sf(data = trajets, aes(colour = pont), linewidth = 1.15) +
    annotate("point", x = c(-1.7271466, -1.7550364),
             y = c(47.2115054, 47.1999241), size = 2.4) +
    scale_colour_manual(values = c("Chevire" = "#be123c", "Saint-Nazaire" = "#0e7490"),
                        labels = c("Chevire" = "Chevir\u00e9", "Saint-Nazaire" = "Saint-Nazaire")) +
    coord_sf(crs = st_crs(4326), xlim = emprise[c(1, 3)], ylim = emprise[c(2, 4)],
             expand = FALSE, datum = NA) +
    labs(title = "Deux ponts pour traverser l'estuaire",
         subtitle = "Itin\u00e9raires impos\u00e9s entre Cou\u00ebron et Le Pellerin, sans bac",
         caption = "Fond : Plan IGN / G\u00e9oplateforme \u00a9 IGN | Itin\u00e9raires : OpenStreetMap / OSRM",
         colour = "Pont", x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), legend.position = "bottom")
  ggsave(file.path("resultats", "carte-estuaire.png"), carte, width = 12, height = 7, dpi = 150)

  carte <- carte_inventaire("ponts-candidats.csv", c(-2.35, 44.65, 4.35, 48.05),
                           "fond-loire.png", "Les ouvrages r\u00e9pertori\u00e9s sur la Loire")
  ggsave(file.path("resultats", "carte-inventaire.png"), carte, width = 12, height = 8, dpi = 150)
  carte <- carte_inventaire("ponts-candidats-seine.csv", c(0.0, 47.25, 4.95, 49.75),
                           "fond-seine.png", "Les ouvrages r\u00e9pertori\u00e9s sur la Seine")
  ggsave(file.path("resultats", "carte-seine.png"), carte, width = 12, height = 8, dpi = 150)
  carte <- carte_controle_ign("sully-gien", c(2.34, 47.66, 2.67, 47.81),
                              "Contr\u00f4ler les passages entre Sully et Gien")
  ggsave(file.path("resultats", "carte-ign-sully-gien.png"), carte, width = 12, height = 7, dpi = 150)
  carte <- carte_controle_ign("rhone-aval", c(4.45, 44.10, 4.95, 44.70),
                              "Premier rep\u00e9rage sur le Rh\u00f4ne aval")
  ggsave(file.path("resultats", "carte-ign-rhone-aval.png"), carte, width = 9, height = 11, dpi = 150)
  carte <- carte_controle_ign("rhone-france", c(4.35, 43.20, 6.30, 46.35),
                              "Rep\u00e9rer les croisements sur le Rh\u00f4ne")
  ggsave(file.path("resultats", "carte-ign-rhone-france.png"), carte,
         width = 9, height = 13, dpi = 150)

  candidats <- read.csv(file.path("resultats", "ecarts-candidats.csv"),
                        fileEncoding = "UTF-8")
  candidats <- head(candidats[order(-candidats$distance_directe_km), ], 8)
  candidats$secteur <- paste(candidats$pont_aval_candidat, candidats$pont_amont_candidat,
                             sep = " \u2013 ")
  candidats$secteur <- factor(candidats$secteur, levels = rev(candidats$secteur))
  graphique <- ggplot(candidats, aes(x = distance_directe_km, y = secteur)) +
    geom_col(fill = "#0e7490", width = 0.7) +
    geom_text(aes(label = sprintf("%.1f km", distance_directe_km)),
              hjust = -0.1, size = 3.5) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.16))) +
    labs(title = "O\u00f9 regarder en premier ?",
         subtitle = "Distances directes entre ouvrages retenus, non v\u00e9rifi\u00e9es",
         x = "Distance \u00e0 vol d'oiseau (km)", y = NULL,
         caption = "Liste Wikip\u00e9dia : voies A, N ou D mentionn\u00e9es ; ponts manquants possibles") +
    theme_minimal(base_size = 11) +
    theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
  ggsave(file.path("resultats", "ecarts-exploratoires.png"), graphique,
         width = 12, height = 6, dpi = 150)
}

if (sys.nframe() == 0L) dessiner_cartes()
