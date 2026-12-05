library(sf)
library(ggplot2)

villes_choisies <- c(
  "Rennes", "Nantes", "Bordeaux", "Toulouse", "Narbonne", "Marseille",
  "Lyon", "Clermont-Ferrand", "Paris", "Rouen", "Reims", "Strasbourg",
  "Metz", "Tours"
)

lire_villes <- function(path = file.path("data", "places.json")) {
  if (!file.exists(path)) stop("Données de lieux introuvables : ", path)
  lieux <- jsonlite::fromJSON(path)$places
  indices <- lapply(villes_choisies, function(nom) which(!is.na(lieux$m) & lieux$m == nom))
  if (any(lengths(indices) != 1)) stop("Un nom de ville est absent ou ambigu.")
  lieux <- lieux[unlist(indices), ]
  if (any(lengths(lieux$ll) != 2) || any(lengths(lieux$xy) != 2) ||
      anyNA(lieux$q) || anyNA(lieux$lq) || any(lieux$q < 85) || any(lieux$lq != 3)) {
    stop("Une ville ne dispose pas des positions et niveaux de confiance requis.")
  }
  villes <- data.frame(
    ville = lieux$m, nom_table = lieux$n,
    latitude = vapply(lieux$ll, `[`, numeric(1), 1),
    longitude = vapply(lieux$ll, `[`, numeric(1), 2),
    x_pixel = vapply(lieux$xy, `[`, numeric(1), 1),
    y_pixel = vapply(lieux$xy, `[`, numeric(1), 2),
    confiance_table = lieux$q, confiance_geographique = lieux$lq
  )
  if (any(!is.finite(as.matrix(villes[c("latitude", "longitude", "x_pixel", "y_pixel")]))) ||
      any(villes$x_pixel < 0 | villes$x_pixel >= 6144) ||
      any(villes$y_pixel < 0 | villes$y_pixel >= 2014)) {
    stop("Coordonnées de ville invalides ou hors des images incluses.")
  }
  villes_sf <- st_as_sf(villes, coords = c("longitude", "latitude"),
                        crs = 4326, remove = FALSE) |>
    st_transform(2154)
  coord <- st_coordinates(villes_sf)
  villes$x_km <- coord[, 1] / 1000
  villes$y_km <- coord[, 2] / 1000
  villes
}

dimensions <- function(x, y) {
  if (length(x) < 2 || length(x) != length(y) || any(!is.finite(x)) ||
      any(!is.finite(y))) stop("Coordonnées invalides.")
  largeur <- diff(range(x))
  hauteur <- diff(range(y))
  if (largeur <= 0 || hauteur <= 0) stop("Une emprise est de largeur ou hauteur nulle.")
  c(largeur = largeur, hauteur = hauteur, largeur_sur_hauteur = largeur / hauteur)
}

mesurer_deformation <- function(villes) {
  table <- dimensions(villes$x_pixel, villes$y_pixel)
  moderne <- dimensions(villes$x_km, villes$y_km)
  data.frame(
    nombre_villes = nrow(villes),
    largeur_table_pixels = unname(table["largeur"]),
    hauteur_table_pixels = unname(table["hauteur"]),
    largeur_moderne_km = unname(moderne["largeur"]),
    hauteur_moderne_km = unname(moderne["hauteur"]),
    ratio_table = unname(table["largeur_sur_hauteur"]),
    ratio_moderne = unname(moderne["largeur_sur_hauteur"]),
    facteur_etirement = unname(table["largeur_sur_hauteur"] / moderne["largeur_sur_hauteur"])
  )
}

calculer_sensibilite <- function(villes) {
  if (nrow(villes) < 4 || anyDuplicated(villes$ville)) {
    stop("Au moins quatre villes distinctes sont nécessaires.")
  }
  data.frame(
    ville_retiree = villes$ville,
    facteur_etirement = vapply(seq_len(nrow(villes)), function(i) {
      mesurer_deformation(villes[-i, ])$facteur_etirement
    }, numeric(1))
  )
}

ajuster_echelles <- function(villes) {
  colonnes <- c("x_pixel", "y_pixel", "x_km", "y_km")
  if (nrow(villes) < 3 || !all(colonnes %in% names(villes)) ||
      any(!is.finite(as.matrix(villes[colonnes])))) {
    stop("Au moins trois positions complètes sont nécessaires.")
  }
  estimer <- function(points) {
    ajuster <- function(pixel, km) {
      resultat <- lm.fit(cbind(1, pixel), km)
      if (resultat$rank != 2) stop("Les positions ne permettent pas d'estimer les échelles.")
      unname(resultat$coefficients)
    }
    x <- ajuster(points$x_pixel, points$x_km)
    y <- ajuster(points$y_pixel, points$y_km)
    c(x_origine = x[1], x_par_pixel = x[2],
      y_origine = y[1], y_par_pixel = y[2])
  }
  predire <- function(points, coefficients) {
    cbind(x = coefficients["x_origine"] + coefficients["x_par_pixel"] * points$x_pixel,
          y = coefficients["y_origine"] + coefficients["y_par_pixel"] * points$y_pixel)
  }
  coefficients <- estimer(villes)
  if (coefficients["x_par_pixel"] <= 0 || coefficients["y_par_pixel"] >= 0) {
    stop("Orientation inattendue : l'est doit être à droite et le nord en haut.")
  }
  position <- predire(villes, coefficients)
  hors_echantillon <- t(vapply(seq_len(nrow(villes)), function(i) {
    as.numeric(predire(villes[i, ], estimer(villes[-i, ])))
  }, numeric(2)))
  villes$x_ajuste_km <- position[, 1]
  villes$y_ajuste_km <- position[, 2]
  villes$ecart_km <- sqrt((position[, 1] - villes$x_km)^2 +
                         (position[, 2] - villes$y_km)^2)
  villes$ecart_sans_ville_km <- sqrt((hors_echantillon[, 1] - villes$x_km)^2 +
                                    (hors_echantillon[, 2] - villes$y_km)^2)
  list(coefficients = coefficients, villes = villes)
}

dessiner_facsimile <- function(villes) {
  fichiers <- file.path("data", sprintf("strip_%02d.jpg", 0:2))
  if (!all(file.exists(fichiers))) stop("Fragments du fac-similé introuvables.")
  figure <- ggplot()
  for (i in seq_along(fichiers)) {
    image <- jpeg::readJPEG(fichiers[i], native = TRUE)
    if (!identical(dim(image), c(2014L, 2048L))) stop("Dimensions inattendues : ", fichiers[i])
    figure <- figure + annotation_raster(image, xmin = (i - 1) * 2048,
                                         xmax = i * 2048, ymin = -2014, ymax = 0)
  }
  figure +
    geom_point(data = villes, aes(x_pixel, -y_pixel), shape = 21,
               fill = "#B63C2D", colour = "white", stroke = 0.6, size = 3) +
    ggrepel::geom_text_repel(
      data = villes, aes(x_pixel, -y_pixel, label = ville), colour = "#213743",
      size = 3.4, fontface = "bold", bg.colour = "white", bg.r = 0.2,
      seed = 42, max.overlaps = Inf, max.time = Inf, max.iter = 15000,
      min.segment.length = 0, segment.size = 0.3
    ) +
    coord_equal(xlim = c(350, 4250), ylim = c(-1280, -485), expand = FALSE) +
    labs(title = "La Gaule sur la table de Peutinger",
         subtitle = "Quatorze repères, placés sur le fac-similé de Konrad Miller (1887)",
         caption = "Fond : Miller, domaine public · Positions : Peutinger Map / OmnesViae / Pleiades") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#183343"),
          plot.subtitle = element_text(size = 11, colour = "#526C7A", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#607885", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

lire_contour_france <- function() {
  path <- file.path("data", "ne_50m_pays.gpkg")
  if (!file.exists(path)) stop("Contours Natural Earth introuvables.")
  pays <- st_read(path, quiet = TRUE)
  france <- pays[pays$adm0_a3 == "FRA", ]
  if (nrow(france) != 1) stop("Contour français introuvable ou ambigu.")
  limites <- st_as_sfc(st_bbox(c(xmin = -5.6, ymin = 41, xmax = 10, ymax = 51.5),
                               crs = st_crs(4326)))
  st_intersection(st_geometry(france), limites) |> st_transform(2154)
}

dessiner_carte_moderne <- function(villes) {
  france <- lire_contour_france()
  ggplot() +
    geom_sf(data = france, fill = "#E8F0F1", colour = "#9AABB0", linewidth = 0.4) +
    geom_point(data = villes, aes(x = x_km * 1000, y = y_km * 1000),
               shape = 21, fill = "#3976B8", colour = "white", stroke = 0.6, size = 3) +
    ggrepel::geom_text_repel(
      data = villes, aes(x = x_km * 1000, y = y_km * 1000, label = ville),
      colour = "#213743", size = 3.4, fontface = "bold", bg.colour = "white", bg.r = 0.2,
      seed = 42, max.overlaps = Inf, max.time = Inf, max.iter = 15000,
      min.segment.length = 0, segment.size = 0.3
    ) +
    coord_sf(crs = st_crs(2154), expand = TRUE) +
    labs(title = "Les mêmes lieux aujourd'hui",
         subtitle = "Localisations modernes attribuées aux lieux antiques",
         caption = "Fond : Natural Earth 1:50m · Positions : OmnesViae / Pleiades · Projection Lambert-93") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#183343"),
          plot.subtitle = element_text(size = 11, colour = "#526C7A", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#607885", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

dessiner_superposition <- function(ajustement) {
  coefficients <- ajustement$coefficients
  villes <- ajustement$villes
  fichiers <- file.path("data", sprintf("strip_%02d.jpg", 0:2))
  if (!all(file.exists(fichiers))) stop("Fragments du fac-similé introuvables.")
  figure <- ggplot()
  for (i in seq_along(fichiers)) {
    image <- jpeg::readJPEG(fichiers[i], native = TRUE)
    if (!identical(dim(image), c(2014L, 2048L))) stop("Dimensions inattendues : ", fichiers[i])
    figure <- figure + annotation_raster(
      image,
      xmin = 1000 * (coefficients["x_origine"] + coefficients["x_par_pixel"] * (i - 1) * 2048),
      xmax = 1000 * (coefficients["x_origine"] + coefficients["x_par_pixel"] * i * 2048),
      ymin = 1000 * (coefficients["y_origine"] + coefficients["y_par_pixel"] * 2014),
      ymax = 1000 * coefficients["y_origine"]
    )
  }
  figure +
    geom_sf(data = lire_contour_france(), fill = NA, colour = "#146989", linewidth = 0.8) +
    geom_segment(data = villes, aes(x = x_ajuste_km * 1000, y = y_ajuste_km * 1000,
                                    xend = x_km * 1000, yend = y_km * 1000),
                 colour = "#30424A", linewidth = 0.5) +
    geom_point(data = villes, aes(x = x_ajuste_km * 1000, y = y_ajuste_km * 1000,
                                  colour = "Table corrigée"), size = 2.8) +
    geom_point(data = villes, aes(x = x_km * 1000, y = y_km * 1000,
                                  colour = "Position actuelle"), size = 2.8) +
    ggrepel::geom_text_repel(
      data = villes, aes(x = x_km * 1000, y = y_km * 1000, label = ville),
      colour = "#183343", size = 3.2, fontface = "bold", bg.colour = "white", bg.r = 0.2,
      seed = 42, max.overlaps = Inf, max.time = Inf, max.iter = 15000,
      min.segment.length = 0, segment.size = 0.3
    ) +
    scale_colour_manual(values = c("Table corrigée" = "#B63C2D",
                                   "Position actuelle" = "#0065A0"), name = NULL) +
    coord_sf(crs = st_crs(2154), xlim = c(100000, 1200000),
             ylim = c(6050000, 7150000), expand = FALSE) +
    labs(title = "La table de Peutinger, étirée en hauteur",
         subtitle = "Un ajustement sur 14 villes ; les traits montrent les écarts restants",
         caption = "Fac-similé : Miller, 1887 · Contour actuel : Natural Earth · Projection Lambert-93") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#183343"),
          plot.subtitle = element_text(size = 11, colour = "#526C7A", margin = margin(b = 10)),
          legend.position = "bottom", legend.text = element_text(size = 10),
          plot.caption = element_text(size = 8, colour = "#607885", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

normaliser_nuage <- function(x, y, source) {
  dimensions(x, y)
  largeur <- diff(range(x))
  data.frame(x = (x - min(x)) / largeur,
             y = (y - mean(range(y))) / largeur, source = source)
}

dessiner_deformation <- function(villes) {
  points <- rbind(
    normaliser_nuage(villes$x_pixel, -villes$y_pixel, "Table de Peutinger"),
    normaliser_nuage(villes$x_km, villes$y_km, "Carte moderne")
  )
  points$source <- factor(points$source, levels = c("Table de Peutinger", "Carte moderne"))
  bornes <- do.call(rbind, lapply(split(points, points$source), function(nuage) {
    data.frame(source = nuage$source[1], ymin = min(nuage$y), ymax = max(nuage$y))
  }))
  ggplot(points, aes(x, y)) +
    geom_rect(data = bornes, aes(xmin = 0, xmax = 1, ymin = ymin, ymax = ymax),
              fill = "#EDF2F3", colour = "#9AABB0", linewidth = 0.5,
              inherit.aes = FALSE) +
    geom_point(aes(colour = source), size = 2.8) +
    scale_colour_manual(values = c("Table de Peutinger" = "#B63C2D",
                                   "Carte moderne" = "#3976B8"), guide = "none") +
    facet_wrap(~source, ncol = 2) +
    coord_equal(xlim = c(-0.06, 1.06), ylim = c(-0.57, 0.57), expand = FALSE) +
    labs(title = "À largeur égale, la Gaule est beaucoup plus aplatie",
         subtitle = "Les deux rectangles entourent les mêmes 14 villes ; leurs largeurs sont égales.",
         caption = "Positions : Peutinger Map / OmnesViae / Pleiades · Carte moderne en Lambert-93") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#183343"),
          plot.subtitle = element_text(size = 11, colour = "#526C7A", margin = margin(b = 12)),
          strip.text = element_text(face = "bold", size = 13, colour = "#183343"),
          panel.spacing = grid::unit(1.2, "cm"),
          plot.caption = element_text(size = 8, colour = "#607885", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

main <- function() {
  villes <- lire_villes()
  mesure <- mesurer_deformation(villes)
  ajustement <- ajuster_echelles(villes)
  dir.create("graphs", showWarnings = FALSE)
  write.csv(villes, file.path("graphs", "villes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(mesure, file.path("graphs", "mesure.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(calculer_sensibilite(villes), file.path("graphs", "sensibilite.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(ajustement$villes, file.path("graphs", "superposition.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  ggsave(file.path("graphs", "facsimile.png"), dessiner_facsimile(villes),
         width = 16, height = 5, dpi = 180, bg = "white")
  ggsave(file.path("graphs", "carte-moderne.png"), dessiner_carte_moderne(villes),
         width = 9, height = 9, dpi = 180, bg = "white")
  ggsave(file.path("graphs", "deformation.png"), dessiner_deformation(villes),
         width = 12, height = 6.5, dpi = 180, bg = "white")
  ggsave(file.path("graphs", "superposition.png"), dessiner_superposition(ajustement),
         width = 10, height = 10, dpi = 180, bg = "white")
  print(mesure)
  print(ajustement$coefficients)
  cat("Écart médian :", median(ajustement$villes$ecart_km),
      "km ; validation sans la ville :", median(ajustement$villes$ecart_sans_ville_km), "km\n")
}

if (sys.nframe() == 0) main()
