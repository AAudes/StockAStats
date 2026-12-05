library(sf)
library(ggplot2)
library(dplyr)

scinder_antimeridien <- function(points) {
  if (!is.matrix(points) || ncol(points) != 2 || nrow(points) < 2 ||
      any(!is.finite(points)) || any(abs(points[, 1]) > 180 + 1e-8) ||
      any(abs(points[, 2]) > 90 + 1e-8)) stop("Coordonnées de trajet invalides.")
  points[abs(abs(points[, 1]) - 180) < 1e-8, 1] <- -180
  morceaux <- list()
  segment <- matrix(points[1, ], ncol = 2)
  for (i in seq_len(nrow(points) - 1L)) {
    a <- points[i, ]
    b <- points[i + 1L, ]
    delta <- b[1] - a[1]
    if (abs(delta) > 180) {
      autre <- b[1] - sign(delta) * 360
      bord <- -sign(delta) * 180
      latitude <- a[2] + (b[2] - a[2]) * (bord - a[1]) / (autre - a[1])
      segment <- rbind(segment, c(bord, latitude))
      morceaux[[length(morceaux) + 1L]] <- segment
      segment <- rbind(c(-bord, latitude), b)
    } else {
      segment <- rbind(segment, b)
    }
  }
  morceaux[[length(morceaux) + 1L]] <- segment
  if (any(vapply(morceaux, function(m) any(!is.finite(m)) ||
                   any(abs(diff(m[, 1])) > 180 + 1e-8) ||
                   any(abs(m[, 2]) > 90 + 1e-8), logical(1)))) {
    stop("Découpage de l'antiméridien invalide.")
  }
  st_multilinestring(morceaux)
}

grand_cercle <- function(longitude, cap, pas_arc = 0.1) {
  if (length(longitude) != 1 || length(cap) != 1 || length(pas_arc) != 1 ||
      any(!is.finite(c(longitude, cap, pas_arc))) ||
      longitude < -180 || longitude >= 180 || cap < 0 || cap >= 180 ||
      pas_arc <= 0 || abs(360 / pas_arc - round(360 / pas_arc)) > 1e-8) {
    stop("Paramètres de grand cercle invalides.")
  }
  radians <- pi / 180
  lambda <- longitude * radians
  cap <- cap * radians
  angle <- seq(0, 360, length.out = as.integer(round(360 / pas_arc)) + 1L) * radians
  x <- cos(lambda) * cos(angle) - sin(lambda) * sin(cap) * sin(angle)
  y <- sin(lambda) * cos(angle) + cos(lambda) * sin(cap) * sin(angle)
  z <- cos(cap) * sin(angle)
  points <- cbind(atan2(y, x) / radians, atan2(z, sqrt(x * x + y * y)) / radians)
  scinder_antimeridien(points)
}

lire_pays <- function(path = file.path("data", "pays.gpkg")) {
  if (!file.exists(path)) stop("Contours Natural Earth absents : ", path)
  pays <- st_read(path, quiet = TRUE)
  requis <- c("ADMIN", "SOVEREIGNT", "ADM0_A3", "NAME_FR", "NAME_EN", "TYPE")
  if (!all(requis %in% names(pays)) || anyDuplicated(pays$ADM0_A3) ||
      sum(pays$ADMIN == "Antarctica") != 1 || is.na(st_crs(pays)$epsg) ||
      st_crs(pays)$epsg != 4326) stop("Contours Natural Earth invalides.")
  pays[pays$ADMIN != "Antarctica", ]
}

paralleles <- function(latitudes) {
  st_sfc(lapply(latitudes, function(y) st_linestring(rbind(c(-180, y), c(180, y)))))
}

demi_meridiens <- function(longitudes) {
  st_sfc(lapply(longitudes, function(x) st_linestring(rbind(c(x, -90), c(x, 90)))))
}

calculer_grille <- function(pays, pas) {
  if (!pas %in% c(0.1, 0.25)) stop("Résolution de grille non prévue.")
  n <- round(180 / pas)
  n_lat <- round(90 / pas)
  latitudes <- (-n_lat + 1):(n_lat - 1) * pas
  longitudes <- (-n):(n - 1) * pas
  intersections_p <- st_intersects(paralleles(latitudes), pays)
  intersections_m <- st_intersects(demi_meridiens(longitudes), pays)
  complets <- lapply(seq_len(n), function(i) union(intersections_m[[i]],
                                                   intersections_m[[i + n]]))
  list(
    latitudes = latitudes, longitudes = longitudes,
    paralleles = intersections_p, demi_meridiens = intersections_m,
    complets = complets
  )
}

calculer_cercles <- function(pays) {
  grille <- expand.grid(longitude = seq(-180, 175, 5), cap = seq(0, 175, 5))
  geometries <- st_sfc(lapply(seq_len(nrow(grille)), function(i) {
    grand_cercle(grille$longitude[i], grille$cap[i], 1)
  }))
  grille$nombre <- lengths(st_intersects(geometries, pays))
  meilleur <- grille[which.max(grille$nombre), ]
  local <- expand.grid(longitude = seq(meilleur$longitude - 5, meilleur$longitude + 5, 1),
                       cap = seq(meilleur$cap - 5, meilleur$cap + 5, 1))
  local$longitude <- (local$longitude + 180) %% 360 - 180
  local <- local[local$cap >= 0 & local$cap < 180, ]
  geometries_locales <- st_sfc(lapply(seq_len(nrow(local)), function(i) {
    grand_cercle(local$longitude[i], local$cap[i], 0.1)
  }))
  intersections <- st_intersects(geometries_locales, pays)
  local$nombre <- lengths(intersections)
  i <- which.max(local$nombre)
  fin <- grand_cercle(local$longitude[i], local$cap[i], 0.05)
  controle <- st_intersects(st_sfc(fin), pays)[[1]]
  interieur <- st_relate(st_sfc(fin), pays, pattern = "T********")[[1]]
  if (!setequal(intersections[[i]], controle)) {
    stop("Le meilleur grand cercle change entre les pas de tracé 0,1° et 0,05°.")
  }
  if (!setequal(controle, interieur)) {
    stop("Le meilleur grand cercle touche une frontière sans traverser l'intérieur.")
  }
  list(grille = grille, local = local, meilleur_grille = meilleur,
       meilleur = local[i, ], pays = controle, ligne = fin)
}

theme_article <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#233A4D"),
          plot.subtitle = element_text(size = 11, colour = "#536B7B", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#647782", hjust = 0),
          plot.margin = margin(15, 15, 15, 15),
          panel.grid.minor = element_blank())
}

carte_trajet <- function(pays, touches, ligne, titre, sous_titre) {
  projection <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
  fond <- pays |>
    mutate(selection = row_number() %in% touches) |>
    st_wrap_dateline(options = c("WRAPDATELINE=YES", "DATELINEOFFSET=180")) |>
    st_transform(projection)
  trajet <- st_sfc(ligne, crs = 4326) |> st_transform(projection)
  ggplot() +
    geom_sf(data = fond, aes(fill = selection), colour = "#F5F7F7", linewidth = 0.12) +
    geom_sf(data = trajet, colour = "#D54E37", linewidth = 0.75) +
    scale_fill_manual(values = c("FALSE" = "#D2DDE0", "TRUE" = "#4883A4"), guide = "none") +
    coord_sf(crs = projection, expand = FALSE) +
    labs(title = titre, subtitle = sous_titre,
         caption = "Natural Earth 1:10m · Bleu : entité rencontrée · Rouge : trajet\nPays et territoires comptés séparément ; Antarctique exclu.") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#233A4D"),
          plot.subtitle = element_text(size = 11, colour = "#536B7B", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#647782", hjust = 0),
          plot.margin = margin(15, 15, 15, 15),
          panel.background = element_rect(fill = "#EEF4F6", colour = NA))
}

graphique_profils <- function(grille) {
  n <- length(grille$complets)
  profil <- bind_rows(
    data.frame(type = "Parallèles", angle = grille$latitudes,
               nombre = lengths(grille$paralleles)),
    data.frame(type = "Méridiens complets", angle = grille$longitudes[seq_len(n)],
               nombre = lengths(grille$complets))
  ) |>
    mutate(type = factor(type, levels = c("Parallèles", "Méridiens complets")))
  ggplot(profil, aes(x = angle, y = nombre)) +
    geom_line(colour = "#35718F", linewidth = 0.65) +
    facet_wrap(~type, ncol = 1, scales = "free_x") +
    labs(title = "Combien de pays et territoires rencontrés ?",
         subtitle = "Recherche par pas de 0,1° ; un méridien complet utilise aussi son opposé",
         x = "Latitude (en haut) ou longitude (en bas), en degrés", y = "Nombre d'entités",
         caption = "Natural Earth 1:10m · Intersections avec les contours ; Antarctique exclu.") +
    theme_article() + theme(panel.grid.major.x = element_blank(),
                            strip.text = element_text(face = "bold", colour = "#233A4D"))
}

main <- function() {
  sf_use_s2(FALSE)
  pays <- lire_pays()
  travail <- st_set_crs(pays, NA)
  cat("Calcul des parallèles et méridiens...\n")
  grille <- calculer_grille(travail, 0.1)
  comparaison <- calculer_grille(travail, 0.25)
  p <- which.max(lengths(grille$paralleles))
  d <- which.max(lengths(grille$demi_meridiens))
  m <- which.max(lengths(grille$complets))
  cat("Recherche des grands cercles...\n")
  cercles <- calculer_cercles(travail)
  controles <- list(
    st_relate(paralleles(grille$latitudes[p]), travail, pattern = "T********")[[1]],
    st_relate(demi_meridiens(grille$longitudes[d]), travail, pattern = "T********")[[1]],
    union(st_relate(demi_meridiens(grille$longitudes[m]), travail, pattern = "T********")[[1]],
          st_relate(demi_meridiens(grille$longitudes[m + length(grille$complets)]), travail,
                    pattern = "T********")[[1]])
  )
  rencontres <- list(grille$paralleles[[p]], grille$demi_meridiens[[d]],
                     grille$complets[[m]], cercles$pays)
  if (!all(vapply(seq_len(3), function(i) setequal(controles[[i]], rencontres[[i]]), logical(1)))) {
    stop("Un trajet optimal touche une frontière sans traverser l'intérieur.")
  }
  noms <- c("parallele", "demi-meridien", "meridien-complet", "grand-cercle")
  detail <- do.call(rbind, lapply(seq_along(noms), function(i) {
    data.frame(trajet = noms[i], st_drop_geometry(pays[rencontres[[i]], ]))
  }))
  detail <- detail[order(detail$trajet, detail$NAME_FR), ]
  maxima <- data.frame(
    trajet = noms, nombre = lengths(rencontres),
    position = c(grille$latitudes[p], grille$longitudes[d],
                 grille$longitudes[m], cercles$meilleur$longitude),
    cap_initial = c(NA, NA, NA, cercles$meilleur$cap)
  )
  sensibilite <- data.frame(
    pas = c(0.25, 0.1),
    parallele = c(max(lengths(comparaison$paralleles)), max(lengths(grille$paralleles))),
    demi_meridien = c(max(lengths(comparaison$demi_meridiens)), max(lengths(grille$demi_meridiens))),
    meridien_complet = c(max(lengths(comparaison$complets)), max(lengths(grille$complets)))
  )
  dir.create("graphs", showWarnings = FALSE)
  write.csv(maxima, file.path("graphs", "maxima.csv"), row.names = FALSE, na = "")
  write.csv(detail, file.path("graphs", "entites.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(sensibilite, file.path("graphs", "sensibilite.csv"), row.names = FALSE)
  write.csv(cercles$grille, file.path("graphs", "cercles-grille.csv"), row.names = FALSE)
  write.csv(cercles$local, file.path("graphs", "cercles-local.csv"), row.names = FALSE)
  lat <- grille$latitudes[p]
  ligne_parallele <- st_linestring(cbind(seq(-180, 180, 1), lat))
  lon <- grille$longitudes[m]
  oppose <- grille$longitudes[m + length(grille$complets)]
  ligne_meridien <- st_multilinestring(list(
    cbind(lon, seq(-90, 90, 1)), cbind(oppose, seq(-90, 90, 1))))
  cartes <- list(
    carte_trajet(pays, rencontres[[1]], ligne_parallele, "Un tour du monde sur un parallèle",
                 sprintf("%.1f° de latitude : %d pays et territoires rencontrés", lat, length(rencontres[[1]]))),
    carte_trajet(pays, rencontres[[3]], ligne_meridien, "Un tour du monde par les pôles",
                 sprintf("%.1f° et %.1f° : %d pays et territoires rencontrés",
                         lon, oppose, length(rencontres[[3]]))),
    carte_trajet(pays, rencontres[[4]], cercles$ligne, "Un grand cercle en diagonale",
                 sprintf("Départ à %.1f° de longitude sur l'équateur, cap initial %.1f° : %d entités",
                         cercles$meilleur$longitude, cercles$meilleur$cap, length(rencontres[[4]])))
  )
  for (i in seq_along(cartes)) {
    ggsave(file.path("graphs", paste0(c("parallele", "meridien", "grand-cercle")[i], ".png")),
           cartes[[i]], width = 14, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  }
  ggsave(file.path("graphs", "profils.png"), graphique_profils(grille),
         width = 13, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  print(maxima)
  print(sensibilite)
  cat("Grille des grands cercles :", cercles$meilleur_grille$nombre,
      "; recherche locale :", cercles$meilleur$nombre, "\n")
}

if (sys.nframe() == 0) main()
