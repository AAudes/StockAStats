library(sf)
library(ggplot2)
library(dplyr)
library(igraph)

classes_temps <- c("Moins de 2 min", "2 à 5 min", "5 à 10 min",
                   "10 à 15 min", "15 min ou plus", "Non relié")
couleurs_temps <- c("#126E63", "#66B59C", "#F2D477", "#ED9654", "#B94C48", "#B4B4B4")

classer_temps <- function(minutes) {
  resultat <- cut(minutes, breaks = c(-Inf, 2, 5, 10, 15, Inf), right = FALSE,
                  labels = classes_temps[1:5])
  resultat <- as.character(resultat)
  resultat[!is.finite(minutes)] <- "Non relié"
  factor(resultat, levels = classes_temps)
}

lire_donnees <- function() {
  toilettes <- st_read(file.path("data", "toilettes.geojson"), quiet = TRUE) |>
    st_transform(2154)
  arr <- st_read(file.path("data", "arrondissements.geojson"), quiet = TRUE) |>
    st_transform(2154) |> st_make_valid()
  reseau <- st_read(file.path("data", "reseau.gpkg"), quiet = TRUE) |>
    st_transform(2154)
  if (nrow(arr) != 20 || !setequal(arr$c_ar, 1:20) ||
      anyNA(toilettes$statut) || anyNA(toilettes$type) ||
      any(st_is_empty(toilettes)) || nrow(reseau) == 0) {
    stop("Données géographiques ou attributs incomplets.")
  }
  list(toilettes = toilettes, arr = arr, reseau = reseau)
}

selectionner_toilettes <- function(toilettes, arr) {
  correspondances <- st_intersects(toilettes, arr)
  if (any(lengths(correspondances) > 1)) stop("Toilette sur plusieurs arrondissements.")
  toilettes$c_ar <- vapply(correspondances, function(i) {
    if (length(i)) as.integer(arr$c_ar[i]) else NA_integer_
  }, integer(1))
  toilettes[toilettes$statut == "En service" &
              toilettes$type %in% c("Sanisette", "WC", "Lavatory") &
              !is.na(toilettes$c_ar), ]
}

construire_graphe <- function(reseau, pas_m = 25) {
  if (pas_m <= 0 || any(st_geometry_type(reseau) != "LINESTRING")) {
    stop("Le réseau doit être constitué de lignes et le pas doit être positif.")
  }
  coords <- st_coordinates(st_segmentize(st_geometry(reseau), dfMaxLength = pas_m))
  xy <- round(coords[, 1:2, drop = FALSE], 2)
  cle <- paste(xy[, 1], xy[, 2], sep = ":")
  uniques <- !duplicated(cle)
  sommets <- xy[uniques, , drop = FALSE]
  id <- match(cle, cle[uniques])
  suite <- which(coords[-nrow(coords), "L1"] == coords[-1, "L1"])
  from <- id[suite]
  to <- id[suite + 1L]
  longueur <- sqrt(rowSums((xy[suite, , drop = FALSE] -
                              xy[suite + 1L, , drop = FALSE])^2))
  valides <- from != to & longueur > 0
  if (!any(valides)) stop("Réseau sans segments utilisables.")
  aretes <- data.frame(from = as.character(from[valides]),
                       to = as.character(to[valides]), weight = longueur[valides])
  graphe <- graph_from_data_frame(aretes, directed = FALSE,
                                  vertices = data.frame(name = as.character(seq_len(nrow(sommets)))))
  points <- st_as_sf(data.frame(x = sommets[, 1], y = sommets[, 2]),
                     coords = c("x", "y"), crs = st_crs(reseau))
  list(graphe = graphe, points = points)
}

calculer_distances <- function(reseau, origines, destinations) {
  if (nrow(origines) == 0 || nrow(destinations) == 0) stop("Origines ou destinations absentes.")
  noeuds_o <- st_nearest_feature(origines, reseau$points)
  noeuds_d <- st_nearest_feature(destinations, reseau$points)
  raccord_o <- as.numeric(st_distance(origines, reseau$points[noeuds_o, ], by_element = TRUE))
  raccord_d <- as.numeric(st_distance(destinations, reseau$points[noeuds_d, ], by_element = TRUE))
  graphe <- add_vertices(reseau$graphe, 1, name = "source")
  couples <- as.vector(rbind(rep("source", length(noeuds_d)), as.character(noeuds_d)))
  graphe <- add_edges(graphe, couples, attr = list(weight = raccord_d))
  distances_noeuds <- as.numeric(distances(graphe, v = "source", to = V(graphe),
                                            weights = E(graphe)$weight))
  data.frame(distance_m = distances_noeuds[noeuds_o] + raccord_o,
             raccord_origine_m = raccord_o,
             raccord_destination_m_max = max(raccord_d))
}

creer_mailles <- function(arr, taille = 250) {
  grille <- st_sf(geometry = st_make_grid(arr, cellsize = taille, square = TRUE))
  mailles <- suppressWarnings(st_intersection(grille, arr["c_ar"]))
  mailles$surface_m2 <- as.numeric(st_area(mailles))
  mailles <- mailles[mailles$surface_m2 > 0, ]
  if (nrow(mailles) == 0) stop("Grille vide.")
  mailles
}

evaluer_mailles <- function(arr, toilettes, reseau, taille) {
  mailles <- creer_mailles(arr, taille)
  points <- suppressWarnings(st_point_on_surface(mailles))
  message("Calcul des distances pour ", nrow(mailles), " fragments de ", taille, " m...")
  distances <- calculer_distances(reseau, points, toilettes)
  mailles$minutes <- distances$distance_m / (4000 / 60)
  mailles$classe <- classer_temps(mailles$minutes)
  list(mailles = mailles, distances = distances)
}

resumer <- function(donnees, toilettes, mailles) {
  surfaces <- data.frame(c_ar = donnees$arr$c_ar,
                         surface_km2 = as.numeric(st_area(donnees$arr)) / 1e6)
  comptes <- st_drop_geometry(toilettes) |> count(c_ar, name = "nombre")
  par_arr <- surfaces |>
    left_join(comptes, by = "c_ar") |>
    mutate(nombre = coalesce(nombre, 0L), densite_km2 = nombre / surface_km2) |>
    arrange(c_ar)
  repartition <- st_drop_geometry(mailles) |>
    group_by(c_ar, classe) |>
    summarise(surface_m2 = sum(surface_m2), .groups = "drop") |>
    group_by(c_ar) |>
    mutate(part_surface = surface_m2 / sum(surface_m2)) |>
    ungroup()
  list(arrondissements = par_arr, repartition = repartition)
}

theme_carte <- function() {
  theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#60766F", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

carte_toilettes <- function(donnees, toilettes, stats) {
  arr <- left_join(donnees$arr, stats$arrondissements, by = "c_ar")
  labels <- suppressWarnings(st_point_on_surface(arr))
  labels$label <- paste0(labels$c_ar, ifelse(labels$c_ar == 1, "er", "e"))
  labels$couleur <- ifelse(labels$densite_km2 >= 11.5, "white", "#17382F")
  ggplot() +
    geom_sf(data = arr, aes(fill = densite_km2), colour = "white", linewidth = 0.5) +
    geom_sf(data = toilettes, colour = "#203B36", size = 0.8, alpha = 0.8) +
    geom_sf_text(data = labels, aes(label = label, colour = couleur),
                 size = 3.2, fontface = "bold") +
    scale_colour_identity() +
    scale_fill_gradientn(colours = c("#EFF5E1", "#B9DDA9", "#6BB795", "#1C786C"),
                         name = "Équipements / km²",
                         guide = guide_colourbar(barwidth = grid::unit(6, "cm"))) +
    coord_sf(crs = st_crs(2154), expand = FALSE) +
    labs(title = "Où sont les toilettes publiques à Paris ?",
         subtitle = "Équipements en service recensés · urinoirs exclus · bois inclus",
         caption = "Source : Ville de Paris / Paris Data, ODbL · Export du 5 décembre 2026") +
    theme_carte() + theme(legend.position = "bottom")
}

carte_temps <- function(donnees, toilettes, mailles) {
  ggplot() +
    geom_sf(data = mailles, aes(fill = classe), colour = NA) +
    geom_sf(data = donnees$arr, fill = NA, colour = "white", linewidth = 0.35) +
    geom_sf(data = toilettes, colour = "#263F3B", size = 0.3, alpha = 0.65) +
    scale_fill_manual(values = setNames(couleurs_temps, classes_temps),
                      drop = FALSE, name = NULL) +
    coord_sf(crs = st_crs(2154), expand = FALSE) +
    labs(title = "Combien de temps à pied ?",
         subtitle = "Estimation sur le réseau OSM · 4 km/h · un point par fragment de maille",
         caption = paste("Ville de Paris et contributeurs OpenStreetMap, ODbL ·",
                         "Horaires et fermetures temporaires non pris en compte")) +
    theme_carte() + theme(legend.position = "bottom",
                          legend.text = element_text(size = 8))
}

barres_temps <- function(stats) {
  repartition <- stats$repartition |>
    mutate(arrondissement = factor(c_ar, levels = 1:20,
                                   labels = paste0(1:20, ifelse(1:20 == 1, "er", "e"))))
  ggplot(repartition, aes(x = part_surface, y = arrondissement, fill = classe)) +
    geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
    scale_fill_manual(values = setNames(couleurs_temps, classes_temps),
                      drop = FALSE, name = NULL) +
    scale_x_continuous(labels = scales::label_percent(), expand = c(0, 0)) +
    labs(title = "Les arrondissements, surface par surface",
         subtitle = "Part de la surface selon le temps estimé · bois inclus",
         x = "Part de la surface de l'arrondissement", y = NULL,
         caption = "Ville de Paris et contributeurs OpenStreetMap, ODbL · Estimation, pas une mesure de fréquentation") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 19, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66"),
          plot.caption = element_text(size = 8, colour = "#60766F", hjust = 0),
          panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          legend.position = "bottom", legend.text = element_text(size = 8),
          plot.margin = margin(15, 15, 15, 15))
}

main <- function() {
  donnees <- lire_donnees()
  toilettes <- selectionner_toilettes(donnees$toilettes, donnees$arr)
  if (nrow(toilettes) == 0) stop("Aucune toilette en service dans Paris.")
  message("Construction du réseau piéton approché...")
  reseau <- construire_graphe(donnees$reseau)
  evaluation <- evaluer_mailles(donnees$arr, toilettes, reseau, 250)
  mailles <- evaluation$mailles
  distances <- evaluation$distances
  plus_fin <- evaluer_mailles(donnees$arr, toilettes, reseau, 125)$mailles
  sensibilite <- bind_rows(
    st_drop_geometry(mailles) |> mutate(taille_m = 250),
    st_drop_geometry(plus_fin) |> mutate(taille_m = 125)
  ) |>
    group_by(taille_m, classe) |>
    summarise(surface_m2 = sum(surface_m2), .groups = "drop") |>
    group_by(taille_m) |>
    mutate(part_surface = surface_m2 / sum(surface_m2)) |>
    ungroup()
  stats <- resumer(donnees, toilettes, mailles)
  indicateurs <- data.frame(
    source = nrow(donnees$toilettes), retenues = nrow(toilettes),
    mailles = nrow(mailles), part_non_reliee = sum(mailles$surface_m2[!is.finite(mailles$minutes)]) /
      sum(mailles$surface_m2),
    raccord_origine_max_m = max(distances$raccord_origine_m),
    raccord_destination_max_m = max(distances$raccord_destination_m_max)
  )
  dir.create("graphs", showWarnings = FALSE)
  write.csv(stats$arrondissements, file.path("graphs", "arrondissements.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(stats$repartition, file.path("graphs", "repartition.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(indicateurs, file.path("graphs", "indicateurs.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(sensibilite, file.path("graphs", "sensibilite.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  ggsave(file.path("graphs", "toilettes.png"), carte_toilettes(donnees, toilettes, stats),
         width = 11, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "temps.png"), carte_temps(donnees, toilettes, mailles),
         width = 11, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "repartition.png"), barres_temps(stats),
         width = 11, height = 9, dpi = 180, bg = "white", device = ragg::agg_png)
  print(indicateurs)
  print(stats$arrondissements)
  print(stats$repartition, n = 120)
}

if (sys.nframe() == 0) main()
