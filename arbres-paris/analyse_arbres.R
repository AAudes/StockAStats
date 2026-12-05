library(sf)
library(ggplot2)
library(dplyr)

couleurs_genres <- c(
  Platanus = "#0072B2", Aesculus = "#D55E00", Tilia = "#009E73",
  Acer = "#8856A7", Styphnolobium = "#A07800", Prunus = "#CC4E87",
  Quercus = "#985D36", Pinus = "#00A2AD", "Autres / inconnu" = "#858B89"
)
noms_genres <- c(
  Platanus = "Platanes", Aesculus = "Marronniers", Tilia = "Tilleuls",
  Acer = "Érables", Styphnolobium = "Sophoras", Prunus = "Prunus",
  Quercus = "Chênes", Pinus = "Pins", "Autres / inconnu" = "Autres / inconnu"
)

classer_genres <- function(genre) {
  principaux <- names(couleurs_genres)[names(couleurs_genres) != "Autres / inconnu"]
  facteur <- ifelse(!is.na(genre) & genre %in% principaux, genre, "Autres / inconnu")
  factor(facteur, levels = names(couleurs_genres))
}

lire_arbres <- function(path = file.path("data", "arbres.csv.gz")) {
  if (!file.exists(path)) stop("Données des arbres introuvables : ", path)
  arbres <- readr::read_delim(
    path, delim = ";", show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character(),
                            hauteurenm = readr::col_double(),
                            circonferenceencm = readr::col_double())
  )
  colonnes <- c("idbase", "typeemplacement", "domanialite", "genre",
                "hauteurenm", "circonferenceencm", "geo_point_2d")
  if (!all(colonnes %in% names(arbres)) || nrow(readr::problems(arbres)) > 0 ||
      anyNA(arbres$idbase) || anyDuplicated(arbres$idbase)) {
    stop("Données des arbres incomplètes, illisibles ou identifiants dupliqués.")
  }
  if (anyNA(arbres$typeemplacement) || any(arbres$typeemplacement != "Arbre")) {
    stop("Le fichier contient des emplacements qui ne sont pas identifiés comme arbres.")
  }
  coords <- strsplit(arbres$geo_point_2d, ",", fixed = TRUE)
  if (any(lengths(coords) != 2)) stop("Coordonnées manquantes ou mal formées.")
  latitude <- suppressWarnings(as.numeric(vapply(coords, `[`, character(1), 1)))
  longitude <- suppressWarnings(as.numeric(vapply(coords, `[`, character(1), 2)))
  if (any(!is.finite(latitude) | !is.finite(longitude)) ||
      any(abs(latitude) > 90 | abs(longitude) > 180)) {
    stop("Coordonnées géographiques invalides.")
  }
  arbres$latitude <- latitude
  arbres$longitude <- longitude
  st_as_sf(arbres, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
    st_transform(2154)
}

lire_zones <- function() {
  arr <- st_read(file.path("data", "arrondissements.geojson"), quiet = TRUE) |>
    st_transform(2154) |> st_make_valid()
  bois <- st_read(file.path("data", "bois.geojson"), quiet = TRUE) |>
    st_transform(2154) |> st_make_valid()
  if (nrow(arr) != 20 || !setequal(arr$c_ar, 1:20) ||
      nrow(bois) != 2 || !setequal(bois$nom_ev, c("BOIS DE BOULOGNE", "BOIS DE VINCENNES"))) {
    stop("Périmètres des arrondissements ou des bois incorrects.")
  }
  list(arrondissements = arr, bois = bois)
}

attribuer_zones <- function(arbres, arrondissements, bois) {
  if (st_crs(arbres) != st_crs(arrondissements) || st_crs(arbres) != st_crs(bois)) {
    stop("Les systèmes de coordonnées doivent être identiques.")
  }
  correspondances <- st_intersects(arbres, arrondissements)
  if (any(lengths(correspondances) > 1)) {
    stop("Des arbres appartiennent à plusieurs arrondissements : vérifier les limites.")
  }
  arrondissement <- vapply(correspondances, function(i) {
    if (length(i) == 0) NA_integer_ else as.integer(arrondissements$c_ar[i])
  }, integer(1))
  arbres$c_ar <- arrondissement
  arbres$dans_bois <- lengths(st_intersects(arbres, bois)) > 0
  arbres
}

resumer_donnees <- function(arbres, arrondissements, bois) {
  if (anyDuplicated(arrondissements$c_ar)) stop("Arrondissements dupliqués.")
  paris <- arbres[!is.na(arbres$c_ar), ]
  hors_bois <- paris[!paris$dans_bois, ]
  if (nrow(hors_bois) == 0) stop("Aucun arbre dans le périmètre étudié.")
  emprises <- st_difference(st_geometry(arrondissements), st_union(st_geometry(bois)))
  surfaces <- data.frame(
    c_ar = arrondissements$c_ar,
    surface_avec_bois_km2 = as.numeric(st_area(arrondissements)) / 1e6,
    surface_hors_bois_km2 = as.numeric(st_area(emprises)) / 1e6
  )
  if (any(!is.finite(surfaces$surface_hors_bois_km2) | surfaces$surface_hors_bois_km2 <= 0)) {
    stop("Surface d'arrondissement invalide.")
  }
  complet <- st_drop_geometry(paris) |> count(c_ar, name = "arbres_avec_bois")
  urbain <- st_drop_geometry(hors_bois) |> count(c_ar, name = "arbres_hors_bois")
  chiffres <- surfaces |>
    left_join(complet, by = "c_ar") |>
    left_join(urbain, by = "c_ar") |>
    mutate(arbres_avec_bois = coalesce(arbres_avec_bois, 0L),
           arbres_hors_bois = coalesce(arbres_hors_bois, 0L),
           densite_avec_bois = arbres_avec_bois / surface_avec_bois_km2,
           densite_hors_bois = arbres_hors_bois / surface_hors_bois_km2) |>
    arrange(c_ar)
  genres <- st_drop_geometry(hors_bois) |>
    filter(!is.na(genre), nzchar(trimws(genre))) |>
    count(genre, sort = TRUE, name = "nombre") |>
    mutate(part_pourcent = 100 * nombre / nrow(hors_bois))
  domaines <- st_drop_geometry(hors_bois) |>
    count(domanialite, sort = TRUE, name = "nombre") |>
    mutate(part_pourcent = 100 * nombre / nrow(hors_bois))
  hauteurs <- hors_bois$hauteurenm
  if (!any(!is.na(hauteurs) & hauteurs > 0)) stop("Aucune hauteur positive disponible.")
  indicateurs <- data.frame(
    arbres_source = nrow(arbres), arbres_dans_paris = nrow(paris),
    arbres_hors_paris = sum(is.na(arbres$c_ar)),
    arbres_dans_bois = sum(paris$dans_bois), arbres_hors_bois = nrow(hors_bois),
    genres_renseignes = sum(genres$nombre),
    hauteurs_positives = sum(!is.na(hauteurs) & hauteurs > 0),
    hauteur_mediane_m = median(hauteurs[!is.na(hauteurs) & hauteurs > 0])
  )
  list(arbres = hors_bois, arrondissements = chiffres, genres = genres, domaines = domaines,
       indicateurs = indicateurs)
}

theme_article <- function() {
  theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#60766F", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

dessiner_arbres <- function(resultats, zones) {
  points <- st_coordinates(resultats$arbres)
  donnees <- data.frame(x = points[, 1], y = points[, 2],
                        genre = classer_genres(resultats$arbres$genre))
  set.seed(42)
  donnees <- donnees[sample.int(nrow(donnees)), ]
  ggplot() +
    geom_sf(data = zones$arrondissements, fill = "#F5F4EA", colour = "#D3DCD2", linewidth = 0.3) +
    geom_sf(data = zones$bois, fill = "#E1E9DD", colour = "#A9BBAB", linewidth = 0.3) +
    geom_point(data = donnees, aes(x, y, colour = genre), alpha = 0.7, size = 0.2) +
    scale_colour_manual(values = couleurs_genres, labels = noms_genres, name = NULL,
                        drop = FALSE, guide = guide_legend(nrow = 3, byrow = TRUE,
                                                          override.aes = list(alpha = 1, size = 4))) +
    coord_sf(crs = st_crs(2154), expand = FALSE) +
    labs(title = "Les arbres de Paris, par genre botanique",
         subtitle = "Un point par arbre recensé · hors périmètres des deux bois",
         caption = "Source : Ville de Paris / Paris Data, ODbL · Données du 4 décembre 2026") +
    theme_article() +
    theme(legend.position = "bottom", legend.text = element_text(size = 10))
}

dessiner_densite <- function(resultats, zones) {
  carte <- zones$arrondissements |>
    left_join(resultats$arrondissements, by = "c_ar")
  carte_sans_bois <- carte
  st_geometry(carte_sans_bois) <- st_difference(st_geometry(carte), st_union(st_geometry(zones$bois)))
  labels <- st_sf(st_drop_geometry(carte_sans_bois),
                  geometry = st_point_on_surface(st_geometry(carte_sans_bois)))
  labels$etiquette <- sprintf("%s\n%s", ifelse(labels$c_ar == 1, "1er", paste0(labels$c_ar, "e")),
                              format(round(labels$densite_hors_bois), big.mark = " ", scientific = FALSE))
  labels$couleur <- ifelse(labels$densite_hors_bois >= 2300, "white", "#17382F")
  ggplot() +
    geom_sf(data = carte_sans_bois, aes(fill = densite_hors_bois),
            colour = "white", linewidth = 0.55) +
    geom_sf(data = zones$bois, fill = "#E8E8E1", colour = "#C4C9C0", linewidth = 0.3) +
    geom_sf_text(data = labels, aes(label = etiquette, colour = couleur),
                 size = 3.3, fontface = "bold", lineheight = 0.95) +
    scale_colour_identity() +
    scale_fill_gradientn(colours = c("#EDF5D5", "#B6D999", "#63AF7B", "#187358"),
                         labels = scales::label_number(big.mark = " ", accuracy = 1),
                         name = "Arbres / km²") +
    coord_sf(crs = st_crs(2154), expand = FALSE) +
    labs(title = "Combien d'arbres recensés par km² ?",
         subtitle = "Par arrondissement, hors périmètres des deux bois",
         caption = "Source : Ville de Paris / Paris Data, ODbL · Contours administratifs et bois") +
    theme_article() +
    theme(legend.position = "bottom", legend.key.width = grid::unit(2, "cm"))
}

dessiner_genres <- function(resultats) {
  genres <- head(resultats$genres, 10)
  genres$genre <- factor(genres$genre, levels = rev(genres$genre))
  ggplot(genres, aes(x = nombre, y = genre)) +
    geom_col(aes(fill = classer_genres(as.character(genre))), width = 0.72) +
    scale_fill_manual(values = couleurs_genres, guide = "none") +
    geom_text(aes(label = format(nombre, big.mark = " ", scientific = FALSE)),
              hjust = -0.15, colour = "#28483D", size = 3.8) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.18)),
                       labels = scales::label_number(big.mark = " ")) +
    labs(title = "Les genres les plus présents dans le fichier",
         subtitle = "Arbres recensés dans Paris hors bois · noms botaniques",
         x = "Nombre d'arbres recensés", y = NULL,
         caption = "Source : Ville de Paris / Paris Data, ODbL · Un genre peut regrouper plusieurs espèces") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66", margin = margin(b = 12)),
          plot.caption = element_text(size = 8, colour = "#60766F", hjust = 0),
          axis.text.y = element_text(face = "italic", colour = "#193C36", size = 11),
          panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          plot.margin = margin(15, 15, 15, 15))
}

main <- function() {
  zones <- lire_zones()
  arbres <- attribuer_zones(lire_arbres(), zones$arrondissements, zones$bois)
  resultats <- resumer_donnees(arbres, zones$arrondissements, zones$bois)
  dir.create("graphs", showWarnings = FALSE)
  write.csv(resultats$arrondissements, file.path("graphs", "arrondissements.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultats$genres, file.path("graphs", "genres.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultats$domaines, file.path("graphs", "domaines.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultats$indicateurs, file.path("graphs", "indicateurs.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  ggsave(file.path("graphs", "arbres.png"), dessiner_arbres(resultats, zones),
         width = 11, height = 9, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "densite.png"), dessiner_densite(resultats, zones),
         width = 11, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "genres.png"), dessiner_genres(resultats),
         width = 10, height = 6.5, dpi = 180, bg = "white", device = ragg::agg_png)
  print(resultats$indicateurs)
  print(resultats$arrondissements)
  print(head(resultats$genres, 10))
}

if (sys.nframe() == 0) main()
