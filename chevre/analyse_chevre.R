library(ggplot2)
library(sf)

verifier_point <- function(x, y) {
  if (length(x) != 1L || length(y) != 1L || !is.finite(x) || !is.finite(y) ||
      x < 0 || x > 1 || y < 0 || y > 1) {
    stop("Le point d'attache doit se trouver dans le carré unité.")
  }
}

primitive_cercle <- function(t, r) {
  if (r == 0) return(0)
  t <- min(r, max(0, t))
  (t * sqrt(max(0, r^2 - t^2)) + r^2 * asin(t / r)) / 2
}

aire_quadrant <- function(largeur, hauteur, r) {
  if (r == 0 || largeur == 0 || hauteur == 0) return(0)
  limite <- min(largeur, r)
  seuil <- sqrt(max(0, r^2 - hauteur^2))
  if (limite <= seuil) return(hauteur * limite)
  hauteur * seuil + primitive_cercle(limite, r) - primitive_cercle(seuil, r)
}

aire_accessible <- function(x, y, r) {
  verifier_point(x, y)
  if (length(r) != 1L || !is.finite(r) || r < 0) stop("Le rayon doit être positif ou nul.")
  aire_quadrant(x, y, r) + aire_quadrant(x, 1 - y, r) +
    aire_quadrant(1 - x, y, r) + aire_quadrant(1 - x, 1 - y, r)
}

longueur_pour_surface <- function(x, y, proportion = 0.5) {
  verifier_point(x, y)
  if (length(proportion) != 1L || !is.finite(proportion) ||
      proportion < 0 || proportion > 1) stop("La proportion doit être comprise entre 0 et 1.")
  if (proportion == 0) return(0)
  maximum <- sqrt(max(x, 1 - x)^2 + max(y, 1 - y)^2)
  if (proportion == 1) return(maximum)
  uniroot(function(r) aire_accessible(x, y, r) - proportion,
          interval = c(0, maximum), tol = 1e-12)$root
}

calculer_grille <- function(n = 101L, proportion = 0.5) {
  if (length(n) != 1L || !is.finite(n) || n < 2 || n != floor(n)) {
    stop("La grille doit contenir au moins deux valeurs par axe.")
  }
  coordonnees <- seq(0, 1, length.out = n)
  resultat <- expand.grid(x = coordonnees, y = coordonnees)
  resultat$r <- mapply(longueur_pour_surface, resultat$x, resultat$y,
                       MoreArgs = list(proportion = proportion))
  resultat
}

forme_accessible <- function(x, y, r) {
  verifier_point(x, y)
  if (length(r) != 1L || !is.finite(r) || r <= 0) stop("Le rayon de la figure doit être positif.")
  carre <- st_sfc(st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))))
  disque <- st_buffer(st_sfc(st_point(c(x, y))), dist = r, nQuadSegs = 256)
  st_sf(geometry = st_intersection(carre, disque))
}

theme_article <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#60766F", hjust = 0),
          panel.grid.minor = element_blank(), plot.margin = margin(12, 12, 12, 12))
}

carte_position <- function(x, y, r, sous_titre = NULL) {
  forme <- forme_accessible(x, y, r)
  ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
             fill = "#F5F0DE", colour = NA) +
    geom_sf(data = forme, fill = "#9FD5AE", colour = NA) +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
             fill = NA, colour = "#264D41", linewidth = 0.8) +
    annotate("segment", x = x, y = y, xend = x, yend = y + r,
             colour = "#365E53", linetype = "dashed", linewidth = 0.65) +
    annotate("point", x = x, y = y, size = 3.2, colour = "#173B32") +
    coord_sf(xlim = c(-0.04, 1.04), ylim = c(-0.04, 1.04), expand = FALSE) +
    labs(subtitle = sous_titre) +
    theme_void(base_size = 12) +
    theme(plot.subtitle = element_text(size = 11, face = "bold", colour = "#193C36",
                                       hjust = 0.5, margin = margin(b = 8)))
}

graphe_courbe <- function(bord, position = NULL) {
  courbe <- ggplot(bord, aes(x = x, y = r)) +
    geom_line(colour = "#257A66", linewidth = 1.2) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
    scale_y_continuous(limits = c(0.55, 0.82), labels = scales::label_number(accuracy = 0.01)) +
    labs(title = "La corde le long d'un côté",
         subtitle = "Pour atteindre la moitié de la surface",
         x = "Position sur le côté (longueur du côté = 1)",
         y = "Longueur de corde / côté") +
    theme_article()
  if (!is.null(position)) {
    courbe <- courbe +
      annotate("point", x = position, y = longueur_pour_surface(position, 0),
               colour = "#D45E39", size = 3.5)
  }
  courbe
}

graphe_carte <- function(grille) {
  min_theorique <- sqrt(0.5 / pi)
  ggplot(grille, aes(x = x, y = y, fill = r)) +
    geom_raster(interpolate = FALSE) +
    annotate("rect", xmin = min_theorique, xmax = 1 - min_theorique,
             ymin = min_theorique, ymax = 1 - min_theorique,
             fill = NA, colour = "white", linetype = "dashed", linewidth = 0.75) +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    scale_fill_gradientn(colours = c("#176C5A", "#7EC8A0", "#F2D992", "#DC8A58"),
                         name = "Corde / côté", limits = c(0.39, 0.80)) +
    labs(title = "Et si le piquet était dans le champ ?",
         subtitle = "Longueur pour atteindre la moitié du carré · zone optimale en pointillés",
         x = "Position horizontale / côté", y = "Position verticale / côté",
         caption = "Calcul exact de l'aire et résolution numérique · grille de 101 × 101 positions") +
    theme_article() + theme(legend.position = "right")
}

dessiner_animation <- function(bord, chemin) {
  ffmpeg <- Sys.which("ffmpeg")
  if (!nzchar(ffmpeg)) stop("ffmpeg est nécessaire pour créer l'animation.")
  temporaire <- tempfile("chevre-frames-")
  dir.create(temporaire)
  on.exit(unlink(temporaire, recursive = TRUE), add = TRUE)
  positions <- c(seq(0, 1, length.out = 41), seq(1, 0, length.out = 41)[2:40])
  for (i in seq_along(positions)) {
    x <- positions[i]
    r <- longueur_pour_surface(x, 0)
    fichier <- file.path(temporaire, sprintf("frame-%03d.png", i))
    ragg::agg_png(fichier, width = 1200, height = 600, res = 120, background = "white")
    gridExtra::grid.arrange(
      graphe_courbe(bord, x),
      carte_position(x, 0, r, sprintf("Position %.3f · corde %.4f", x, r)),
      ncol = 2, widths = c(1.15, 1)
    )
    grDevices::dev.off()
  }
  entree <- file.path(temporaire, "frame-%03d.png")
  palette <- file.path(temporaire, "palette.png")
  statut <- system2(ffmpeg, c("-y", "-v", "error", "-framerate", "12", "-i", shQuote(entree),
                              "-vf", "palettegen", shQuote(palette)))
  if (!identical(statut, 0L)) stop("Échec de la création de la palette ffmpeg.")
  statut <- system2(ffmpeg, c("-y", "-v", "error", "-framerate", "12", "-i", shQuote(entree),
                              "-i", shQuote(palette), "-lavfi", "paletteuse",
                              "-loop", "0", shQuote(normalizePath(chemin, mustWork = FALSE))))
  if (!identical(statut, 0L) || !file.exists(chemin)) stop("Échec de la création de l'animation.")
}

main <- function() {
  coin <- longueur_pour_surface(0, 0)
  milieu <- longueur_pour_surface(0.5, 0)
  centre <- longueur_pour_surface(0.5, 0.5)
  cas <- data.frame(
    position = c("Coin", "Milieu du côté", "Centre du carré"),
    x = c(0, 0.5, 0.5), y = c(0, 0, 0.5),
    longueur = c(coin, milieu, centre),
    aire = c(aire_accessible(0, 0, coin), aire_accessible(0.5, 0, milieu),
             aire_accessible(0.5, 0.5, centre))
  )
  bord <- data.frame(x = seq(0, 1, length.out = 201))
  bord$r <- vapply(bord$x, longueur_pour_surface, numeric(1), y = 0)
  message("Calcul de la carte des positions...")
  grille <- calculer_grille()
  if (max(abs(vapply(seq_len(nrow(grille)), function(i) {
    aire_accessible(grille$x[i], grille$y[i], grille$r[i]) - 0.5
  }, numeric(1)))) > 1e-9) stop("La carte ne respecte pas la surface demandée.")
  dir.create("graphs", showWarnings = FALSE)
  write.csv(cas, file.path("graphs", "cas.csv"), row.names = FALSE)
  write.csv(bord, file.path("graphs", "bord.csv"), row.names = FALSE)
  write.csv(grille, file.path("graphs", "positions.csv"), row.names = FALSE)
  panneaux <- lapply(seq_len(nrow(cas)), function(i) {
    carte_position(cas$x[i], cas$y[i], cas$longueur[i],
                   sprintf("%s · corde %.4f", cas$position[i], cas$longueur[i]))
  })
  grDevices::pdf(NULL)
  comparatif <- gridExtra::arrangeGrob(grobs = panneaux, ncol = 3,
                                        top = grid::textGrob("Trois positions, une moitié de champ",
                                          gp = grid::gpar(fontsize = 19, fontface = "bold",
                                                          col = "#193C36")))
  grDevices::dev.off()
  ggsave(file.path("graphs", "trois-positions.png"), comparatif,
         width = 12, height = 5, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "bord.png"), graphe_courbe(bord),
         width = 9, height = 6, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "carte.png"), graphe_carte(grille),
         width = 9, height = 7, dpi = 180, bg = "white", device = ragg::agg_png)
  message("Création de l'animation...")
  dessiner_animation(bord, file.path("graphs", "animation.gif"))
  print(cas)
}

if (sys.nframe() == 0) main()
