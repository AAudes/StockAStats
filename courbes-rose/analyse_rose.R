library(ggplot2)

verifier_entier_positif <- function(x, nom) {
  if (length(x) != 1L || !is.finite(x) || x < 1 || x != floor(x)) {
    stop(nom, " doit être un entier positif.")
  }
}

coordonnees_rose <- function(n, d, theta) {
  verifier_entier_positif(n, "n")
  verifier_entier_positif(d, "d")
  if (!is.numeric(theta) || any(!is.finite(theta))) {
    stop("theta doit contenir des valeurs numériques finies.")
  }
  rayon <- cos((n / d) * theta)
  data.frame(theta = theta, x = rayon * cos(theta), y = rayon * sin(theta))
}

courbe_rose <- function(n, d, points = 721L) {
  verifier_entier_positif(points, "points")
  if (points < 2) stop("Il faut au moins deux points.")
  theta <- seq(0, 2 * pi * d, length.out = points)
  resultat <- coordonnees_rose(n, d, theta)
  resultat$n <- n
  resultat$d <- d
  resultat$k <- n / d
  resultat$u <- seq(0, 1, length.out = points)
  resultat
}

donnees_rose <- function(max_n = 6L, max_d = 6L, points = 361L) {
  verifier_entier_positif(max_n, "max_n")
  verifier_entier_positif(max_d, "max_d")
  verifier_entier_positif(points, "points")
  parametres <- expand.grid(n = seq_len(max_n), d = seq_len(max_d))
  resultat <- lapply(seq_len(nrow(parametres)), function(i) {
    courbe_rose(parametres$n[i], parametres$d[i], points)
  })
  do.call(rbind, resultat)
}

theme_fleurs <- function() {
  theme_minimal(base_size = 10) +
    theme(
      plot.title = element_text(face = "bold", colour = "#193C36", size = 18),
      plot.subtitle = element_text(colour = "#526D66"),
      strip.background = element_rect(fill = "#E8F1EB", colour = NA),
      strip.text = element_text(face = "bold", colour = "#193C36", size = 8),
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      panel.spacing = grid::unit(2, "mm"),
      plot.margin = margin(10, 10, 10, 10)
    )
}

graphe_roses <- function(donnees, progression = NULL) {
  if (is.null(progression)) {
    trace <- donnees
    points <- NULL
  } else {
    trace <- donnees[donnees$u <= progression, ]
    parametres <- unique(donnees[c("n", "d")])
    points <- do.call(rbind, lapply(seq_len(nrow(parametres)), function(i) {
      p <- parametres[i, ]
      theta <- progression * 2 * pi * p$d
      xy <- coordonnees_rose(p$n, p$d, theta)
      data.frame(n = p$n, d = p$d, x = xy$x, y = xy$y)
    }))
  }
  p <- ggplot(trace, aes(x = x, y = y, group = interaction(n, d))) +
    geom_path(colour = "#287C74", linewidth = 0.45, lineend = "round") +
    facet_grid(d ~ n, labeller = label_both) +
    coord_equal(xlim = c(-1.08, 1.08), ylim = c(-1.08, 1.08), expand = FALSE) +
    labs(
      title = "Une famille de courbes de Rose",
      subtitle = "r = cos((n/d) theta) · chaque panneau indique le rapport n/d",
      caption = "Les fractions équivalentes produisent la même forme, parcourue un nombre différent de fois."
    ) +
    theme_fleurs()
  if (!is.null(points)) {
    p <- p + geom_point(
      data = points, aes(x = x, y = y), inherit.aes = FALSE,
      colour = "#E36B45", size = 1.1
    )
  }
  p
}

creer_animation <- function(donnees, sortie, frames = 48L) {
  verifier_entier_positif(frames, "frames")
  if (frames < 2) stop("Il faut au moins deux images.")
  ffmpeg <- Sys.which("ffmpeg")
  if (!nzchar(ffmpeg)) stop("ffmpeg est nécessaire pour créer l'animation.")
  temporaire <- tempfile("rose-frames-")
  dir.create(temporaire)
  on.exit(unlink(temporaire, recursive = TRUE), add = TRUE)
  for (i in seq_len(frames)) {
    progression <- i / frames
    ggsave(
      file.path(temporaire, sprintf("frame-%03d.png", i)),
      graphe_roses(donnees, progression),
      width = 8, height = 8, dpi = 100, bg = "#FCFCF8",
      device = ragg::agg_png
    )
  }
  entree <- file.path(temporaire, "frame-%03d.png")
  palette <- file.path(temporaire, "palette.png")
  status <- system2(ffmpeg, c("-y", "-v", "error", "-framerate", "12",
                              "-i", shQuote(entree), "-vf", "palettegen",
                              shQuote(palette)))
  if (!identical(status, 0L)) stop("Échec de création de la palette ffmpeg.")
  status <- system2(ffmpeg, c("-y", "-v", "error", "-framerate", "12",
                              "-i", shQuote(entree), "-i", shQuote(palette),
                              "-lavfi", "paletteuse", "-loop", "0",
                              shQuote(normalizePath(sortie, mustWork = FALSE))))
  if (!identical(status, 0L) || !file.exists(sortie)) {
    stop("Échec de création de l'animation.")
  }
}

main <- function() {
  dir.create("graphs", showWarnings = FALSE)
  courbes <- donnees_rose()
  write.csv(courbes, "graphs/courbes.csv", row.names = FALSE)
  p <- graphe_roses(courbes)
  ggsave("graphs/grille-rose.png", p, width = 10, height = 10,
         dpi = 180, bg = "#FCFCF8", device = ragg::agg_png)
  creer_animation(courbes, "graphs/animation-rose.gif")
  message("36 courbes de Rose calculées et enregistrées.")
}

if (sys.nframe() == 0) main()
