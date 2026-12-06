library(ggplot2)

verifier_entier_positif <- function(x, nom) {
  if (length(x) != 1L || !is.finite(x) || x < 1 || x != floor(x)) {
    stop(nom, " doit être un entier positif.")
  }
}

coordonnees_lissajous <- function(a, b, t) {
  verifier_entier_positif(a, "a")
  verifier_entier_positif(b, "b")
  if (!is.numeric(t) || any(!is.finite(t))) {
    stop("t doit contenir des valeurs numériques finies.")
  }
  data.frame(t = t, x = cos(a * t), y = sin(b * t))
}

courbe_lissajous <- function(a, b, points = 721L) {
  verifier_entier_positif(points, "points")
  if (points < 2) stop("Il faut au moins deux points.")
  t <- seq(0, 2 * pi, length.out = points)
  resultat <- coordonnees_lissajous(a, b, t)
  resultat$a <- a
  resultat$b <- b
  resultat$u <- seq(0, 1, length.out = points)
  resultat
}

donnees_lissajous <- function(max_a = 7L, max_b = 7L, points = 361L) {
  verifier_entier_positif(max_a, "max_a")
  verifier_entier_positif(max_b, "max_b")
  verifier_entier_positif(points, "points")
  parametres <- expand.grid(a = seq_len(max_a), b = seq_len(max_b))
  resultat <- lapply(seq_len(nrow(parametres)), function(i) {
    courbe_lissajous(parametres$a[i], parametres$b[i], points)
  })
  do.call(rbind, resultat)
}

theme_lissajous <- function() {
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

graphe_lissajous <- function(donnees, progression = NULL) {
  if (is.null(progression)) {
    trace <- donnees
    points <- NULL
  } else {
    trace <- donnees[donnees$u <= progression, ]
    parametres <- unique(donnees[c("a", "b")])
    points <- do.call(rbind, lapply(seq_len(nrow(parametres)), function(i) {
      p <- parametres[i, ]
      xy <- coordonnees_lissajous(p$a, p$b, progression * 2 * pi)
      data.frame(a = p$a, b = p$b, x = xy$x, y = xy$y)
    }))
  }
  p <- ggplot(trace, aes(x = x, y = y, group = interaction(a, b))) +
    geom_path(colour = "#287C74", linewidth = 0.45, lineend = "round") +
    facet_grid(b ~ a, labeller = label_both) +
    coord_equal(xlim = c(-1.08, 1.08), ylim = c(-1.08, 1.08), expand = FALSE) +
    labs(
      title = "49 trajectoires de Lissajous",
      subtitle = "x = cos(a t), y = sin(b t) · fréquences a et b",
      caption = "Des couples proportionnels tracent la même forme, avec un parcours plus rapide."
    ) +
    theme_lissajous()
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
  temporaire <- tempfile("lissajous-frames-")
  dir.create(temporaire)
  on.exit(unlink(temporaire, recursive = TRUE), add = TRUE)
  for (i in seq_len(frames)) {
    progression <- i / frames
    ggsave(
      file.path(temporaire, sprintf("frame-%03d.png", i)),
      graphe_lissajous(donnees, progression),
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
  courbes <- donnees_lissajous()
  write.csv(courbes, "graphs/courbes.csv", row.names = FALSE)
  p <- graphe_lissajous(courbes)
  ggsave("graphs/grille-lissajous.png", p, width = 10, height = 10,
         dpi = 180, bg = "#FCFCF8", device = ragg::agg_png)
  creer_animation(courbes, "graphs/animation-lissajous.gif")
  message("49 courbes de Lissajous calculées et enregistrées.")
}

if (sys.nframe() == 0) main()
