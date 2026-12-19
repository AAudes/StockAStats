source("simulation.R", encoding = "UTF-8")
library(ggplot2)

theme_article <- function() {
  theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 19, colour = "#193C36"),
          plot.subtitle = element_text(colour = "#526D66"),
          panel.grid.minor = element_blank(),
          plot.caption = element_text(colour = "#526D66", hjust = 0))
}

dessiner_animation <- function(chemin) {
  ffmpeg <- Sys.which("ffmpeg")
  if (!nzchar(ffmpeg)) stop("ffmpeg est nécessaire pour créer l'animation.")
  dossier <- tempfile("files-caisse-")
  dir.create(dossier)
  on.exit(unlink(dossier, recursive = TRUE), add = TRUE)
  initiale <- faire_file(rep(5, 4), rep(30, 4))
  autre <- faire_file(50, 190)
  resultat <- evaluer_situation(initiale, autre, 30)
  stopifnot(resultat$rester == 150, resultat$clients == 220)

  dessiner_file <- function(file, instant, y, contient_client, fin_client) {
    restant <- clients_restants(file, instant)
    if (nrow(restant)) {
      for (i in seq_len(nrow(restant))) {
        x <- i
        rect(x - 0.32, y - 0.25, x + 0.32, y + 0.25,
             col = "#A7C9C1", border = "#426D63", lwd = 1.5)
        text(x, y, restant$articles[i], cex = 0.85, col = "#193C36")
      }
    }
    if (contient_client && instant < fin_client) {
      x <- nrow(restant) + 1
      rect(x - 0.32, y - 0.25, x + 0.32, y + 0.25,
           col = "#EA9A75", border = "#A84424", lwd = 2)
      text(x, y, "vous", cex = 0.75, font = 2, col = "#702D1C")
    }
    rect(0.1, y - 0.32, 0.55, y + 0.32, col = "#264D41", border = NA)
  }
  instants <- c(seq(0, 225, by = 5), rep(225, 7))
  for (i in seq_along(instants)) {
    t <- instants[i]
    ragg::agg_png(file.path(dossier, sprintf("frame-%03d.png", i)),
                  width = 1100, height = 700, res = 120, background = "white")
    par(mfrow = c(2, 1), mar = c(0.5, 1, 2, 1), oma = c(2, 0, 3, 0))
    for (strategie in c("Rester", "Changer pour la file la plus courte")) {
      change <- strategie != "Rester" && t >= 60
      fini <- if (change) resultat$clients else resultat$rester
      plot.new()
      plot.window(xlim = c(-0.2, 6), ylim = c(0.2, 2.8), xaxs = "i", yaxs = "i")
      title(main = strategie, adj = 0, col.main = "#193C36", cex.main = 1.05)
      dessiner_file(initiale, t, 2, !change, fini)
      dessiner_file(autre, t, 0.8, change && t >= 70, fini)
      if (change && t < 70) text(3.4, 1.4, "Vous changez de file…",
                                 col = "#A84424", font = 2)
      if (t >= fini) text(3.1, 1.4, sprintf("Terminé à %d s", fini),
                          col = "#A84424", font = 2)
      text(5.8, 2, "File A", adj = 1, col = "#426D63")
      text(5.8, 0.8, "File B", adj = 1, col = "#426D63")
    }
    mtext(sprintf("Deux files, deux choix — temps écoulé : %d s", t),
          outer = TRUE, side = 3, line = 0.6, font = 2, cex = 1.15, col = "#193C36")
    mtext("Chaque rectangle représente un client ; le nombre indique ses articles.",
          outer = TRUE, side = 1, line = 0.3, cex = 0.85, col = "#526D66")
    grDevices::dev.off()
  }
  entree <- file.path(dossier, "frame-%03d.png")
  palette <- file.path(dossier, "palette.png")
  statut <- system2(ffmpeg, c("-y", "-v", "error", "-framerate", "5",
                              "-i", shQuote(entree), "-vf", "palettegen",
                              shQuote(palette)))
  if (!identical(statut, 0L)) stop("Échec de la palette GIF.")
  statut <- system2(ffmpeg, c("-y", "-v", "error", "-framerate", "5",
                              "-i", shQuote(entree), "-i", shQuote(palette),
                              "-lavfi", "paletteuse", "-loop", "0",
                              shQuote(normalizePath(chemin, mustWork = FALSE))))
  if (!identical(statut, 0L) || !file.exists(chemin)) stop("Échec du GIF.")
}

dir.create("graphs", showWarnings = FALSE)
resultats <- simuler()
strategies <- c(rester = "Rester", clients = "Moins de clients",
                panier = "Estimer les paniers", oracle = "Oracle")
resume <- do.call(rbind, lapply(names(strategies), function(nom) {
  delta <- resultats$rester - resultats[[nom]]
  data.frame(strategie = nom, libelle = strategies[[nom]],
             attente_moyenne = mean(resultats[[nom]]),
             gain_moyen = mean(delta), gagne = mean(delta > 1e-8),
             perd = mean(delta < -1e-8), egal = mean(abs(delta) <= 1e-8),
             changements = if (nom %in% c("clients", "panier")) {
               mean(resultats[[paste0("change_", nom)]])
             } else NA_real_)
}))
write.csv(resume, "graphs/resume.csv", row.names = FALSE, fileEncoding = "UTF-8")

comparaisons <- do.call(rbind, lapply(c("clients", "panier"), function(nom) {
  data.frame(strategie = strategies[[nom]], gain = resultats$rester - resultats[[nom]],
             change = resultats[[paste0("change_", nom)]])
}))
comparaisons$strategie <- factor(comparaisons$strategie,
                                levels = strategies[c("clients", "panier")])
changements <- comparaisons[comparaisons$change, ]
gain <- ggplot(changements, aes(x = gain / 60, fill = strategie)) +
  geom_histogram(binwidth = 0.5, boundary = 0, colour = "white", alpha = 0.9) +
  geom_vline(xintercept = 0, colour = "#8B3E29", linewidth = 0.8) +
  facet_wrap(~ strategie, ncol = 1) +
  scale_fill_manual(values = c("#3D8D79", "#D98C62"), guide = "none") +
  labs(title = "Changer de file : gain ou mauvaise surprise ?",
       subtitle = "Uniquement les situations où la stratégie décide de changer",
       x = "Minutes gagnées par rapport à rester (négatif = temps perdu)",
       y = "Nombre de simulations",
       caption = "10 000 situations simulées, mêmes clients pour les deux stratégies · modèle fictif") +
  theme_article()
ggsave("graphs/gains.png", gain, width = 10, height = 7, dpi = 150, bg = "white")

resume$libelle <- factor(resume$libelle, levels = rev(strategies))
moyennes <- ggplot(resume, aes(x = attente_moyenne / 60, y = libelle)) +
  geom_col(fill = "#479483", width = 0.65) +
  geom_text(aes(label = sprintf("%.2f min", attente_moyenne / 60)),
            hjust = -0.15, colour = "#193C36", size = 4) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Quelle stratégie fait gagner du temps ?",
       subtitle = "Temps moyen de l'entrée en file jusqu'à la fin du passage en caisse",
       x = "Temps moyen (minutes)", y = NULL,
       caption = "10 000 situations simulées · l'oracle connaît les durées futures : borne irréaliste") +
  theme_article()
ggsave("graphs/strategies.png", moyennes, width = 10, height = 5, dpi = 150, bg = "white")
dessiner_animation("graphs/files.gif")
print(resume)
