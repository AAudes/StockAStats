library(ggplot2)

conditions <- c("sans_signal", "avec_signal")
issues <- c("sans_signal", "avec_signal")

valider_effectifs <- function(donnees) {
  colonnes <- c("condition", "signal_suiveur", "effectif")
  if (!all(colonnes %in% names(donnees))) {
    stop("Le tableau doit contenir condition, signal_suiveur et effectif.")
  }
  if (nrow(donnees) != 4L ||
      !setequal(donnees$condition, conditions) ||
      !setequal(donnees$signal_suiveur, issues) ||
      anyDuplicated(paste(donnees$condition, donnees$signal_suiveur))) {
    stop("Le tableau doit contenir une seule ligne pour chaque case 2 x 2.")
  }
  if (anyNA(donnees$effectif) ||
      any(!is.finite(donnees$effectif)) ||
      any(donnees$effectif < 0) ||
      any(donnees$effectif != floor(donnees$effectif))) {
    stop("Les effectifs doivent être des entiers positifs ou nuls.")
  }
  donnees
}

lire_effectifs <- function(path) {
  donnees <- read.csv(
    path, sep = ";", stringsAsFactors = FALSE,
    fileEncoding = "UTF-8", check.names = FALSE
  )
  valider_effectifs(donnees)
}

calculer_resultats <- function(comptages) {
  comptages <- valider_effectifs(comptages)
  comptages$condition <- factor(comptages$condition, levels = conditions)
  comptages$signal_suiveur <- factor(comptages$signal_suiveur, levels = issues)
  tableau <- as.matrix(xtabs(
    effectif ~ condition + signal_suiveur,
    data = comptages, drop.unused.levels = FALSE
  ))
  totaux <- rowSums(tableau)
  if (any(totaux == 0L)) stop("Chaque condition doit comporter des observations.")

  succes_avec <- tableau["avec_signal", "avec_signal"]
  succes_sans <- tableau["sans_signal", "avec_signal"]
  total_avec <- totaux["avec_signal"]
  total_sans <- totaux["sans_signal"]

  comparaison <- stats::prop.test(
    x = c(succes_avec, succes_sans),
    n = c(total_avec, total_sans),
    alternative = "two.sided",
    correct = FALSE
  )
  directionnelle <- stats::prop.test(
    x = c(succes_avec, succes_sans),
    n = c(total_avec, total_sans),
    alternative = "greater",
    correct = FALSE
  )

  resume <- data.frame(
    condition = factor(
      conditions, levels = conditions,
      labels = c("Vous n'activez pas le vôtre", "Vous activez le vôtre")
    ),
    signal_suiveur = c(
      tableau["sans_signal", "avec_signal"],
      tableau["avec_signal", "avec_signal"]
    ),
    sans_signal_suiveur = c(
      tableau["sans_signal", "sans_signal"],
      tableau["avec_signal", "sans_signal"]
    ),
    total = unname(totaux[conditions]),
    stringsAsFactors = FALSE
  )
  resume$taux <- resume$signal_suiveur / resume$total
  intervalles <- t(vapply(
    seq_len(nrow(resume)),
    function(i) {
      unname(stats::binom.test(
        resume$signal_suiveur[i], resume$total[i]
      )$conf.int)
    },
    numeric(2)
  ))
  resume$ic95_inferieur <- intervalles[, 1]
  resume$ic95_superieur <- intervalles[, 2]

  difference <- succes_avec / total_avec - succes_sans / total_sans
  effet <- data.frame(
    difference_points = 100 * difference,
    ic95_inferieur_points = 100 * comparaison$conf.int[1],
    ic95_superieur_points = 100 * comparaison$conf.int[2],
    chi2 = unname(comparaison$statistic),
    degres_liberte = unname(comparaison$parameter),
    p_bilaterale = comparaison$p.value,
    p_unilaterale = directionnelle$p.value
  )

  list(tableau = tableau, frequences = resume, effet = effet)
}

graphique_taux <- function(frequences) {
  ggplot(frequences, aes(x = condition, y = taux, colour = condition)) +
    geom_hline(yintercept = 0.5, colour = "#AAB4BA", linewidth = 0.45) +
    geom_linerange(
      aes(ymin = ic95_inferieur, ymax = ic95_superieur),
      linewidth = 1.1
    ) +
    geom_point(size = 4) +
    geom_text(
      aes(label = paste0(round(100 * taux), " %")),
      vjust = -1.1, show.legend = FALSE, fontface = "bold"
    ) +
    scale_colour_manual(values = c("#4A7893", "#C94C36")) +
    scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2),
      labels = function(x) paste0(round(100 * x), " %")
    ) +
    labs(
      title = "Le clignotant du véhicule précédent est-il imité ?",
      subtitle = "Part des véhicules suiveurs qui actionnent leur clignotant",
      x = "Votre comportement",
      y = "Véhicule suiveur",
      caption = "Intervalles binomiaux exacts à 95 % ; 100 observations par condition."
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 18, colour = "#233A4D"),
      plot.subtitle = element_text(colour = "#536B7B"),
      plot.caption = element_text(size = 9, colour = "#647782", hjust = 0),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )
}

graphique_schema_carrefour <- function() {
  routes <- data.frame(
    xmin = c(0, 2.25, 8, 10.25),
    xmax = c(6, 3.75, 14, 11.75),
    ymin = c(1.5, -1, 1.5, -1),
    ymax = c(3.5, 1.5, 3.5, 1.5)
  )
  marquages <- data.frame(
    x = c(0, 3.75, 8, 11.75, 3, 11),
    xend = c(2.25, 6, 10.25, 14, 3, 11),
    y = c(2.5, 2.5, 2.5, 2.5, -1, -1),
    yend = c(2.5, 2.5, 2.5, 2.5, 1.5, 1.5)
  )
  flux <- data.frame(
    x = c(0.55, 5.45, 11, 11),
    xend = c(2.0, 4.0, 11, 11),
    y = c(2.0, 3.0, -0.8, 0.2),
    yend = c(2.0, 3.0, 0.1, 1.1),
    couleur = c("#A8E6C1", "#A8E6C1", "#A8E6C1", "#A8E6C1")
  )
  feux <- data.frame(
    x = c(0.35, 5.65, 3.9, 8.35, 13.65, 11.9),
    y = c(2.0, 3.0, -0.6, 2.0, 3.0, -0.6),
    etat = c("vert", "vert", "rouge", "rouge", "rouge", "vert"),
    lettre = c("V", "V", "R", "R", "R", "V")
  )
  voitures <- data.frame(
    xmin = c(10.8, 10.8),
    xmax = c(11.2, 11.2),
    ymin = c(0.25, -0.55),
    ymax = c(0.85, 0.05),
    couleur = c("#E58B42", "#4A7893")
  )
  parebrises <- data.frame(
    xmin = c(10.85, 10.85),
    xmax = c(11.15, 11.15),
    ymin = c(0.68, -0.12),
    ymax = c(0.78, -0.02)
  )

  ggplot() +
    geom_rect(
      data = routes,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = "#56636C", colour = NA
    ) +
    geom_segment(
      data = marquages,
      aes(x = x, xend = xend, y = y, yend = yend),
      colour = "#F2F3F4", linetype = "dashed", linewidth = 0.55
    ) +
    geom_segment(
      data = flux,
      aes(x = x, xend = xend, y = y, yend = yend),
      colour = "#A8E6C1", linewidth = 1.2,
      arrow = grid::arrow(length = grid::unit(0.18, "inches"))
    ) +
    geom_curve(
      aes(x = 11, y = 0.8, xend = 9.0, yend = 2.8),
      curvature = -0.35, colour = "#F5C451", linewidth = 1.3,
      arrow = grid::arrow(length = grid::unit(0.18, "inches"))
    ) +
    geom_point(
      data = feux,
      aes(x = x, y = y, fill = etat),
      shape = 21, size = 7, colour = "white", stroke = 0.7
    ) +
    geom_text(
      data = feux, aes(x = x, y = y, label = lettre),
      colour = "white", fontface = "bold", size = 2.7
    ) +
    geom_rect(
      data = voitures,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = voitures$couleur, colour = "white", linewidth = 0.5
    ) +
    geom_rect(
      data = parebrises,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = "#EAF1F4", colour = NA
    ) +
    geom_point(aes(x = 11.18, y = 0.73), colour = "#F5C451", size = 2.4) +
    geom_text(
      aes(x = 11.55, y = 0.55, label = "Vous"),
      hjust = 0, colour = "#233A4D", size = 3.5
    ) +
    geom_text(
      aes(x = 11.55, y = -0.25, label = "Véhicule suiveur"),
      hjust = 0, colour = "#233A4D", size = 3.5
    ) +
    geom_text(
      aes(x = 3, y = 4.15, label = "1. Route principale au vert"),
      fontface = "bold", colour = "#233A4D", size = 4
    ) +
    geom_text(
      aes(x = 11, y = 4.15, label = "2. Voie latérale au vert"),
      fontface = "bold", colour = "#233A4D", size = 4
    ) +
    geom_text(
      aes(x = 3, y = 3.1, label = "Route principale"),
      colour = "white", size = 3.2
    ) +
    geom_text(
      aes(x = 9.15, y = 3.1, label = "Vers la ville"),
      colour = "white", size = 3.2
    ) +
    scale_fill_manual(values = c(rouge = "#CF4B42", vert = "#25865B")) +
    coord_fixed(
      xlim = c(-0.2, 14.2), ylim = c(-1.45, 4.55),
      expand = FALSE, clip = "off"
    ) +
    labs(
      title = "Le carrefour et les deux phases de circulation",
      subtitle = "Schéma de principe, non à l'échelle",
      caption = "V : feu vert ; R : feu rouge. En phase 2, le véhicule orange tourne à gauche ; le véhicule bleu le suit."
    ) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 18, colour = "#233A4D"),
      plot.subtitle = element_text(colour = "#536B7B"),
      plot.caption = element_text(size = 9, colour = "#647782", hjust = 0),
      plot.margin = margin(12, 12, 12, 12),
      legend.position = "none"
    )
}

main <- function() {
  donnees <- lire_effectifs(file.path("data", "tableau_2x2.csv"))
  resultats <- calculer_resultats(donnees)
  dir.create("graphs", showWarnings = FALSE)

  write.csv(resultats$frequences, file.path("graphs", "frequences.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultats$effet, file.path("graphs", "effet.csv"),
            row.names = FALSE)
  ggsave(file.path("graphs", "schema-carrefour.png"),
         graphique_schema_carrefour(),
         width = 12, height = 5.8, dpi = 180, bg = "white")
  ggsave(file.path("graphs", "taux-clignotant.png"),
         graphique_taux(resultats$frequences),
         width = 9, height = 5.5, dpi = 180, bg = "white")

  print(resultats$frequences)
  print(resultats$effet)
}

if (sys.nframe() == 0L) main()
