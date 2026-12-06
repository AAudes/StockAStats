rad <- pi / 180

position_soleil <- function(instants, latitude, longitude) {
  if (!inherits(instants, "POSIXct") || anyNA(instants) ||
      length(latitude) != 1L || length(longitude) != 1L ||
      !is.finite(latitude) || !is.finite(longitude) ||
      abs(latitude) > 90 || abs(longitude) > 180) {
    stop("Instants UTC ou coordonnées invalides.")
  }
  date <- as.POSIXlt(instants, tz = "UTC")
  annee <- date$year + 1900
  jours_annee <- ifelse(
    annee %% 400 == 0 | (annee %% 4 == 0 & annee %% 100 != 0), 366, 365
  )
  heure <- date$hour + date$min / 60 + date$sec / 3600
  gamma <- 2 * pi / jours_annee * (date$yday + (heure - 12) / 24)
  equation <- 229.18 * (
    0.000075 + 0.001868 * cos(gamma) - 0.032077 * sin(gamma) -
      0.014615 * cos(2 * gamma) - 0.040849 * sin(2 * gamma)
  )
  declinaison <- 0.006918 - 0.399912 * cos(gamma) +
    0.070257 * sin(gamma) - 0.006758 * cos(2 * gamma) +
    0.000907 * sin(2 * gamma) - 0.002697 * cos(3 * gamma) +
    0.00148 * sin(3 * gamma)
  heure_solaire <- (heure * 60 + equation + 4 * longitude) %% 1440
  angle_horaire <- (heure_solaire / 4 - 180) * rad
  sinus_hauteur <- sin(latitude * rad) * sin(declinaison) +
    cos(latitude * rad) * cos(declinaison) * cos(angle_horaire)
  asin(pmin(1, pmax(-1, sinus_hauteur))) / rad
}

matrice_jour <- function(instants, lieux, seuil = -0.833) {
  if (anyDuplicated(lieux$lieu)) stop("Les noms de lieux doivent être uniques.")
  resultat <- vapply(seq_len(nrow(lieux)), function(i) {
    position_soleil(instants, lieux$latitude[i], lieux$longitude[i]) >= seuil
  }, logical(length(instants)))
  resultat <- matrix(resultat, nrow = length(instants), ncol = nrow(lieux))
  colnames(resultat) <- lieux$lieu
  resultat
}

graphiques <- function(profil, calendrier, lieux) {
  couleurs <- c("0" = "#172E4D", "1" = "#3978A5", "2" = "#8FC5D6",
               "3 ou plus" = "#F5CB69")
  ordre <- c("États-Unis", "Royaume-Uni sans Chagos", "Royaume-Uni", "France")
  calendrier$groupe <- factor(calendrier$groupe, levels = ordre)
  calendrier$classe <- factor(
    ifelse(calendrier$minimum >= 3, "3 ou plus", as.character(calendrier$minimum)),
    levels = names(couleurs)
  )
  p1 <- ggplot2::ggplot(
    calendrier, ggplot2::aes(x = date, y = groupe, fill = classe)
  ) +
    ggplot2::geom_tile(height = 0.72) +
    ggplot2::scale_fill_manual(values = couleurs, drop = FALSE) +
    ggplot2::scale_x_date(date_breaks = "1 month", date_labels = "%m") +
    ggplot2::labs(
      title = "Y a-t-il toujours un lieu éclairé ?",
      subtitle = "Minimum quotidien de lieux éclairés, parmi les points choisis · 2025",
      x = "Mois (UTC)", y = NULL, fill = "Minimum\nsimultané",
      caption = "Un point par lieu, pas une mesure de la surface éclairée. Calcul chaque minute."
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", size = 17))
  ggplot2::ggsave("graphs/minimum-quotidien.png", p1, width = 11, height = 4,
                  dpi = 180, bg = "white")

  profil$groupe <- factor(profil$groupe, levels = c("France", "Royaume-Uni", "États-Unis"))
  palette <- c("France" = "#176D9B", "Royaume-Uni" = "#B55B00",
               "États-Unis" = "#70519B")
  p2 <- ggplot2::ggplot(
    profil,
    ggplot2::aes(x = heure_utc, y = nombre, colour = groupe, linetype = groupe)
  ) +
    ggplot2::geom_step(linewidth = 0.85, direction = "hv") +
    ggplot2::facet_wrap(~ date, ncol = 2) +
    ggplot2::scale_colour_manual(values = palette) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotdash")) +
    ggplot2::scale_x_continuous(breaks = seq(0, 24, 4), limits = c(0, 24)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 16, 2)) +
    ggplot2::labs(
      title = "Le jour voyage d'un lieu à l'autre",
      subtitle = "Nombre de lieux éclairés, aux équinoxes et solstices de 2025",
      x = "Heure UTC", y = "Nombre de lieux", colour = NULL, linetype = NULL,
      caption = "Points de référence uniquement ; lignes de styles différents pour faciliter la lecture."
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom",
                   plot.title = ggplot2::element_text(face = "bold", size = 17))
  ggplot2::ggsave("graphs/profils-saisonniers.png", p2, width = 11, height = 7,
                  dpi = 180, bg = "white")

  monde <- rnaturalearth::ne_countries(scale = 110, returnclass = "sf")
  lieux$groupe <- factor(lieux$groupe, levels = c("France", "Royaume-Uni", "États-Unis"))
  p3 <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = monde, fill = "#E5E9E8", colour = "#A4AFAC", linewidth = 0.1) +
    ggplot2::geom_point(
      data = lieux,
      ggplot2::aes(x = longitude, y = latitude, colour = groupe, shape = groupe),
      size = 2.8, stroke = 1
    ) +
    ggplot2::scale_colour_manual(values = palette) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15)) +
    ggplot2::coord_sf(xlim = c(-180, 180), ylim = c(-65, 75), expand = FALSE) +
    ggplot2::labs(
      title = "Les lieux choisis pour l'expérience",
      subtitle = "Un point représente une ville ou une base, pas un territoire entier",
      colour = NULL, shape = NULL, x = NULL, y = NULL,
      caption = "Fond de carte : Natural Earth 1:110m. Coordonnées et liste des lieux disponibles."
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom",
                   plot.title = ggplot2::element_text(face = "bold", size = 17))
  ggplot2::ggsave("graphs/carte-lieux.png", p3, width = 11, height = 6,
                  dpi = 180, bg = "white")
}

main <- function() {
  for (package in c("ggplot2", "sf", "rnaturalearth", "rnaturalearthdata")) {
    if (!requireNamespace(package, quietly = TRUE)) stop("Package requis : ", package)
  }
  lieux <- read.csv("data/lieux.csv", fileEncoding = "UTF-8",
                    stringsAsFactors = FALSE)
  colonnes <- c("groupe", "territoire", "lieu", "latitude", "longitude", "scenarios")
  if (!all(colonnes %in% names(lieux)) || anyNA(lieux[colonnes]) ||
      any(!lieux$scenarios %in% c("tous", "chagos"))) {
    stop("Le fichier des lieux est incomplet ou invalide.")
  }
  debut <- as.POSIXct("2025-01-01 00:00:00", tz = "UTC")
  fin <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  instants <- seq(debut, fin - 60, by = 60)
  jour <- matrice_jour(instants, lieux)
  groupes <- c("France", "Royaume-Uni", "États-Unis")
  scenarios <- c(groupes, "Royaume-Uni sans Chagos")
  totaux <- sapply(scenarios, function(groupe) {
    filtres <- if (groupe == "Royaume-Uni sans Chagos") {
      lieux$groupe == "Royaume-Uni" & lieux$scenarios != "chagos"
    } else {
      lieux$groupe == groupe
    }
    rowSums(jour[, filtres, drop = FALSE])
  })
  dates <- as.Date(instants, tz = "UTC")
  resume <- do.call(rbind, lapply(seq_along(scenarios), function(i) {
    minimums <- tapply(totaux[, i], dates, min)
    data.frame(groupe = scenarios[i], date = as.Date(names(minimums)),
               minimum = as.integer(minimums))
  }))
  bilan <- do.call(rbind, lapply(seq_along(scenarios), function(i) {
    valeurs <- totaux[, i]
    imin <- which.min(valeurs)
    data.frame(
      groupe = scenarios[i], minimum = min(valeurs),
      jours_avec_zero = sum(resume$groupe == scenarios[i] & resume$minimum == 0),
      minutes_sans_jour = sum(valeurs == 0),
      premier_minimum_utc = format(instants[imin], "%Y-%m-%d %H:%M", tz = "UTC")
    )
  }))
  dates_choisies <- as.Date(c("2025-03-20", "2025-06-21", "2025-09-22", "2025-12-21"))
  garder <- dates %in% dates_choisies
  profil <- do.call(rbind, lapply(seq_along(groupes), function(i) {
    data.frame(
      groupe = groupes[i], date = dates[garder],
      heure_utc = as.numeric(format(instants[garder], "%H", tz = "UTC")) +
        as.numeric(format(instants[garder], "%M", tz = "UTC")) / 60,
      nombre = totaux[garder, i]
    )
  }))
  dir.create("graphs", showWarnings = FALSE)
  write.csv(lieux, "graphs/lieux.csv", row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resume, "graphs/minimum-quotidien.csv", row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(bilan, "graphs/bilan.csv", row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(profil, "graphs/profils-saisonniers.csv", row.names = FALSE, fileEncoding = "UTF-8")
  graphiques(profil, resume, lieux)
  print(bilan)
}

if (sys.nframe() == 0L) main()
