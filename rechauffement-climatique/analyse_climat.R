library(ggplot2)

url_nasa <- "https://data.giss.nasa.gov/gistemp/tabledata_v4/GLB.Ts+dSST.csv"
url_lsh <- "https://meteofrance.s3.sbg.io.cloud.ovh.net/data/synchro_ftp/REF_CC/LSH"
periode_reference <- 1991:2020

rebaser <- function(donnees, debut, fin) {
  reference <- donnees$anomalie[donnees$annee >= debut & donnees$annee <= fin]
  reference <- reference[is.finite(reference)]
  if (length(reference) < fin - debut + 1L) {
    stop("La période de référence ne contient pas toutes les années attendues.")
  }
  donnees$anomalie <- donnees$anomalie - mean(reference)
  donnees
}

lire_moyennes_mondiales <- function(path) {
  donnees <- read.csv(
    path, skip = 1, check.names = FALSE, na.strings = "***",
    stringsAsFactors = FALSE
  )
  mois <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
            "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  if (!all(c("Year", mois) %in% names(donnees))) {
    stop("Le fichier NASA ne contient pas les colonnes mensuelles attendues.")
  }
  complets <- apply(donnees[, mois, drop = FALSE], 1, function(x) all(is.finite(x)))
  resultats <- data.frame(
    annee = donnees$Year[complets],
    anomalie = rowMeans(donnees[complets, mois, drop = FALSE]),
    stringsAsFactors = FALSE
  )
  rebaser(resultats, min(periode_reference), max(periode_reference))
}

lire_inventaire <- function(path) {
  inventaire <- read.csv(
    path, sep = ";", comment.char = "#", check.names = FALSE,
    stringsAsFactors = FALSE, fileEncoding = "UTF-8"
  )
  if (ncol(inventaire) != 10L) {
    stop("Format inattendu pour l'inventaire Météo-France : ", path)
  }
  names(inventaire) <- c(
    "fichier", "station", "nom", "latitude", "longitude", "altitude",
    "serie", "debut", "fin", "etat"
  )
  inventaire$station <- as.character(inventaire$station)
  inventaire$latitude <- as.numeric(inventaire$latitude)
  inventaire$longitude <- as.numeric(inventaire$longitude)
  if (anyDuplicated(inventaire$station) ||
      any(!is.finite(inventaire$latitude)) ||
      any(!is.finite(inventaire$longitude))) {
    stop("Inventaire de stations invalide : ", path)
  }
  inventaire
}

lire_mesures_station <- function(path, station) {
  mesures <- read.csv(
    path, sep = ";", comment.char = "#", stringsAsFactors = FALSE,
    colClasses = c("integer", "numeric", "integer")
  )
  if (!identical(names(mesures), c("YYYYMM", "VALEUR", "Q_HOM"))) {
    stop("Format inattendu dans la série Météo-France : ", path)
  }
  mesures <- mesures[
    mesures$Q_HOM == 1L & is.finite(mesures$VALEUR), ,
    drop = FALSE
  ]
  data.frame(
    station = station,
    annee = mesures$YYYYMM %/% 100L,
    mois = mesures$YYYYMM %% 100L,
    temperature = mesures$VALEUR,
    stringsAsFactors = FALSE
  )
}

lire_mesures <- function(inventaire, repertoire) {
  fichiers <- list.files(repertoire, pattern = "\\.csv$", recursive = TRUE,
                         full.names = TRUE)
  noms <- basename(fichiers)
  selection <- match(inventaire$fichier, noms)
  if (anyNA(selection)) {
    stop("Fichiers de stations absents de l'archive : ",
         paste(inventaire$fichier[is.na(selection)], collapse = ", "))
  }
  mesures <- lapply(seq_len(nrow(inventaire)), function(i) {
    lire_mesures_station(fichiers[selection[i]], inventaire$station[i])
  })
  do.call(rbind, mesures)
}

annueliser_stations <- function(mensuel, mois_minimum = 10L) {
  requis <- c("station", "annee", "mois", "tn", "tx")
  if (!all(requis %in% names(mensuel))) {
    stop("Les mesures mensuelles ne contiennent pas les colonnes attendues.")
  }
  cle <- paste(mensuel$station, mensuel$annee, sep = "_")
  groupes <- split(mensuel, cle)
  resultats <- lapply(groupes, function(x) {
    valides <- is.finite(x$tn) & is.finite(x$tx)
    if (sum(valides) < mois_minimum) return(NULL)
    data.frame(
      station = x$station[1],
      annee = x$annee[1],
      temperature = mean((x$tn[valides] + x$tx[valides]) / 2),
      mois_valides = sum(valides),
      stringsAsFactors = FALSE
    )
  })
  resultats <- Filter(Negate(is.null), resultats)
  if (length(resultats) == 0L) stop("Aucune année complète pour les stations.")
  do.call(rbind, resultats)
}

calculer_anomalies_stations <- function(annuel, inventaire,
                                        reference = periode_reference,
                                        debut_analyse = 1965L,
                                        couverture_minimale = 0.75) {
  base <- annuel[annuel$annee %in% reference, , drop = FALSE]
  compte <- aggregate(temperature ~ station, base, length)
  names(compte)[2] <- "annees_reference"
  normales <- aggregate(temperature ~ station, base, mean)
  names(normales)[2] <- "normale"
  normales <- merge(normales, compte, by = "station")
  normales <- normales[normales$annees_reference >= 24L, , drop = FALSE]
  if (nrow(normales) == 0L) {
    stop("Aucune station n'a assez d'années pour la normale 1991-2020.")
  }

  stations <- inventaire[
    match(normales$station, inventaire$station),
    c("station", "latitude", "longitude"), drop = FALSE
  ]
  if (anyNA(stations$station)) stop("Coordonnées manquantes pour une station.")
  stations$cellule_lat <- floor(stations$latitude)
  stations$cellule_lon <- floor(stations$longitude)
  stations$cellule <- paste(stations$cellule_lat, stations$cellule_lon, sep = "_")
  stations$poids <- cos((stations$cellule_lat + 0.5) * pi / 180)

  donnees <- merge(annuel, normales[, c("station", "normale")], by = "station")
  donnees$anomalie <- donnees$temperature - donnees$normale
  donnees <- merge(donnees, stations[, c("station", "cellule", "poids")],
                   by = "station")
  donnees <- donnees[donnees$annee >= debut_analyse, , drop = FALSE]
  maille <- aggregate(anomalie ~ cellule + annee, donnees, mean)
  poids <- aggregate(poids ~ cellule, stations, mean)
  maille <- merge(maille, poids, by = "cellule")

  annees <- seq.int(debut_analyse, max(maille$annee))
  nombre_cellules <- length(unique(stations$cellule))
  resultats <- lapply(annees, function(annee) {
    disponibles <- maille[maille$annee == annee, , drop = FALSE]
    couverture <- nrow(disponibles) / nombre_cellules
    valeur <- if (couverture >= couverture_minimale) {
      weighted.mean(disponibles$anomalie, disponibles$poids)
    } else {
      NA_real_
    }
    data.frame(
      annee = annee,
      anomalie = valeur,
      stations = length(unique(donnees$station[donnees$annee == annee])),
      cellules = nrow(disponibles),
      cellules_total = nombre_cellules,
      couverture = couverture
    )
  })
  do.call(rbind, resultats)
}

telecharger <- function(url, destination) {
  statut <- utils::download.file(url, destination, mode = "wb", quiet = TRUE)
  if (statut != 0L || !file.exists(destination) || file.info(destination)$size == 0) {
    stop("Échec du téléchargement : ", url)
  }
}

charger_donnees <- function() {
  brut <- file.path("data", "raw")
  dir.create(brut, recursive = TRUE, showWarnings = FALSE)
  nasa <- file.path(brut, "GLB.Ts+dSST.csv")
  inventaire_tn_path <- file.path(brut, "Liste_SH_TN_metro.csv")
  inventaire_tx_path <- file.path(brut, "Liste_SH_TX_metro.csv")
  zip_tn <- file.path(brut, "SH_TN_metropole.zip")
  zip_tx <- file.path(brut, "SH_TX_metropole.zip")

  telecharger(url_nasa, nasa)
  telecharger(paste0(url_lsh, "/Liste_SH_TN_metro.csv"), inventaire_tn_path)
  telecharger(paste0(url_lsh, "/Liste_SH_TX_metro.csv"), inventaire_tx_path)
  telecharger(paste0(url_lsh, "/SH_TN_metropole.zip"), zip_tn)
  telecharger(paste0(url_lsh, "/SH_TX_metropole.zip"), zip_tx)

  repertoire_tn <- file.path(brut, "tn")
  repertoire_tx <- file.path(brut, "tx")
  dir.create(repertoire_tn, showWarnings = FALSE)
  dir.create(repertoire_tx, showWarnings = FALSE)
  utils::unzip(zip_tn, exdir = repertoire_tn, overwrite = TRUE)
  utils::unzip(zip_tx, exdir = repertoire_tx, overwrite = TRUE)

  inventaire_tn <- lire_inventaire(inventaire_tn_path)
  inventaire_tx <- lire_inventaire(inventaire_tx_path)
  communes <- intersect(inventaire_tn$station, inventaire_tx$station)
  inventaire_tn <- inventaire_tn[inventaire_tn$station %in% communes, , drop = FALSE]
  inventaire_tx <- inventaire_tx[inventaire_tx$station %in% communes, , drop = FALSE]
  if (length(communes) < 100L) stop("Trop peu de stations appariées entre TN et TX.")

  coord_tx <- inventaire_tx[match(inventaire_tn$station, inventaire_tx$station),
                            c("latitude", "longitude")]
  if (anyNA(coord_tx) ||
      any(abs(inventaire_tn$latitude - coord_tx$latitude) > 0.1) ||
      any(abs(inventaire_tn$longitude - coord_tx$longitude) > 0.1)) {
    stop("Les coordonnées des séries TN et TX ne concordent pas.")
  }

  tn <- lire_mesures(inventaire_tn, repertoire_tn)
  tx <- lire_mesures(inventaire_tx, repertoire_tx)
  mensuel <- merge(tn, tx, by = c("station", "annee", "mois"),
                   suffixes = c("_tn", "_tx"))
  names(mensuel)[names(mensuel) == "temperature_tn"] <- "tn"
  names(mensuel)[names(mensuel) == "temperature_tx"] <- "tx"
  annuel <- annueliser_stations(mensuel)

  list(
    monde = lire_moyennes_mondiales(nasa),
    france = calculer_anomalies_stations(annuel, inventaire_tn)
  )
}

theme_climat <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 20, colour = "#233A4D"),
      plot.subtitle = element_text(size = 11, colour = "#536B7B",
                                   margin = margin(b = 10)),
      plot.caption = element_text(size = 8, colour = "#647782", hjust = 0),
      plot.margin = margin(15, 15, 15, 15),
      panel.grid.minor = element_blank()
    )
}

graphique_series <- function(monde, france) {
  monde$serie <- "Monde (NASA, terre et océans)"
  france$serie <- "France métropolitaine (réseau de stations)"
  donnees <- rbind(
    monde[, c("annee", "anomalie", "serie")],
    france[, c("annee", "anomalie", "serie")]
  )
  donnees <- donnees[order(donnees$serie, donnees$annee), ]
  donnees$moyenne_11_ans <- ave(
    donnees$anomalie, donnees$serie,
    FUN = function(x) as.numeric(stats::filter(x, rep(1 / 11, 11), sides = 2))
  )
  ggplot(donnees, aes(x = annee, y = anomalie)) +
    geom_hline(yintercept = 0, colour = "#8999A1", linewidth = 0.45) +
    geom_line(colour = "#6E9BAF", linewidth = 0.45, na.rm = TRUE) +
    geom_line(aes(y = moyenne_11_ans), colour = "#C94C36",
              linewidth = 1.05, na.rm = TRUE) +
    facet_wrap(~serie, ncol = 1) +
    scale_x_continuous(breaks = seq(1880, max(monde$annee), by = 20)) +
    labs(
      title = "La température augmente à l'échelle mondiale et en France",
      subtitle = "Anomalies annuelles par rapport à la moyenne 1991-2020 ; moyenne mobile centrée sur 11 ans",
      x = NULL, y = "Écart à la référence (°C)",
      caption = "NASA GISTEMP v4 pour le globe ; Météo-France LSH pour le réseau de stations français."
    ) +
    theme_climat()
}

graphique_bandes <- function(monde, france) {
  france <- france[is.finite(france$anomalie), , drop = FALSE]
  bandes <- rbind(
    data.frame(annee = monde$annee, serie = "Monde", anomalie = monde$anomalie),
    data.frame(annee = france$annee, serie = "France métropolitaine",
               anomalie = france$anomalie)
  )
  bandes$serie <- factor(bandes$serie,
                         levels = c("France métropolitaine", "Monde"))
  ggplot(bandes, aes(x = annee, y = serie, fill = anomalie)) +
    geom_tile(height = 0.82) +
    scale_fill_gradient2(
      low = "#2166AC", mid = "#F7F7F7", high = "#B2182B",
      midpoint = 0, na.value = "#D9DEE1",
      name = "Écart (°C)"
    ) +
    scale_x_continuous(breaks = seq(1880, max(monde$annee), by = 20)) +
    labs(
      title = "Des décennies plus chaudes se succèdent",
      subtitle = "Bandes climatiques : bleu sous la référence, rouge au-dessus",
      x = NULL, y = NULL,
      caption = "La série française s'arrête à la dernière année de la période homogénéisée des fichiers LSH."
    ) +
    theme_climat() +
    theme(panel.grid = element_blank(), axis.text.y = element_text(face = "bold"))
}

resume_series <- function(donnees, nom) {
  valides <- donnees[is.finite(donnees$anomalie), , drop = FALSE]
  if (nrow(valides) < 2L) stop("Pas assez d'années valides pour : ", nom)
  tendance <- unname(coef(lm(anomalie ~ annee, data = valides))[2]) * 10
  debut <- min(valides$annee)
  fin <- max(valides$annee)
  data.frame(
    serie = nom,
    premiere_annee = debut,
    derniere_annee = fin,
    tendance_degres_par_decennie = tendance,
    annees_valides = nrow(valides),
    stringsAsFactors = FALSE
  )
}

main <- function() {
  donnees <- charger_donnees()
  dir.create("graphs", showWarnings = FALSE)
  monde <- donnees$monde
  france <- donnees$france
  resume <- rbind(
    resume_series(monde, "Monde"),
    resume_series(france, "France métropolitaine, réseau LSH")
  )

  write.csv(monde, file.path("graphs", "monde-annuel.csv"),
            row.names = FALSE, na = "")
  write.csv(france, file.path("graphs", "france-annuel.csv"),
            row.names = FALSE, na = "")
  write.csv(resume, file.path("graphs", "tendances.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  ggsave(file.path("graphs", "evolution-temperatures.png"),
         graphique_series(monde, france), width = 12, height = 9,
         dpi = 180, bg = "white")
  ggsave(file.path("graphs", "bandes-climatiques.png"),
         graphique_bandes(monde, france), width = 12, height = 3.2,
         dpi = 180, bg = "white")

  print(resume)
  cat("Année globale la plus récente :", max(monde$annee), "\n")
  cat("Année française la plus récente :",
      max(france$annee[is.finite(france$anomalie)]), "\n")
}

if (sys.nframe() == 0L) main()
