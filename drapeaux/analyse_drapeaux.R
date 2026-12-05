library(sf)
library(ggplot2)
library(dplyr)

revision_drapeaux <- "c09927e63705529bbf59ca6684cd9b23225dddad"
largeur_rendu <- 600L

analyser_pixels <- function(image, nombre_couleurs = 4L) {
  if (length(dim(image)) != 3 || dim(image)[3] != 4 ||
      any(!is.finite(image)) || any(image < 0 | image > 1) ||
      length(nombre_couleurs) != 1 || is.na(nombre_couleurs) ||
      nombre_couleurs < 1 || nombre_couleurs != as.integer(nombre_couleurs)) {
    stop("Image RGBA ou nombre de couleurs invalide.")
  }
  alpha <- as.vector(image[, , 4])
  if (sum(alpha) <= 0) stop("Le drapeau est entièrement transparent.")
  canaux <- lapply(1:3, function(i) as.vector(image[, , i]))
  if (any(vapply(canaux, function(canal) any(canal > alpha + 1e-8), logical(1)))) {
    stop("L'image doit contenir des canaux prémultipliés par alpha.")
  }
  moyenne <- vapply(canaux, function(canal) sum(canal) / sum(alpha), numeric(1))
  visible <- alpha > 0
  pixels <- lapply(canaux, function(canal) {
    as.integer(round(pmin(1, canal[visible] / alpha[visible]) * 255))
  })
  codes <- grDevices::rgb(pixels[[1]], pixels[[2]], pixels[[3]], maxColorValue = 255)
  poids <- tapply(alpha[visible], codes, sum)
  poids <- poids[order(-poids, names(poids))]
  principaux <- head(poids, nombre_couleurs)
  dominantes <- data.frame(
    couleur = names(principaux),
    part = as.numeric(principaux) / sum(alpha),
    rang = seq_along(principaux)
  )
  list(
    rouge = moyenne[1], vert = moyenne[2], bleu = moyenne[3],
    couleur = grDevices::rgb(moyenne[1], moyenne[2], moyenne[3]),
    dominantes = dominantes
  )
}

lire_pays <- function(path = file.path("data", "pays.gpkg")) {
  if (!file.exists(path)) stop("Contours Natural Earth introuvables : ", path)
  pays <- st_read(path, quiet = TRUE)
  requis <- c("ADMIN", "TYPE", "ADM0_A3", "ISO_A2_EH", "CONTINENT", "NAME_FR", "NAME_EN")
  if (!all(requis %in% names(pays)) || anyDuplicated(pays$ADM0_A3)) {
    stop("Contours de pays incomplets ou identifiants dupliqués.")
  }
  pays$code_drapeau <- ifelse(grepl("^[A-Z]{2}$", pays$ISO_A2_EH) &
                                pays$ISO_A2_EH != "AQ", tolower(pays$ISO_A2_EH), NA_character_)
  pays
}

recalculer_couleurs <- function(pays) {
  url <- paste0("https://codeload.github.com/hampusborgos/country-flags/zip/",
                revision_drapeaux)
  archive <- tempfile(fileext = ".zip")
  dossier <- tempfile(pattern = "drapeaux-")
  if (!dir.create(dossier)) stop("Impossible de créer le dossier temporaire.")
  codes <- sort(unique(stats::na.omit(pays$code_drapeau)))
  fichiers <- file.path(dossier, paste0(codes, ".svg"))
  on.exit({
    unlink(fichiers)
    unlink(dossier)
    unlink(archive)
  }, add = TRUE)
  statut <- utils::download.file(url, archive, mode = "wb", quiet = TRUE)
  if (statut != 0 || !file.exists(archive)) stop("Échec du téléchargement : ", url)
  entrees <- paste0("country-flags-", revision_drapeaux, "/svg/", codes, ".svg")
  disponibles <- utils::unzip(archive, list = TRUE)$Name
  manquants <- entrees[!entrees %in% disponibles]
  if (length(manquants)) stop("Drapeaux manquants : ", paste(manquants, collapse = ", "))
  utils::unzip(archive, files = entrees, exdir = dossier, junkpaths = TRUE)
  if (!all(file.exists(fichiers))) stop("Extraction des drapeaux incomplète.")
  couleurs <- vector("list", length(codes))
  dominantes <- vector("list", length(codes))
  for (i in seq_along(codes)) {
    image <- rsvg::rsvg(fichiers[i], width = largeur_rendu)
    analyse <- analyser_pixels(image)
    couleurs[[i]] <- data.frame(code_drapeau = codes[i], rouge = analyse$rouge,
                                vert = analyse$vert, bleu = analyse$bleu,
                                couleur = analyse$couleur)
    dominantes[[i]] <- data.frame(code_drapeau = codes[i], analyse$dominantes)
  }
  list(couleurs = do.call(rbind, couleurs), dominantes = do.call(rbind, dominantes))
}

lire_resultats <- function(pays) {
  fichiers <- file.path("data", c("couleurs.csv", "dominantes.csv"))
  if (!all(file.exists(fichiers))) stop("Résultats absents : exécuter avec --recalculer.")
  couleurs <- read.csv(fichiers[1], stringsAsFactors = FALSE)
  dominantes <- read.csv(fichiers[2], stringsAsFactors = FALSE)
  codes <- sort(unique(stats::na.omit(pays$code_drapeau)))
  canaux <- as.matrix(couleurs[c("rouge", "vert", "bleu")])
  parts <- aggregate(part ~ code_drapeau, dominantes, sum)
  if (anyDuplicated(couleurs$code_drapeau) ||
      anyDuplicated(dominantes[c("code_drapeau", "rang")]) ||
      !setequal(couleurs$code_drapeau, codes) ||
      !setequal(unique(dominantes$code_drapeau), codes) ||
      any(!grepl("^#[0-9A-F]{6}$", couleurs$couleur)) ||
      any(!grepl("^#[0-9A-F]{6}$", dominantes$couleur)) ||
      any(!is.finite(canaux) | canaux < 0 | canaux > 1) ||
      any(abs(t(grDevices::col2rgb(couleurs$couleur)) / 255 - canaux) > (0.5 + 1e-8) / 255) ||
      any(!is.finite(dominantes$part) | dominantes$part < 0 | dominantes$part > 1) ||
      any(parts$part > 1 + 1e-8)) {
    stop("Résultats de couleurs incomplets ou invalides.")
  }
  list(couleurs = couleurs, dominantes = dominantes)
}

theme_article <- function() {
  theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#233A4D"),
          plot.subtitle = element_text(size = 11, colour = "#596D7B", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#6D7D86", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

dessiner_monde <- function(pays, resultats) {
  carte <- pays[pays$ISO_A2_EH != "AQ", ] |>
    left_join(resultats$couleurs, by = "code_drapeau") |>
    st_wrap_dateline(options = c("WRAPDATELINE=YES", "DATELINEOFFSET=180")) |>
    st_transform("+proj=eqearth +datum=WGS84 +units=m +no_defs")
  ggplot(carte) +
    geom_sf(aes(fill = couleur), colour = "#F5F7F7", linewidth = 0.13) +
    scale_fill_identity(na.value = "#CED7DC") +
    coord_sf(crs = "+proj=eqearth +datum=WGS84 +units=m +no_defs", expand = FALSE) +
    labs(title = "Si chaque drapeau devenait une seule couleur",
         subtitle = "Moyenne des pixels : pays et territoires représentés par Natural Earth",
         caption = "Drapeaux : country-flags, révision 2026-03-10 · Contours : Natural Earth 1:50m\nGris clair : pas de drapeau retenu · Moyenne des canaux sRGB, pondérée par la transparence") +
    theme_article() +
    theme(panel.background = element_rect(fill = "#EEF4F6", colour = NA))
}

dessiner_exemples <- function(pays, resultats) {
  exemples <- c("fr", "nl", "us", "jp", "br", "za")
  noms <- c("France", "Pays-Bas", "États-Unis", "Japon", "Brésil", "Afrique du Sud")
  selection <- data.frame(code_drapeau = exemples, nom = noms, ligne = rev(seq_along(exemples)))
  moyennes <- left_join(selection, resultats$couleurs, by = "code_drapeau")
  if (anyNA(moyennes$couleur)) stop("Un exemple de drapeau est absent.")
  composantes <- left_join(selection, resultats$dominantes, by = "code_drapeau") |>
    group_by(code_drapeau, nom, ligne) |>
    arrange(rang, .by_group = TRUE) |>
    mutate(xmax = cumsum(part) * 100, xmin = lag(xmax, default = 0)) |>
    ungroup()
  restes <- composantes |>
    group_by(code_drapeau, nom, ligne) |>
    summarise(xmin = max(xmax), .groups = "drop") |>
    mutate(xmax = 100, couleur = "#C4C9CA")
  barres <- bind_rows(composantes, restes) |>
    mutate(ymin = ligne - 0.32, ymax = ligne + 0.32)
  ggplot() +
    geom_rect(data = moyennes, aes(xmin = 0, xmax = 100, ymin = ligne - 0.32,
                                   ymax = ligne + 0.32),
              fill = NA, colour = "#A0ADB0", linewidth = 0.3) +
    geom_rect(data = barres, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                                 fill = couleur), colour = "#A0ADB0", linewidth = 0.2) +
    geom_rect(data = moyennes, aes(xmin = 124, xmax = 145, ymin = ligne - 0.32,
                                   ymax = ligne + 0.32, fill = couleur),
              colour = "#D2DADC", linewidth = 0.3) +
    geom_text(data = moyennes, aes(x = -3, y = ligne, label = nom), hjust = 1,
              colour = "#233A4D", size = 4) +
    geom_text(data = moyennes, aes(x = 148, y = ligne, label = couleur), hjust = 0,
              colour = "#3D5362", size = 3.2) +
    annotate("text", x = 50, y = 6.7, label = "Couleurs les plus présentes",
             colour = "#233A4D", fontface = "bold", size = 4) +
    annotate("text", x = 134, y = 6.7, label = "Moyenne", colour = "#233A4D",
             fontface = "bold", size = 4) +
    scale_fill_identity() +
    coord_cartesian(xlim = c(-33, 171), ylim = c(0.5, 7), clip = "off", expand = FALSE) +
    labs(title = "Une même couleur peut cacher plusieurs couleurs",
         subtitle = "Quatre nuances les plus fréquentes ; moyenne sRGB de tout le drapeau",
         caption = "Gris clair : toutes les autres nuances, y compris les pixels de contour.\nLes segments résument les couleurs : ils ne reproduisent pas le dessin des drapeaux.") +
    theme_article()
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 1 || (length(args) == 1 && args != "--recalculer")) {
    stop("Usage : Rscript analyse_drapeaux.R [--recalculer]")
  }
  pays <- lire_pays()
  if (identical(args, "--recalculer")) {
    resultat <- recalculer_couleurs(pays)
    write.csv(resultat$couleurs, file.path("data", "couleurs.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")
    write.csv(resultat$dominantes, file.path("data", "dominantes.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")
  }
  resultats <- lire_resultats(pays)
  tableau <- st_drop_geometry(pays) |>
    left_join(resultats$couleurs, by = "code_drapeau") |>
    select(ADM0_A3, ADMIN, NAME_FR, TYPE, ISO_A2_EH, code_drapeau, rouge, vert, bleu, couleur)
  dir.create("graphs", showWarnings = FALSE)
  write.csv(tableau, file.path("graphs", "couleurs-par-territoire.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  ggsave(file.path("graphs", "monde.png"), dessiner_monde(pays, resultats),
         width = 14, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "melanges.png"), dessiner_exemples(pays, resultats),
         width = 12, height = 6.5, dpi = 180, bg = "white", device = ragg::agg_png)
  cat("Entités cartographiques :", nrow(pays), "; avec couleur :", sum(!is.na(tableau$couleur)),
      "; sans couleur :", sum(is.na(tableau$couleur)), "\n")
  print(tableau[tableau$code_drapeau %in% c("fr", "nl", "us", "jp", "br", "za"), ])
}

if (sys.nframe() == 0) main()
