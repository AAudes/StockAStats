source("formes.R", encoding = "UTF-8")
source("sources.R", encoding = "UTF-8")

arguments <- commandArgs(trailingOnly = TRUE)
formes <- c("triangle", "carre", "rectangle", "pentagone", "hexagone",
            "heptagone", "octogone", "cercle")
if (!length(arguments) || !length(arguments) %in% c(1L, 3L) ||
    !arguments[1] %in% formes) {
  stop("Indiquer une forme et, facultativement, les indices de debut et de fin : ",
       paste(formes, collapse = ", "))
}
type <- arguments[1]
referentiels <- lire_referentiels()
scores <- read.csv(file.path("resultats", paste0(type, ".csv")), fileEncoding = "UTF-8")
scores <- scores[scores$code %in% referentiels$eligibles, ]
scores <- scores[order(-scores$score), ]
codes <- unique(c(head(scores$code, 30), referentiels$petits, "FRA"))
if (anyNA(match(codes, scores$code))) stop("Pays absents des scores initiaux.")
if (anyNA(match(codes, referentiels$pays$ADM0_A3))) stop("Pays absents de la couche detaillee.")
debut <- 1L
fin <- length(codes)
if (length(arguments) == 3L) {
  indices <- suppressWarnings(as.integer(arguments[2:3]))
  if (anyNA(indices) || any(as.character(indices) != arguments[2:3]) ||
      indices[1] < 1L || indices[2] > length(codes) || indices[1] > indices[2]) {
    stop("Indices de tranche invalides.")
  }
  debut <- indices[1]
  fin <- indices[2]
}
cache <- file.path("resultats", paste0("cache-detail-v2-", type))
dir.create(cache, showWarnings = FALSE)
cache_simplifie <- file.path("resultats", paste0("cache-detail-simplifie-", type))
dir.create(cache_simplifie, showWarnings = FALSE)
resultats <- vector("list", length(codes))
geometries <- vector("list", length(codes))
for (i in seq.int(debut, fin)) {
  code <- codes[i]
  cat(i, "/", length(codes), code, "\n")
  contour <- lire_contour(code, referentiels)
  normalise <- NULL
  simplifier <- FALSE
  if (type == "rectangle" && contour$source == "geoBoundaries") {
    normalise <- normaliser_pays(contour$objet)
    simplifier <- nrow(st_coordinates(normalise$geom)) > 20000L
  }
  fichiers_empreinte <- c("formes.R", "sources.R", contour$fichier)
  if (simplifier) fichiers_empreinte <- c(fichiers_empreinte, "preciser.R")
  empreinte <- unname(tools::md5sum(fichiers_empreinte))
  fichier <- file.path(if (simplifier) cache_simplifie else cache, paste0(code, ".rds"))
  if (file.exists(fichier)) {
    entree <- readRDS(fichier)
    if (!identical(entree$empreinte, empreinte)) stop("Cache obsolete : ", fichier)
  } else {
    if (is.null(normalise)) normalise <- normaliser_pays(contour$objet)
    geom_optimisation <- normalise$geom
    if (simplifier) {
      geom_optimisation <- st_simplify(normalise$geom, dTolerance = 5 / normalise$echelle,
                                      preserveTopology = TRUE)
      if (score_iou(normalise$geom, geom_optimisation) < 0.998) {
        stop("Simplification trop importante pour ", code)
      }
    }
    resultat <- ajuster_forme(geom_optimisation, type)
    if (simplifier) resultat$score <- score_iou(normalise$geom, resultat$forme)
    forme_plane <- resultat$forme * normalise$echelle + normalise$centre
    st_crs(forme_plane) <- st_crs(normalise$projection)
    entree <- list(
      empreinte = empreinte,
      geometrie = st_transform(forme_plane, 4326)[[1]],
      score = data.frame(code = code, score_detail = resultat$score,
                         part_surface_detail = normalise$part_surface,
                         convergence_detail = resultat$convergence,
                         source_detail = if (simplifier) {
                           paste(contour$source, "(optimisation simplifiee 5 m)")
                         } else contour$source)
    )
    saveRDS(entree, fichier)
  }
  resultats[[i]] <- entree$score
  geometries[[i]] <- entree$geometrie
}
if (debut == 1L && fin == length(codes)) {
  resultats <- do.call(rbind, resultats)
  resultats <- merge(resultats, scores, by = "code", all.x = TRUE, sort = FALSE)
  resultats <- resultats[order(-resultats$score_detail), ]
  write.csv(resultats, file.path("resultats", paste0(type, "-detail.csv")),
            row.names = FALSE, fileEncoding = "UTF-8")
  contours <- st_sf(code = codes, geometry = st_sfc(geometries, crs = 4326))
  st_write(contours, file.path("resultats", paste0(type, "-detail.gpkg")),
           delete_dsn = TRUE, quiet = TRUE)
  cat("Candidats controles :", nrow(resultats), "; non convergents :",
      sum(resultats$convergence_detail != 0), "\n")
} else {
  cat("Tranche detaillee terminee :", debut, "-", fin, "\n")
}
