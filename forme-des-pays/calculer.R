source("formes.R", encoding = "UTF-8")

arguments <- commandArgs(trailingOnly = TRUE)
formes <- c("triangle", "carre", "rectangle", "pentagone", "hexagone",
            "heptagone", "octogone", "cercle")
if (!length(arguments) || !length(arguments) %in% c(1L, 3L) ||
    !arguments[1] %in% formes) {
  stop("Indiquer une forme et, facultativement, les indices de debut et de fin : ",
       paste(formes, collapse = ", "))
}
type <- arguments[1]
pays <- st_read("data/pays.gpkg", quiet = TRUE)
pays <- pays[pays$adm0_a3 != "ATA", ]
debut <- 1L
fin <- nrow(pays)
if (length(arguments) == 3L) {
  indices <- suppressWarnings(as.integer(arguments[2:3]))
  if (anyNA(indices) || any(as.character(indices) != arguments[2:3]) ||
      indices[1] < 1L || indices[2] > nrow(pays) || indices[1] > indices[2]) {
    stop("Indices de tranche invalides.")
  }
  debut <- indices[1]
  fin <- indices[2]
}
dir.create("resultats", showWarnings = FALSE)
cache <- file.path("resultats", paste0("cache-", type))
dir.create(cache, showWarnings = FALSE)
empreinte <- unname(tools::md5sum(c("formes.R", "data/pays.gpkg")))
scores <- vector("list", nrow(pays))
geometries <- vector("list", nrow(pays))
for (i in seq.int(debut, fin)) {
  cat(i, "/", nrow(pays), pays$name_fr[i], "\n")
  fichier <- file.path(cache, paste0(pays$adm0_a3[i], ".rds"))
  if (file.exists(fichier)) {
    entree <- readRDS(fichier)
    if (!identical(entree$empreinte, empreinte)) {
      stop("Cache obsolete : ", fichier, ". Utiliser un nouveau repertoire de resultats.")
    }
  } else {
    normalise <- normaliser_pays(pays[i, ])
    resultat <- ajuster_forme(normalise$geom, type)
    forme_plane <- resultat$forme * normalise$echelle + normalise$centre
    st_crs(forme_plane) <- st_crs(normalise$projection)
    entree <- list(
      empreinte = empreinte,
      geometrie = st_transform(forme_plane, 4326)[[1]],
      score = data.frame(
        code = pays$adm0_a3[i], nom = pays$name_fr[i], nom_source = pays$admin[i],
        forme = type, score = resultat$score, part_surface = normalise$part_surface,
        convergence = resultat$convergence
      )
    )
    saveRDS(entree, fichier)
  }
  geometries[[i]] <- entree$geometrie
  scores[[i]] <- entree$score
}
if (debut == 1L && fin == nrow(pays)) {
  tableau <- do.call(rbind, scores)
  tableau <- tableau[order(-tableau$score), ]
  write.csv(tableau, file.path("resultats", paste0(type, ".csv")), row.names = FALSE,
            fileEncoding = "UTF-8")
  contours <- st_sf(code = pays$adm0_a3, geometry = st_sfc(geometries, crs = 4326))
  st_write(contours, file.path("resultats", paste0(type, ".gpkg")),
           delete_dsn = TRUE, quiet = TRUE)
  cat("Resultats :", nrow(tableau), "; optimisations non convergentes :",
      sum(tableau$convergence != 0), "\n")
} else {
  cat("Tranche terminee :", debut, "-", fin, "\n")
}
