source("controle_ign.R", encoding = "UTF-8")

zones_riveraines <- function(eau, taille_m = 30000) {
  if (st_crs(eau) != st_crs(2154)) stop("La grille attend des coordonnees Lambert-93.")
  if (!is.finite(taille_m) || taille_m <= 0) stop("Taille de grille invalide.")
  emprise <- st_bbox(eau)
  if (emprise["xmin"] == emprise["xmax"]) emprise["xmax"] <- emprise["xmax"] + 1
  if (emprise["ymin"] == emprise["ymax"]) emprise["ymax"] <- emprise["ymax"] + 1
  grille <- st_make_grid(st_as_sfc(emprise), cellsize = taille_m)
  grille[lengths(st_intersects(grille, eau)) > 0L]
}

collecter_rhone_francais <- function() {
  cache <- file.path("resultats", "cache-rhone-ign-v2")
  dir.create(cache, showWarnings = FALSE, recursive = TRUE)
  fichier_eau <- file.path(cache, "eau-rhone.geojson")
  eau <- lire_wfs("troncon_hydrographique", paste(
    "BBOX(geometrie,4.2,43.2,6.3,46.6,'CRS:84')",
    "AND code_du_cours_d_eau_bdcarthage = 'V---0000'"
  ), cache = fichier_eau)
  eau$consulte_utc <- format(file.info(fichier_eau)$mtime, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  eau <- st_transform(eau, 2154)
  grille <- zones_riveraines(eau)
  if (!length(grille)) stop("Aucune zone riveraine.")
  cat("Zones de collecte :", length(grille), "\n")
  routes <- lapply(seq_along(grille), function(i) {
    enveloppe <- st_bbox(st_transform(grille[i], 4326))
    filtre <- sprintf(paste0(
      "BBOX(geometrie,%.7f,%.7f,%.7f,%.7f,'CRS:84')",
      " AND position_par_rapport_au_sol = '1' AND etat_de_l_objet = 'En service'"
    ), enveloppe["xmin"] - 0.01, enveloppe["ymin"] - 0.01,
       enveloppe["xmax"] + 0.01, enveloppe["ymax"] + 0.01)
    fichier <- file.path(cache, sprintf("routes-%03d.geojson", i))
    cat("Zone", i, "/", length(grille), "\n")
    objet <- lire_wfs("troncon_de_route", filtre, cache = fichier, vide_autorise = TRUE)
    if (is.null(objet)) return(NULL)
    objet$consulte_utc <- format(file.info(fichier)$mtime, "%Y-%m-%d %H:%M:%S", tz = "UTC")
    Sys.sleep(0.25)
    objet
  })
  routes <- Filter(Negate(is.null), routes)
  if (!length(routes)) stop("Aucun troncon routier n'a ete collecte.")
  routes <- do.call(rbind, routes)
  if (anyNA(routes$cleabs)) stop("Un identifiant de troncon routier est absent.")
  routes <- routes[!duplicated(routes$cleabs), ]
  routes <- st_transform(routes, 2154)
  candidats <- selectionner_croisements(routes, eau)
  if (!nrow(candidats)) stop("Aucun croisement detecte.")
  st_write(st_transform(eau, 4326), file.path("resultats", "ign-eau-rhone-france.geojson"),
           delete_dsn = TRUE, quiet = TRUE)
  st_write(st_transform(candidats, 4326),
           file.path("resultats", "ign-croisements-rhone-france.geojson"),
           delete_dsn = TRUE, quiet = TRUE)
  resume <- data.frame(
    zones = length(grille), troncons_eau = nrow(eau), troncons_routiers = nrow(routes),
    troncons_croises = nrow(candidats),
    acces_libre = sum(!is.na(candidats$acces_vehicule_leger) &
                        candidats$acces_vehicule_leger == "Libre")
  )
  write.csv(resume, file.path("resultats", "rhone-france-resume.csv"), row.names = FALSE)
  print(resume)
}

if (sys.nframe() == 0L) collecter_rhone_francais()
