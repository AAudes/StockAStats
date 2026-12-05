source("analyse_toilettes.R")

arrets <- classer_temps(c(0, 1.99, 2, 5, 10, 15, Inf))
stopifnot(as.character(arrets) == c(classes_temps[1], classes_temps[1],
                                    classes_temps[2:6]))

lignes <- st_sfc(
  st_linestring(rbind(c(0, 0), c(100, 0), c(100, 100))),
  st_linestring(rbind(c(300, 0), c(400, 0))), crs = 2154
)
reseau <- construire_graphe(st_sf(geometry = lignes), pas_m = 25)
points <- st_as_sf(data.frame(x = c(0, 100, 300), y = c(0, 100, 0)),
                   coords = c("x", "y"), crs = 2154)
destination <- st_as_sf(data.frame(x = 100, y = 0), coords = c("x", "y"), crs = 2154)
resultat <- calculer_distances(reseau, points, destination)
stopifnot(isTRUE(all.equal(resultat$distance_m[1:2], c(100, 100))),
          is.infinite(resultat$distance_m[3]))
destinations <- rbind(destination, points[1, ])
resultat <- calculer_distances(reseau, points, destinations)
stopifnot(isTRUE(all.equal(resultat$distance_m[1:2], c(0, 100))),
          is.infinite(resultat$distance_m[3]))

arr <- st_sf(c_ar = 1L, geometry = st_sfc(st_polygon(list(rbind(
  c(0, 0), c(100, 0), c(100, 100), c(0, 100), c(0, 0)))), crs = 2154))
exemples <- st_as_sf(
  data.frame(x = c(10, 20, 30, 40, 200), y = rep(10, 5),
             type = c("Sanisette", "WC", "Urinoir", "WC", "WC"),
             statut = c("En service", "Hors service", "En service", "En service", "En service")),
  coords = c("x", "y"), crs = 2154
)
stopifnot(nrow(selectionner_toilettes(exemples, arr)) == 2)
message("Tests des toilettes et du réseau réussis.")
