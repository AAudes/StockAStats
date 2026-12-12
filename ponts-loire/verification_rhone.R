library(sf)

eau <- st_transform(st_read("resultats/ign-eau-rhone-france.geojson", quiet = TRUE), 2154)
routes <- st_transform(st_read("resultats/ign-croisements-rhone-france.geojson",
                               quiet = TRUE), 2154)
croisements <- suppressWarnings(st_intersection(routes, st_union(eau)))
reperes <- data.frame(
  pont = c("Pont du Teil", "Pont de la Guillotiere"),
  nom_ign = c("AV DU PONT DU RHONE", "PONT DE LA GUILLOTIERE"),
  longitude = c(4.69234, 4.8382495),
  latitude = c(44.552042, 45.7566977)
)
points <- st_transform(st_as_sf(reperes, coords = c("longitude", "latitude"),
                               crs = 4326), 2154)
for (i in seq_len(nrow(points))) {
  distances <- as.numeric(st_distance(points[i, ], croisements))
  candidats <- which(!is.na(croisements$nom_collaboratif_gauche) &
                       croisements$nom_collaboratif_gauche == points$nom_ign[i] &
                       !is.na(croisements$acces_vehicule_leger) &
                       croisements$acces_vehicule_leger == "Libre")
  if (!length(candidats) || min(distances[candidats]) > 100) {
    stop("Croisement routier attendu non retrouve a moins de 100 m : ", points$pont[i])
  }
  cat(points$pont[i], ": croisement retrouve a",
      round(min(distances[candidats])), "m du repere\n")
}
