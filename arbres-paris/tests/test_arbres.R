source("analyse_arbres.R", encoding = "UTF-8")

classement <- classer_genres(c("Platanus", "Acer", "Fraxinus", NA, ""))
stopifnot(identical(as.character(classement),
                    c("Platanus", "Acer", "Autres / inconnu", "Autres / inconnu",
                      "Autres / inconnu")))

rectangle <- function(xmin, ymin, xmax, ymax) {
  st_polygon(list(rbind(c(xmin, ymin), c(xmax, ymin), c(xmax, ymax),
                        c(xmin, ymax), c(xmin, ymin))))
}
arr <- st_sf(c_ar = 1:2, geometry = st_sfc(
  rectangle(0, 0, 1000, 1000), rectangle(1000, 0, 2000, 1000), crs = 2154
))
bois <- st_sf(geometry = st_sfc(rectangle(500, 0, 1000, 1000), crs = 2154))
points <- st_as_sf(data.frame(x = c(100, 600, 1500, 2500), y = 500,
                              genre = c("Acer", "Acer", "Tilia", "Acer"),
                              domanialite = c("Alignement", "Jardin", "Jardin", "Jardin"),
                              hauteurenm = c(10, 5, 0, 20)),
                   coords = c("x", "y"), crs = 2154)
points <- attribuer_zones(points, arr, bois)
stopifnot(identical(points$c_ar, c(1L, 1L, 2L, NA_integer_)),
          identical(points$dans_bois, c(FALSE, TRUE, FALSE, FALSE)))
resultats <- resumer_donnees(points, arr, bois)
premier <- resultats$arrondissements[1, ]
stopifnot(premier$arbres_avec_bois == 2, premier$arbres_hors_bois == 1,
          abs(premier$surface_hors_bois_km2 - 0.5) < 1e-10,
          abs(premier$densite_hors_bois - 2) < 1e-10,
          resultats$indicateurs$arbres_hors_paris == 1,
          resultats$indicateurs$hauteurs_positives == 1,
          resultats$indicateurs$hauteur_mediane_m == 10,
          sum(resultats$genres$nombre) == 2,
          sum(resultats$domaines$nombre) == 2)

points_limite <- st_as_sf(data.frame(x = 1000, y = 500), coords = c("x", "y"), crs = 2154)
stopifnot(inherits(try(attribuer_zones(points_limite, arr, bois), silent = TRUE), "try-error"))
stopifnot(inherits(try(attribuer_zones(st_transform(points, 4326), arr, bois), silent = TRUE),
                   "try-error"))
cat("Périmètres, densités et mesures : OK\n")
