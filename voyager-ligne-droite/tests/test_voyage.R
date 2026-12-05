source("analyse_voyage.R", encoding = "UTF-8")
sf_use_s2(FALSE)

trajet <- scinder_antimeridien(rbind(c(179, 10), c(-179, 12)))
stopifnot(length(trajet) == 2,
          isTRUE(all.equal(unname(tail(trajet[[1]], 1)), matrix(c(180, 11), nrow = 1))),
          isTRUE(all.equal(unname(head(trajet[[2]], 1)), matrix(c(-180, 11), nrow = 1))))

test_cercle <- grand_cercle(0, 75, 1)
stopifnot(all(vapply(test_cercle, function(x) max(abs(x[, 2])) <= 15 + 1e-8 &&
                       max(abs(diff(x[, 1]))) <= 180, logical(1))))
stopifnot(inherits(try(grand_cercle(180, 45), silent = TRUE), "try-error"),
          inherits(try(grand_cercle(0, 45, 0.7), silent = TRUE), "try-error"))

pays <- lire_pays()
travail <- st_set_crs(pays, NA)
grille <- calculer_grille(travail, 0.25)
stopifnot(isTRUE(all.equal(range(grille$latitudes), c(-89.75, 89.75))),
          length(grille$longitudes) == 1440,
          length(grille$complets) == 720)
direction <- st_sfc(grand_cercle(-60, 45, 0.1))
antipode <- st_sfc(grand_cercle(120, 135, 0.1))
stopifnot(setequal(st_intersects(direction, travail)[[1]],
                   st_intersects(antipode, travail)[[1]]))
meridien <- union(st_intersects(demi_meridiens(-157.5), travail)[[1]],
                  st_intersects(demi_meridiens(22.5), travail)[[1]])
stopifnot(setequal(meridien, st_intersects(st_sfc(grand_cercle(-157.5, 0, 0.1)), travail)[[1]]))
stopifnot(setequal(st_intersects(paralleles(0), travail)[[1]],
                   st_intersects(st_sfc(grand_cercle(0, 90, 0.1)), travail)[[1]]))
cat("Antiméridien, géométrie des grands cercles et antipodes : OK\n")
