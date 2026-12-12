source("formes.R", encoding = "UTF-8")

hexagone <- polygone_regulier(6, c(0, 0), 1, 0.31)
stopifnot(abs(score_iou(hexagone, hexagone) - 1) < 1e-12)
stopifnot(score_iou(hexagone, hexagone + c(10, 0)) == 0)
ajustement <- ajuster_forme(hexagone, "hexagone")
stopifnot(ajustement$score > 0.995)

rectangle_test <- rectangle(c(0, 0), 1, 0.17, 3)
ajustement <- ajuster_forme(rectangle_test, "rectangle")
stopifnot(ajustement$score > 0.995)
carre <- ajuster_forme(rectangle_test, "carre")
stopifnot(carre$score < 0.8, ajustement$score > carre$score)
stopifnot(inherits(try(ajuster_forme(hexagone, "forme inconnue"), silent = TRUE),
                   "try-error"))

grand <- rbind(c(0, 0), c(2, 0), c(2, 2), c(0, 2), c(0, 0))
petit <- rbind(c(4, 0), c(5, 0), c(5, 1), c(4, 1), c(4, 0))
pays_test <- st_sf(geometry = st_sfc(st_multipolygon(list(list(grand), list(petit))),
                                    crs = 4326))
selection <- normaliser_pays(pays_test)
stopifnot(selection$part_surface > 0.79, selection$part_surface < 0.81,
          abs(as.numeric(st_area(selection$geom)) - 1) < 1e-10)
cat("Tests de similarite et ajustement : OK\n")
