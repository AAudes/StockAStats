source("analyse_peutinger.R", encoding = "UTF-8")

villes <- lire_villes()
stopifnot(nrow(villes) == 14, !anyDuplicated(villes$ville),
          all(villes$confiance_table >= 85), all(villes$confiance_geographique == 3))
sensibilite <- calculer_sensibilite(villes)
stopifnot(nrow(sensibilite) == nrow(villes),
          sensibilite$facteur_etirement[sensibilite$ville_retiree == "Bordeaux"] <
            mesurer_deformation(villes)$facteur_etirement)

exemple <- data.frame(x_km = c(0, 1, 0), y_km = c(0, 0, 1),
                      x_pixel = c(4, 7, 4), y_pixel = c(5, 5, 6))
stopifnot(mesurer_deformation(exemple)$facteur_etirement == 3)
transforme <- exemple
transforme$x_km <- exemple$x_km * 10 + 12
transforme$y_km <- exemple$y_km * 10 - 8
transforme$x_pixel <- exemple$x_pixel * 2 - 3
transforme$y_pixel <- exemple$y_pixel * 2 + 20
stopifnot(mesurer_deformation(transforme)$facteur_etirement == 3)
transforme$y_pixel <- 0
stopifnot(inherits(try(mesurer_deformation(transforme), silent = TRUE), "try-error"))

nuage <- normaliser_nuage(c(3, 5), c(-1, 1), "test")
stopifnot(diff(range(nuage$x)) == 1, diff(range(nuage$y)) == 1)

points <- data.frame(x_pixel = 0:3, y_pixel = 0:3,
                     x_km = 10 + 2 * (0:3), y_km = 20 - 3 * (0:3))
ajuste <- ajuster_echelles(points)
stopifnot(isTRUE(all.equal(unname(ajuste$coefficients), c(10, 2, 20, -3))),
          max(ajuste$villes$ecart_km) < 1e-10,
          max(ajuste$villes$ecart_sans_ville_km) < 1e-10)
points$x_km[4] <- points$x_km[4] + 6
ajuste <- ajuster_echelles(points)
stopifnot(abs(ajuste$villes$ecart_sans_ville_km[4] - 6) < 1e-10,
          ajuste$villes$ecart_sans_ville_km[4] > ajuste$villes$ecart_km[4])
points$x_pixel <- 1
stopifnot(inherits(try(ajuster_echelles(points), silent = TRUE), "try-error"))
points$x_pixel <- c(0, 1, 1, 1)
stopifnot(inherits(try(ajuster_echelles(points), silent = TRUE), "try-error"))
stopifnot(inherits(try(ajuster_echelles(points[1:2, ]), silent = TRUE), "try-error"))
points$x_pixel <- 0:3
points$y_km <- 20 + 3 * (0:3)
stopifnot(inherits(try(ajuster_echelles(points), silent = TRUE), "try-error"))
cat("Sélection, mesure, superposition et validation : OK\n")
