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
cat("Sélection, mesure et invariance d'échelle : OK\n")
