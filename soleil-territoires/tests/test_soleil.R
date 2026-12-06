source("analyse_soleil.R", encoding = "UTF-8")

instant <- as.POSIXct("2025-03-20 12:00:00", tz = "UTC")
stopifnot(position_soleil(instant, 0, 0) > 87)
stopifnot(position_soleil(instant, 0, 180) < -87)
stopifnot(position_soleil(instant, 90, 0) > -2)
stopifnot(inherits(try(position_soleil(instant, 91, 0), silent = TRUE), "try-error"))
lieux_test <- data.frame(lieu = c("Greenwich", "Antipode"),
                         latitude = c(0, 0), longitude = c(0, 180))
stopifnot(identical(dim(matrice_jour(instant, lieux_test)), c(1L, 2L)))
stopifnot(identical(as.logical(matrice_jour(instant, lieux_test)), c(TRUE, FALSE)))

papeete <- seq(as.POSIXct("2025-06-21 00:00:00", tz = "UTC"),
               as.POSIXct("2025-06-22 12:00:00", tz = "UTC"), by = 60)
jour <- position_soleil(papeete, -17.535, -149.570) >= -0.833
levee <- papeete[which(diff(as.integer(jour)) == 1) + 1]
coucher <- papeete[which(diff(as.integer(jour)) == -1) + 1]
coucher <- coucher[coucher > levee[1]]
stopifnot(length(levee) == 1, length(coucher) == 1)
stopifnot(abs(as.numeric(difftime(levee, as.POSIXct("2025-06-21 16:28:00", tz = "UTC"),
                                  units = "mins"))) <= 8)
stopifnot(abs(as.numeric(difftime(coucher, as.POSIXct("2025-06-22 03:31:00", tz = "UTC"),
                                  units = "mins"))) <= 8)

londres <- seq(as.POSIXct("2025-06-21 00:00:00", tz = "UTC"),
               as.POSIXct("2025-06-21 23:59:00", tz = "UTC"), by = 60)
jour_londres <- position_soleil(londres, 51.507, -0.128) >= -0.833
levee_londres <- londres[which(diff(as.integer(jour_londres)) == 1) + 1]
coucher_londres <- londres[which(diff(as.integer(jour_londres)) == -1) + 1]
stopifnot(length(levee_londres) == 1, length(coucher_londres) == 1)
stopifnot(abs(as.numeric(difftime(levee_londres,
                                  as.POSIXct("2025-06-21 03:44:00", tz = "UTC"),
                                  units = "mins"))) <= 8)
stopifnot(abs(as.numeric(difftime(coucher_londres,
                                  as.POSIXct("2025-06-21 20:20:00", tz = "UTC"),
                                  units = "mins"))) <= 8)

message("Tests solaires réussis.")
