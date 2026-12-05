source("analyse_drapeaux.R", encoding = "UTF-8")

svg <- charToRaw(paste0(
  '<svg xmlns="http://www.w3.org/2000/svg" width="3" height="1">',
  '<rect width="1" height="1" fill="red" fill-opacity="0.5"/>',
  '<rect x="1" width="1" height="1" fill="blue"/></svg>'
))
image <- rsvg::rsvg(svg)
resultat <- analyser_pixels(image)
alpha_rouge <- image[1, 1, 4]
stopifnot(abs(resultat$rouge - alpha_rouge / (1 + alpha_rouge)) < 1e-10,
          resultat$vert == 0,
          abs(resultat$bleu - 1 / (1 + alpha_rouge)) < 1e-10,
          sum(resultat$dominantes$part) > 0.999999,
          setequal(resultat$dominantes$couleur, c("#FF0000", "#0000FF")))
image[, , 4] <- 0
image[, , 1:3] <- 0
stopifnot(inherits(try(analyser_pixels(image), silent = TRUE), "try-error"))
stopifnot(inherits(try(analyser_pixels(array(1, c(1, 1, 3))), silent = TRUE), "try-error"))
image[1, 1, ] <- c(1, 0, 0, 0.5)
stopifnot(inherits(try(analyser_pixels(image), silent = TRUE), "try-error"))

tester_resultats_invalides <- function() {
  pays <- lire_pays()
  dossier <- tempfile()
  dir.create(dossier)
  dir.create(file.path(dossier, "data"))
  fichiers <- file.path("data", c("couleurs.csv", "dominantes.csv"))
  stopifnot(all(file.copy(fichiers, file.path(dossier, "data"))))
  precedent <- getwd()
  on.exit({
    setwd(precedent)
    unlink(dossier, recursive = TRUE)
  })
  setwd(dossier)
  lire_resultats(pays)
  couleurs <- read.csv(fichiers[1])
  couleurs$rouge[1] <- 2
  write.csv(couleurs, fichiers[1], row.names = FALSE)
  stopifnot(inherits(try(lire_resultats(pays), silent = TRUE), "try-error"))
  couleurs$rouge[1] <- 0
  write.csv(couleurs, fichiers[1], row.names = FALSE)
  stopifnot(inherits(try(lire_resultats(pays), silent = TRUE), "try-error"))
  stopifnot(file.copy(file.path(precedent, fichiers[1]), fichiers[1], overwrite = TRUE))
  dominantes <- read.csv(fichiers[2])
  dominantes$part[1:2] <- 0.6
  write.csv(dominantes, fichiers[2], row.names = FALSE)
  stopifnot(inherits(try(lire_resultats(pays), silent = TRUE), "try-error"))
}
tester_resultats_invalides()
cat("Moyenne sRGB, transparence et couleurs dominantes : OK\n")
