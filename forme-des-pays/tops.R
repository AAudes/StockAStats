source("formes.R", encoding = "UTF-8")
source("sources.R", encoding = "UTF-8")
library(ggplot2)

arguments <- commandArgs(trailingOnly = TRUE)
formes <- c(triangle = "Triangle \u00e9quilat\u00e9ral", carre = "Carr\u00e9",
            rectangle = "Rectangle", pentagone = "Pentagone r\u00e9gulier",
            hexagone = "Hexagone r\u00e9gulier", heptagone = "Heptagone r\u00e9gulier",
            octogone = "Octogone r\u00e9gulier", cercle = "Cercle")
if (length(arguments) != 1L || !arguments[1] %in% names(formes)) {
  stop("Indiquer une forme : ", paste(names(formes), collapse = ", "))
}
type <- arguments[1]
referentiels <- lire_referentiels()
scores <- read.csv(file.path("resultats", paste0(type, "-detail.csv")), fileEncoding = "UTF-8")
modeles <- st_read(file.path("resultats", paste0(type, "-detail.gpkg")), quiet = TRUE)
if (anyDuplicated(scores$code) || anyDuplicated(modeles$code)) stop("Codes dupliques.")
scores <- scores[order(-scores$score_detail), ]
if (nrow(scores) < 3L) stop("Moins de trois pays disponibles.")
if (any(scores$convergence_detail != 0)) {
  warning("Optimisations non convergentes : ",
          paste(scores$code[scores$convergence_detail != 0], collapse = ", "))
}
top <- head(scores, 3)
if (any(top$convergence_detail != 0)) stop("Un resultat du top 3 n'a pas converge.")
if (type == "rectangle") top$rapport_cotes <- NA_real_
contours_pays <- vector("list", 3)
contours_formes <- vector("list", 3)
for (i in seq_len(3)) {
  code <- top$code[i]
  normalise <- normaliser_pays(lire_contour(code, referentiels)$objet)
  modele <- st_transform(st_geometry(modeles[modeles$code == code, ]),
                         normalise$projection)
  modele <- (modele - normalise$centre) / normalise$echelle
  etiquette <- sprintf("%d. %s \u2014 %.1f %%", i, top$nom[i], 100 * top$score_detail[i])
  if (type == "rectangle") {
    sommets <- st_coordinates(modele)
    longueurs <- sqrt(rowSums((sommets[2:3, 1:2] - sommets[1:2, 1:2])^2))
    top$rapport_cotes[i] <- max(longueurs) / min(longueurs)
    etiquette <- paste0(etiquette, sprintf("\nRapport des c\u00f4t\u00e9s : %.2f",
                                           top$rapport_cotes[i]))
  }
  contours_pays[[i]] <- st_sf(etiquette = etiquette, geometry = normalise$geom)
  contours_formes[[i]] <- st_sf(etiquette = etiquette, geometry = modele)
}
contours_pays <- do.call(rbind, contours_pays)
contours_formes <- do.call(rbind, contours_formes)
carte <- ggplot() +
  geom_sf(data = contours_pays, fill = "#bae6fd", colour = "#0369a1", linewidth = 0.3) +
  geom_sf(data = contours_formes, fill = NA, colour = "#be123c", linewidth = 0.8) +
  facet_wrap(~ etiquette, nrow = 1) +
  labs(title = paste("Les trois silhouettes les mieux ajust\u00e9es :", formes[[type]]),
       subtitle = paste("Territoire en bleu, forme ajust\u00e9e en rouge ;",
                        "30 premiers \u00e0 1:50m, petits pays et France"),
       caption = paste("Natural Earth ; geoBoundaries ; \u00a9 contributeurs OpenStreetMap",
                       "selon les sources | Plus grand morceau | Ajustements exploratoires")) +
  theme_void(base_size = 12) +
  theme(strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
dir.create("graphs", showWarnings = FALSE)
ggsave(file.path("graphs", paste0("top3-", type, ".png")), carte,
       width = 12, height = 5, dpi = 150, bg = "white")
write.csv(top, file.path("graphs", paste0("top3-", type, ".csv")),
          row.names = FALSE, fileEncoding = "UTF-8")
sources <- lapply(top$code, function(code) {
  if (!code %in% referentiels$petits) {
    return(data.frame(code = code, source = "Natural Earth 1:10m",
                      annee = NA_character_, licence = "Public domain",
                      url_source = "https://www.naturalearthdata.com/",
                      url_licence = "https://www.naturalearthdata.com/about/terms-of-use/",
                      url_donnees = "https://www.naturalearthdata.com/downloads/10m-cultural-vectors/"))
  }
  manifest <- read.csv("data/geoboundaries-manifest.csv", fileEncoding = "UTF-8")
  meta <- manifest[manifest$code == code, ]
  if (nrow(meta) != 1L) stop("Source absente du manifeste pour ", code)
  data.frame(code = code, source = meta$source, annee = meta$annee,
             licence = meta$licence, url_source = meta$url_source,
             url_licence = meta$url_licence, url_donnees = meta$url)
})
write.csv(do.call(rbind, sources),
          file.path("graphs", paste0("top3-", type, "-sources.csv")),
          row.names = FALSE, fileEncoding = "UTF-8")
print(top)
