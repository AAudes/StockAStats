source("formes.R", encoding = "UTF-8")
source("sources.R", encoding = "UTF-8")
library(ggplot2)

referentiels <- lire_referentiels()
contour <- lire_contour("FRA", referentiels)
normalise <- normaliser_pays(contour$objet)
formes <- c(hexagone = "Hexagone r\u00e9gulier", carre = "Carr\u00e9",
            rectangle = "Rectangle", cercle = "Cercle")
contours_pays <- vector("list", length(formes))
contours_formes <- vector("list", length(formes))
scores <- vector("list", length(formes))
for (i in seq_along(formes)) {
  type <- names(formes)[i]
  cat(type, "\n")
  resultat <- ajuster_forme(normalise$geom, type)
  etiquette <- sprintf("%s \u2014 %.1f %%", formes[[i]], 100 * resultat$score)
  contours_pays[[i]] <- st_sf(etiquette = etiquette, geometry = normalise$geom)
  contours_formes[[i]] <- st_sf(etiquette = etiquette, geometry = resultat$forme)
  scores[[i]] <- data.frame(forme = type, score = resultat$score,
                            convergence = resultat$convergence)
}
contours_pays <- do.call(rbind, contours_pays)
contours_formes <- do.call(rbind, contours_formes)
graphique <- ggplot() +
  geom_sf(data = contours_pays, fill = "#bae6fd", colour = "#0369a1", linewidth = 0.3) +
  geom_sf(data = contours_formes, fill = NA, colour = "#be123c", linewidth = 0.8) +
  facet_wrap(~ etiquette, ncol = 2) +
  labs(title = "La France continentale face aux formes g\u00e9om\u00e9triques",
       subtitle = "Territoire en bleu, forme ajust\u00e9e en rouge",
       caption = "Natural Earth 1:10m | Corse et outre-mer exclus | Ajustements approch\u00e9s") +
  theme_void(base_size = 12) +
  theme(strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
dir.create("graphs", showWarnings = FALSE)
ggsave("graphs/france-formes.png", graphique, width = 10, height = 8, dpi = 150,
       bg = "white")
tableau <- do.call(rbind, scores)
write.csv(tableau, "graphs/france-formes.csv", row.names = FALSE)
if (any(tableau$convergence != 0)) {
  warning("Optimisations non convergentes : ",
          paste(tableau$forme[tableau$convergence != 0], collapse = ", "))
}
print(tableau)
