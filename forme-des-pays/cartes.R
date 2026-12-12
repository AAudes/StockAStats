source("formes.R", encoding = "UTF-8")
library(ggplot2)

scores <- read.csv("resultats/hexagone.csv", fileEncoding = "UTF-8")
pays <- st_read("data/pays.gpkg", quiet = TRUE)
hexagones <- st_read("resultats/hexagone.gpkg", quiet = TRUE)
if (!"FRA" %in% scores$code || anyDuplicated(scores$code) ||
    anyDuplicated(hexagones$code)) stop("Resultats incomplets ou identifiants dupliques.")
dir.create("graphs", showWarnings = FALSE)

pays$score <- scores$score[match(pays$adm0_a3, scores$code)]
carte <- ggplot(pays) +
  geom_sf(aes(fill = score), colour = "white", linewidth = 0.08) +
  scale_fill_viridis_c(limits = c(0, 1), labels = scales::label_percent(),
                       na.value = "grey90", name = "Superposition") +
  coord_sf(crs = st_crs("+proj=robin"), datum = NA) +
  labs(title = "Premier tri : la forme hexagonale \u00e0 l'\u00e9chelle mondiale",
       subtitle = "Score calcul\u00e9 sur le plus grand morceau de chaque territoire",
       caption = "Contours : Natural Earth 1:50m | Ajustements approch\u00e9s") +
  theme_void(base_size = 12) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave("graphs/hexagones-monde.png", carte, width = 13, height = 7, dpi = 150,
       bg = "white")

choix <- unique(c(head(scores$code, 8), "FRA"))
contours_pays <- vector("list", length(choix))
contours_formes <- vector("list", length(choix))
for (i in seq_along(choix)) {
  code <- choix[i]
  ligne <- scores[match(code, scores$code), ]
  normalise <- normaliser_pays(pays[pays$adm0_a3 == code, ])
  hexagone <- st_transform(st_geometry(hexagones[hexagones$code == code, ]),
                           normalise$projection)
  hexagone <- (hexagone - normalise$centre) / normalise$echelle
  etiquette <- sprintf("%s \u2014 %.1f %%", ligne$nom, 100 * ligne$score)
  contours_pays[[i]] <- st_sf(etiquette = etiquette, geometry = normalise$geom)
  contours_formes[[i]] <- st_sf(etiquette = etiquette, geometry = hexagone)
}
contours_pays <- do.call(rbind, contours_pays)
contours_formes <- do.call(rbind, contours_formes)
carte <- ggplot() +
  geom_sf(data = contours_pays, fill = "#bae6fd", colour = "#0369a1", linewidth = 0.3) +
  geom_sf(data = contours_formes, fill = NA, colour = "#be123c", linewidth = 0.8) +
  facet_wrap(~ etiquette, ncol = 3) +
  labs(title = "Premier tri des silhouettes hexagonales et la France",
       subtitle = "Contours 1:50m : petits pays tr\u00e8s simplifi\u00e9s, classement \u00e0 v\u00e9rifier",
       caption = "Contours : Natural Earth 1:50m | Plus grand morceau seulement") +
  theme_void(base_size = 12) +
  theme(strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
ggsave("graphs/hexagones-exemples.png", carte, width = 12, height = 10, dpi = 150,
       bg = "white")
