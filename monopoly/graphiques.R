library(ggplot2)

scenarios <- expand.grid(plafond = 3:5, echanges = c("sans", "avec"),
                         stock = c(32, 1000), stringsAsFactors = FALSE)
fichiers <- file.path("resultats", sprintf("simulation-%d-%s-%d.csv",
                                           scenarios$plafond, scenarios$echanges,
                                           scenarios$stock))
absents <- fichiers[!file.exists(fichiers)]
if (length(absents)) stop("Résultats absents : ", paste(absents, collapse = ", "))
donnees <- do.call(rbind, lapply(seq_len(nrow(scenarios)), function(i) {
  x <- read.csv(fichiers[i])
  if (nrow(x) < 4 || any(x$plafond != scenarios$plafond[i]) ||
      any(x$stock != scenarios$stock[i]) ||
      any(x$avec_echanges != (scenarios$echanges[i] == "avec")) ||
      any(x$gagne & !x$termine) || any(table(x$siege) != nrow(x) / 4)) {
    stop("Résultats incohérents : ", fichiers[i])
  }
  x
}))
groupes <- split(donnees, list(donnees$plafond, donnees$avec_echanges, donnees$stock),
                 drop = TRUE)
resume <- do.call(rbind, lapply(groupes, function(x) {
  n <- nrow(x)
  p <- mean(x$gagne)
  z <- qnorm(.975)
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  marge <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  data.frame(plafond = x$plafond[1], echanges = x$avec_echanges[1],
             stock = x$stock[1], parties = n, gagne_avant_limite = p,
             ic_inf = centre - marge, ic_sup = centre + marge,
             non_termine = mean(!x$termine), perte_avant_limite = mean(x$termine & !x$gagne),
             construction = mean(x$constructions > 0),
             penurie = mean(x$penuries > 0), echange = mean(x$echanges > 0))
}))
dir.create("graphs", showWarnings = FALSE)
write.csv(resume, "graphs/resultats.csv", row.names = FALSE, fileEncoding = "UTF-8")
resume$strategie <- factor(resume$plafond, levels = 3:5,
                           labels = c("3 maisons", "4 maisons", "Hôtels"))
resume$echange_label <- ifelse(resume$echanges, "Avec échanges", "Sans échanges")
resume$stock_label <- ifelse(resume$stock == 32, "32 maisons", "1 000 maisons (hypothétique)")
resume$stock_label <- factor(resume$stock_label,
                             levels = c("32 maisons", "1 000 maisons (hypothétique)"))
theme_article <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 17, colour = "#193C36"),
          plot.subtitle = element_text(colour = "#526D66"),
          panel.grid.minor = element_blank(),
          plot.caption = element_text(colour = "#526D66", hjust = 0),
          strip.text = element_text(face = "bold"))
}
batiments <- data.frame(stade = factor(c("3 maisons", "4 maisons", "3 hôtels"),
                                       levels = c("3 maisons", "4 maisons", "3 hôtels")),
                        maisons = c(9, 12, 0), hotels = c(0, 0, 3))
schema <- ggplot(batiments, aes(x = stade, y = maisons)) +
  geom_col(fill = "#479483", width = 0.6) +
  geom_text(aes(label = paste(maisons, "maisons")), vjust = -0.5,
            colour = "#193C36", size = 4) +
  scale_y_continuous(breaks = seq(0, 12, 3), limits = c(0, 14)) +
  labs(title = "Combien de maisons restent sur un groupe de trois rues ?",
       subtitle = "Un hôtel remplace quatre maisons, qui retournent à la banque",
       x = NULL, y = "Maisons immobilisées sur les trois rues",
       caption = "Les trois hôtels mobilisent aussi trois pions hôtel ; les étapes intermédiaires ne sont pas représentées.") +
  theme_article()
ggsave(file.path("graphs", "maisons.png"), schema, width = 10, height = 5, dpi = 150, bg = "white")
g <- ggplot(resume, aes(x = strategie, y = gagne_avant_limite)) +
  geom_col(fill = "#479483", width = 0.65) +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0.16, linewidth = 0.6) +
  facet_grid(echange_label ~ stock_label) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 0.5)) +
  labs(title = "Trois maisons, quatre maisons ou hôtels ?",
       subtitle = paste("Un joueur étudié face à trois adversaires limités à trois maisons ;",
                        "victoires avant 1 000 tours de table"),
       x = NULL, y = "Victoires observées",
       caption = paste("400 simulations par cas · intervalles de Wilson à 95 %",
                       "Les parties inachevées ne sont pas des défaites ; modèle exploratoire",
                       sep = "\n")) +
  theme_article()
ggsave(file.path("graphs", "victoires.png"), g, width = 11, height = 7, dpi = 150, bg = "white")

reel <- resume[resume$stock == 32, ]
issues <- rbind(
  transform(reel, issue = "Victoire avant la limite", proportion = gagne_avant_limite),
  transform(reel, issue = "Défaite avant la limite", proportion = perte_avant_limite),
  transform(reel, issue = "Partie non terminée", proportion = non_termine)
)
issues$issue <- factor(issues$issue,
                       levels = c("Victoire avant la limite", "Défaite avant la limite",
                                  "Partie non terminée"))
g <- ggplot(issues, aes(x = strategie, y = proportion, fill = issue)) +
  geom_col(width = 0.7) +
  facet_wrap(~ echange_label) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  scale_fill_manual(values = c("#479483", "#D98C62", "#A9B4B0"), name = NULL) +
  labs(title = "Combien de parties vont jusqu'au bout ?",
       subtitle = "Stock de 32 maisons ; calcul arrêté après 1 000 tours de table au maximum",
       x = NULL, y = "Part des simulations",
       caption = "Les parties inachevées empêchent de déduire le taux de victoire final.") +
  theme_article() + theme(legend.position = "bottom")
ggsave(file.path("graphs", "issues.png"), g, width = 10, height = 6, dpi = 150, bg = "white")
print(resume)
