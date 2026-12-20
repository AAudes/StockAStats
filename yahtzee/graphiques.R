library(ggplot2)

parties <- read.csv("resultats/parties.csv", fileEncoding = "UTF-8")
cases <- read.csv("resultats/cases.csv", fileEncoding = "UTF-8")
if (!all(c("optimal", "heuristique") %in% unique(parties$strategie)) ||
    anyDuplicated(parties[c("strategie", "partie")]) ||
    nrow(cases) != 13L * nrow(parties)) stop("Résultats incohérents.")

etiquettes <- c(optimal = "Stratégie optimale", heuristique = "Heuristique simple")
resume <- do.call(rbind, lapply(split(parties, parties$strategie), function(x) {
  n <- nrow(x)
  data.frame(strategie = x$strategie[1], parties = n, moyenne = mean(x$score),
             ecart_type = sd(x$score), erreur_standard = sd(x$score) / sqrt(n),
             mediane = median(x$score), q10 = unname(quantile(x$score, 0.1)),
             q90 = unname(quantile(x$score, 0.9)),
             bonus_superieur = mean(x$bonus_superieur > 0),
             bonus_yahtzee = mean(x$bonus_yahtzee > 0))
}))
resume$libelle <- unname(etiquettes[resume$strategie])
parties$libelle <- factor(etiquettes[parties$strategie], levels = etiquettes)
dir.create("graphs", showWarnings = FALSE)
write.csv(resume, "graphs/resume.csv", row.names = FALSE, fileEncoding = "UTF-8")

theme_article <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 19, colour = "#193C36"),
          plot.subtitle = element_text(colour = "#526D66"),
          plot.caption = element_text(colour = "#526D66", hjust = 0),
          panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold"))
}
graphe <- ggplot(parties, aes(x = score, fill = libelle)) +
  geom_histogram(binwidth = 20, boundary = 0, colour = "white") +
  geom_vline(data = resume, aes(xintercept = moyenne), inherit.aes = FALSE,
             colour = "#7F3E2C", linewidth = 0.8, linetype = "dashed") +
  facet_wrap(~ libelle, ncol = 1) +
  scale_fill_manual(values = c("#479483", "#D98C62"), guide = "none") +
  labs(title = "Deux façons de jouer au Yahtzee",
       subtitle = paste0(nrow(parties) / 2, " parties simulées par stratégie ;",
                         " les pointillés indiquent les moyennes"),
       x = "Score final", y = "Nombre de parties",
       caption = paste("L'heuristique est une règle artificielle, pas un échantillon de joueurs.",
                       "Règles Yahtzee avec joker et bonus ; simulations à un joueur.", sep = "\n")) +
  theme_article()
ggsave("graphs/scores.png", graphe, width = 10, height = 7, dpi = 150, bg = "white")

noms <- c("As", "Deux", "Trois", "Quatre", "Cinq", "Six",
          "Brelan", "Carré", "Full", "Petite suite", "Grande suite", "Yahtzee", "Chance")
moyennes <- aggregate(points ~ strategie + categorie, cases, mean)
moyennes$categorie <- noms[moyennes$categorie + 1L]
bonus <- do.call(rbind, lapply(split(parties, parties$strategie), function(x) {
  data.frame(strategie = x$strategie[1], categorie = c("Bonus supérieur", "Bonus Yahtzee"),
             points = c(mean(x$bonus_superieur), mean(x$bonus_yahtzee)))
}))
moyennes <- rbind(moyennes, bonus)
moyennes$categorie <- factor(moyennes$categorie, levels = rev(c(noms, "Bonus supérieur", "Bonus Yahtzee")))
moyennes$libelle <- factor(etiquettes[moyennes$strategie], levels = etiquettes)
if (anyNA(moyennes$categorie) ||
    any(abs(aggregate(points ~ strategie, moyennes, sum)$points -
            resume$moyenne[match(sort(unique(moyennes$strategie)), resume$strategie)]) > 1e-8)) {
  stop("Décomposition des scores incohérente.")
}
write.csv(moyennes, "graphs/contributions.csv", row.names = FALSE, fileEncoding = "UTF-8")
graphe <- ggplot(moyennes, aes(x = points, y = categorie, fill = libelle)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = c("#479483", "#D98C62"), name = NULL) +
  labs(title = "D'où viennent les points ?",
       subtitle = "Score moyen par case et bonus, zéros compris",
       x = "Points moyens par partie", y = NULL,
       caption = "Une même partie remplit chaque case une fois ; le bonus Yahtzee peut être multiple.") +
  theme_article() + theme(legend.position = "bottom")
ggsave("graphs/contributions.png", graphe, width = 10, height = 8, dpi = 150, bg = "white")
