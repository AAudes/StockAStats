library(Rcpp)
library(ggplot2)
library(dplyr)

des_internationaux <- c(
  "ETUKNO", "EVGTIN", "DECAMP", "IELRUW",
  "EHIFSE", "RECALS", "ENTDOS", "OFXRIA",
  "NAVEDZ", "EIOATA", "GLENYU", "BMAQJO",
  "PLIBRA", "SPULTE", "AIMSOR", "ENHRIS"
)

lire_lexique <- function(chemin = file.path("data", "Lexique383.rds")) {
  if (!file.exists(chemin)) stop("Lexique introuvable : ", chemin)
  source <- readRDS(chemin)
  if (!"ortho" %in% names(source)) stop("Colonne ortho absente du lexique.")
  graphies <- unique(source$ortho[!is.na(source$ortho)])
  graphies <- graphies[grepl("^[[:alpha:]]+$", graphies)]
  graphies <- stringi::stri_trans_toupper(stringi::stri_trans_general(graphies, "Latin-ASCII"))
  graphies <- graphies[grepl("^[A-Z]+$", graphies) &
                         nchar(graphies) >= 3 & nchar(graphies) <= 17]
  resultat <- sort(unique(graphies), method = "radix")
  if (!length(resultat)) stop("Le lexique normalisé est vide.")
  resultat
}

score_mots <- function(mots) {
  longueurs <- nchar(mots)
  if (any(longueurs < 3)) stop("Les mots doivent contenir au moins trois lettres.")
  sum(ifelse(longueurs <= 4, 1L, ifelse(longueurs == 5, 2L,
      ifelse(longueurs == 6, 3L, ifelse(longueurs == 7, 5L, 11L)))))
}

compilateur <- function() Rcpp::sourceCpp("solveur.cpp")

distribution_e <- function(des) {
  chances <- vapply(strsplit(des, "", fixed = TRUE),
                    function(faces) sum(faces == "E") / length(faces), numeric(1))
  distribution <- 1
  for (p in chances) {
    distribution <- c(distribution * (1 - p), 0) + c(0, distribution * p)
  }
  data.frame(nombre_e = 0:length(chances), probabilite_exacte = distribution)
}

theme_article <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66", margin = margin(b = 10)),
          plot.caption = element_text(size = 8, colour = "#60766F", hjust = 0),
          panel.grid.minor = element_blank(), plot.margin = margin(15, 15, 15, 15))
}

graphe_scores <- function(scores) {
  ggplot(scores, aes(x = score)) +
    geom_histogram(binwidth = 20, boundary = 0, fill = "#397F72", colour = "white",
                   linewidth = 0.15) +
    scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
    labs(title = "Combien de points peut rapporter une grille ?",
         subtitle = "Score théorique : tous les mots du lexique trouvés, sans adversaire",
         x = "Points par grille", y = "Nombre de grilles",
         caption = "Simulation de 16 dés · Lexique 3.83, CC BY-SA 4.0") +
    theme_article()
}

graphe_longueurs <- function(scores) {
  tableau <- scores |> count(longueur_max) |>
    mutate(part = n / sum(n), etiquette = ifelse(longueur_max == 0, "Aucun", as.character(longueur_max)))
  tableau$etiquette <- factor(tableau$etiquette, levels = tableau$etiquette)
  ggplot(tableau, aes(x = etiquette, y = part)) +
    geom_col(fill = "#397F72", width = 0.72) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 1),
                       expand = expansion(mult = c(0, 0.08))) +
    labs(title = "Quelle longueur pour le mot le plus long ?",
         subtitle = "Longueur en lettres, y compris les deux lettres de la case QU",
         x = "Nombre de lettres du mot le plus long", y = "Part des grilles",
         caption = "Simulation de 16 dés · Lexique 3.83, CC BY-SA 4.0") +
    theme_article()
}

graphe_e <- function(scores) {
  tableau <- scores |>
    mutate(groupe = ifelse(nombre_e >= 6, "6 ou plus", as.character(nombre_e))) |>
    group_by(groupe) |>
    summarise(n = n(), mediane = median(score),
              bas = unname(quantile(score, 0.1)), haut = unname(quantile(score, 0.9)),
              .groups = "drop")
  tableau$groupe <- factor(tableau$groupe, levels = c(as.character(0:5), "6 ou plus"))
  ggplot(tableau, aes(x = groupe, y = mediane)) +
    geom_linerange(aes(ymin = bas, ymax = haut), linewidth = 1.4, colour = "#8FC5B0") +
    geom_point(size = 3.5, colour = "#1C6F62") +
    labs(title = "Davantage de E, davantage de points ?",
         subtitle = "Point : médiane · trait : du 10e au 90e percentile",
         x = "Nombre de E dans la grille", y = "Score théorique",
         caption = "Les groupes ne diffèrent pas seulement par les E · Lexique 3.83, CC BY-SA 4.0") +
    theme_article()
}

graphe_grille <- function(grille, score, nombre) {
  cases <- data.frame(colonne = rep(1:4, 4), ligne = rep(4:1, each = 4), lettre = grille)
  ggplot(cases, aes(colonne, ligne)) +
    geom_tile(fill = "#DDEFE4", colour = "white", linewidth = 2) +
    geom_text(aes(label = lettre), size = 14, fontface = "bold", colour = "#193C36") +
    coord_equal(expand = FALSE) +
    labs(title = "Une grille particulièrement riche",
         subtitle = paste0(format(score, big.mark = " ", scientific = FALSE), " points théoriques · ",
                           format(nombre, big.mark = " ", scientific = FALSE), " mots distincts"),
         caption = "Meilleure grille de notre échantillon, pas un maximum démontré") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 21, colour = "#193C36"),
          plot.subtitle = element_text(size = 11, colour = "#526D66", margin = margin(b = 10)),
          plot.caption = element_text(size = 9, colour = "#60766F", hjust = 0),
          plot.margin = margin(15, 15, 15, 15))
}

main <- function(n = 1000000L, graine = 20201226L) {
  if (length(n) != 1 || is.na(n) || !is.finite(n) ||
      n <= 0 || n > .Machine$integer.max || n != floor(n))
    stop("Le nombre de grilles doit être un entier positif.")
  if (length(graine) != 1 || is.na(graine) || !is.finite(graine) ||
      graine < 0 || graine > .Machine$integer.max || graine != floor(graine))
    stop("La graine doit être un entier entre 0 et ", .Machine$integer.max, ".")
  dictionnaire <- lire_lexique()
  compilateur()
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(graine)
  message("Simulation de ", format(n, big.mark = " "), " grilles et ",
          format(length(dictionnaire), big.mark = " "), " graphies...")
  resultat <- simuler_cpp(dictionnaire, des_internationaux, as.integer(n))
  scores <- resultat$scores
  meilleur <- scores[resultat$meilleur_id, ]
  if (score_mots(resultat$meilleurs_mots) != meilleur$score ||
      length(resultat$meilleurs_mots) != meilleur$nombre_mots ||
      !setequal(resoudre_cpp(resultat$meilleure_grille, dictionnaire), resultat$meilleurs_mots)) {
    stop("Le score de la meilleure grille ne correspond pas à ses mots.")
  }
  frequences <- resultat$frequences |>
    mutate(longueur = nchar(mot), part = grilles / n) |>
    arrange(longueur, desc(grilles), mot)
  groupes_e <- scores |>
    group_by(nombre_e) |>
    summarise(grilles = n(), mediane = median(score),
              q10 = unname(quantile(score, 0.1)), q90 = unname(quantile(score, 0.9)),
              .groups = "drop")
  groupes_e <- left_join(distribution_e(des_internationaux), groupes_e, by = "nombre_e")
  indicateurs <- data.frame(
    grilles = n, graine = graine, graphies = length(dictionnaire),
    mediane_score = median(scores$score),
    q10_score = unname(quantile(scores$score, 0.1)),
    q90_score = unname(quantile(scores$score, 0.9)),
    moyenne_score = mean(scores$score), grilles_vides = sum(scores$nombre_mots == 0),
    score_max = meilleur$score, mots_max = meilleur$nombre_mots,
    plus_long_mot = max(scores$longueur_max), meilleure_grille_id = resultat$meilleur_id
  )
  dir.create("graphs", showWarnings = FALSE)
  con <- gzfile(file.path("graphs", "scores.csv.gz"), "wt", encoding = "UTF-8")
  write.csv(scores, con, row.names = FALSE)
  close(con)
  write.csv(indicateurs, file.path("graphs", "indicateurs.csv"), row.names = FALSE)
  write.csv(groupes_e, file.path("graphs", "groupes-e.csv"), row.names = FALSE)
  write.csv(frequences, file.path("graphs", "frequences.csv"), row.names = FALSE)
  write.csv(data.frame(case = 1:16, lettre = resultat$meilleure_grille),
            file.path("graphs", "meilleure-grille.csv"), row.names = FALSE)
  write.csv(data.frame(mot = sort(resultat$meilleurs_mots)),
            file.path("graphs", "meilleurs-mots.csv"), row.names = FALSE)
  ggsave(file.path("graphs", "scores.png"), graphe_scores(scores),
         width = 10, height = 6.5, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "longueurs.png"), graphe_longueurs(scores),
         width = 10, height = 6.5, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "lettres-e.png"), graphe_e(scores),
         width = 10, height = 6.5, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "meilleure-grille.png"),
         graphe_grille(resultat$meilleure_grille, meilleur$score, meilleur$nombre_mots),
         width = 7, height = 7, dpi = 180, bg = "white", device = ragg::agg_png)
  print(indicateurs)
  print(groupes_e)
  print(head(frequences[frequences$longueur == 7, ], 10))
  print(head(frequences[frequences$longueur == 8, ], 10))
  print(matrix(resultat$meilleure_grille, nrow = 4, byrow = TRUE))
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 2) stop("Usage : Rscript analyse_boggle.R [nombre_de_grilles] [graine]")
  n <- if (length(args) >= 1) suppressWarnings(as.numeric(args[1])) else 1000000L
  graine <- if (length(args) >= 2) suppressWarnings(as.numeric(args[2])) else 20201226L
  main(n, graine)
}
