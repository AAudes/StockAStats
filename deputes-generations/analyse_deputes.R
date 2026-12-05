library(dplyr)
library(ggplot2)

age_reference <- function(naissance, reference) {
  naissance <- as.Date(naissance)
  reference <- as.Date(reference)
  as.integer(format(reference, "%Y")) - as.integer(format(naissance, "%Y")) -
    as.integer(format(reference, "%m%d") < format(naissance, "%m%d"))
}

lire_donnees <- function(dossier = "data") {
  personnes <- read.csv(file.path(dossier, "deputes.csv"), stringsAsFactors = FALSE,
                       na.strings = "")
  legislatures <- read.csv(file.path(dossier, "legislatures.csv"), stringsAsFactors = FALSE)
  date_collecte <- readLines(file.path(dossier, "date-collecte.txt"), warn = FALSE)
  if (!all(c("legislature", "identifiant", "naissance", "source") %in% names(personnes)) ||
      !all(c("legislature", "debut") %in% names(legislatures)) ||
      anyDuplicated(personnes[c("legislature", "identifiant")]) ||
      anyDuplicated(legislatures$legislature) ||
      !identical(sort(legislatures$legislature), 1:17) ||
      !setequal(unique(personnes$legislature), legislatures$legislature) ||
      length(date_collecte) != 1 || is.na(as.Date(date_collecte))) {
    stop("Données de députés ou de législatures incomplètes.")
  }
  personnes$naissance <- as.Date(personnes$naissance)
  legislatures$debut <- as.Date(legislatures$debut)
  if (anyNA(personnes$identifiant) || anyNA(legislatures$debut) ||
      any(!is.na(personnes$naissance) & personnes$naissance > as.Date(date_collecte))) {
    stop("Identifiants ou dates de députés invalides.")
  }
  liste <- left_join(personnes, legislatures, by = "legislature") |>
    mutate(age = age_reference(naissance, debut),
           annee_naissance = as.integer(format(naissance, "%Y")),
           decennie = (annee_naissance %/% 10L) * 10L)
  if (any(liste$age < 18 | liste$age > 120, na.rm = TRUE)) {
    stop("Âge de référence incohérent.")
  }
  list(personnes = liste, date_collecte = as.Date(date_collecte))
}

resumer <- function(donnees) {
  personnes <- donnees$personnes
  statistiques <- personnes |>
    group_by(legislature, debut) |>
    summarise(effectif = n(), dates_connues = sum(!is.na(naissance)),
              age_median = median(age, na.rm = TRUE), .groups = "drop")
  if (any(statistiques$dates_connues == 0)) stop("Une législature n'a aucune date de naissance.")
  repartition <- personnes |>
    filter(!is.na(decennie)) |>
    count(legislature, decennie, name = "effectif") |>
    left_join(select(statistiques, legislature, dates_connues), by = "legislature") |>
    mutate(part = effectif / dates_connues)
  list(statistiques = statistiques, repartition = repartition)
}

theme_article <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 20, colour = "#233A4D"),
          plot.subtitle = element_text(size = 11, colour = "#536B7B", margin = margin(b = 12)),
          plot.caption = element_text(size = 8, colour = "#647782", hjust = 0),
          panel.grid.minor = element_blank(),
          plot.margin = margin(15, 20, 15, 15))
}

graphique_generations <- function(resume, date_collecte) {
  ggplot(resume$repartition, aes(x = legislature, y = decennie, fill = part)) +
    geom_tile(colour = "white", linewidth = 0.7) +
    geom_text(aes(label = ifelse(part >= 0.05, paste0(round(100 * part), " %"), ""),
                  colour = part >= 0.20), size = 3.1, show.legend = FALSE) +
    scale_colour_manual(values = c("FALSE" = "#244358", "TRUE" = "white")) +
    scale_fill_gradient(low = "#EDF4F5", high = "#245C85",
                        labels = scales::label_percent(accuracy = 1), name = "Part") +
    scale_x_continuous(breaks = 1:17, expand = expansion(add = 0.5)) +
    scale_y_continuous(breaks = sort(unique(resume$repartition$decennie)),
                       labels = function(x) paste0(x, "–", x + 9), expand = expansion(add = 0.5)) +
    labs(title = "Les générations qui ont siégé à l'Assemblée",
         subtitle = "Répartition des députés par décennie de naissance et par législature",
         x = "Législature de la Ve République", y = "Année de naissance",
         caption = paste0("Source : Assemblée nationale (Sycomore et données ouvertes), état au ",
                          format(date_collecte, "%d/%m/%Y"),
                          "\nUne personne par législature, remplaçants compris ; XVIIe en cours. Les parts inférieures à 5 % ne sont pas chiffrées.")) +
    theme_article() + theme(panel.grid = element_blank(), legend.position = "right")
}

graphique_ages <- function(resume, date_collecte) {
  ggplot(resume$statistiques, aes(x = legislature, y = age_median)) +
    geom_hline(yintercept = 50, colour = "#D9E5E8", linewidth = 0.5) +
    geom_line(colour = "#47788F", linewidth = 1) +
    geom_point(colour = "#217B96", size = 3) +
    geom_text(aes(label = format(age_median, decimal.mark = ",", trim = TRUE)),
              nudge_y = 0.8, colour = "#294A5D", size = 3.4) +
    scale_x_continuous(breaks = 1:17) +
    scale_y_continuous(limits = range(c(35, 65, resume$statistiques$age_median + 1)),
                       breaks = scales::breaks_width(5)) +
    labs(title = "Âge de référence des députés par législature",
         subtitle = "Âge médian au début de la législature, calculé pour toutes les personnes ayant siégé",
         x = "Législature de la Ve République", y = "Âge de référence (années)",
         caption = paste0("Source : Assemblée nationale, état au ", format(date_collecte, "%d/%m/%Y"),
                          "\nÂges calculés rétroactivement pour les personnes entrées plus tard : ce n'est pas une photographie des sièges.")) +
    theme_article() + theme(panel.grid.major.x = element_blank())
}

main <- function() {
  donnees <- lire_donnees()
  resume <- resumer(donnees)
  dir.create("graphs", showWarnings = FALSE)
  write.csv(resume$statistiques, file.path("graphs", "statistiques.csv"), row.names = FALSE)
  write.csv(resume$repartition, file.path("graphs", "decennies.csv"), row.names = FALSE)
  ggsave(file.path("graphs", "generations.png"),
         graphique_generations(resume, donnees$date_collecte),
         width = 13, height = 8, dpi = 180, bg = "white", device = ragg::agg_png)
  ggsave(file.path("graphs", "ages.png"),
         graphique_ages(resume, donnees$date_collecte),
         width = 13, height = 6, dpi = 180, bg = "white", device = ragg::agg_png)
  print(resume$statistiques)
}

if (sys.nframe() == 0) main()
