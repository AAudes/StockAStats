library(sf)
library(ggplot2)
library(jsonlite)

classes <- c("Inde", "Turquie", "Calicut", "Pérou ?", "Pays-Bas", "Autres noms")

associer_langues <- function(pays, mots) {
  if (anyDuplicated(mots$code) || any(!mots$categorie %in% classes) ||
      any(!nzchar(mots$source))) {
    stop("Codes linguistiques ou categories invalides")
  }
  lignes <- lapply(pays, function(p) {
    langues <- p$languages
    if (is.null(p$cca3) || is.null(p$name$common)) stop("Territoire invalide")
    if (is.null(langues) || !length(langues)) {
      return(data.frame(territoire = p$name$common, code_pays = p$cca3,
                        code_langue = NA_character_, langue_source = NA_character_))
    }
    data.frame(territoire = p$name$common, code_pays = p$cca3,
               code_langue = names(langues),
               langue_source = unlist(langues, use.names = FALSE))
  })
  langues <- do.call(rbind, lignes)
  if (anyDuplicated(vapply(pays, `[[`, character(1), "cca3"))) {
    stop("Codes de territoires dupliques")
  }
  index <- match(langues$code_langue, mots$code)
  # zho désigne le chinois en général, pas nécessairement le mandarin.
  index[!is.na(langues$code_langue) & langues$code_langue == "zho"] <- NA_integer_
  cbind(langues, mots[index, c("langue", "mot", "translitteration", "categorie",
                              "reference", "incertitude", "source")])
}

construire_carte <- function(monde, associations) {
  panneaux <- lapply(classes, function(classe) {
    subset <- associations[!is.na(associations$categorie) &
                             associations$categorie == classe, ]
    x <- monde
    x$selection <- x$iso_a3_eh %in% subset$code_pays
    x$classe <- classe
    x
  })
  cartes <- do.call(rbind, panneaux)
  cartes$classe <- factor(cartes$classe, levels = classes,
                          labels = c("Inde", "Turquie", "Calicut (Inde)",
                                     "Pérou : hypothèse", "Pays-Bas",
                                     "Autres références"))
  cartes$etat <- ifelse(!cartes$selection, "Non représenté",
    ifelse(cartes$classe == "Pérou : hypothèse", "Hypothèse", "Référence étudiée"))
  cartes$etat <- factor(cartes$etat, levels = c("Référence étudiée", "Hypothèse",
                                               "Non représenté"))
  cartes
}

main <- function() {
  dir.create("graphs", showWarnings = FALSE)
  mots <- read.csv("data/mots.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  renvois <- read.csv("data/renvois.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  pays <- fromJSON("data/countries.json", simplifyVector = FALSE)
  monde <- st_read("data/monde-natural-earth-110m.gpkg", quiet = TRUE)
  liens <- associer_langues(pays, mots)
  if (anyDuplicated(paste(liens$code_pays, liens$code_langue)) ||
      anyNA(renvois) || any(!renvois$lieu %in% classes)) {
    stop("Associations ou exemples invalides")
  }
  for (i in seq_len(nrow(renvois))) {
    candidat <- mots[mots$langue == renvois$langue[i] &
                       mots$categorie == renvois$lieu[i], ]
    if (nrow(candidat) != 1L ||
        !(renvois$mot[i] %in% c(candidat$mot, candidat$translitteration))) {
      stop("Exemple absent du lexique : ", renvois$langue[i])
    }
  }
  write.csv(liens, "graphs/pays-langues.csv", row.names = FALSE, na = "",
            fileEncoding = "UTF-8")
  codes <- vapply(pays, `[[`, character(1), "cca3")
  hors_carte <- pays[!codes %in% monde$iso_a3_eh]
  sans_code <- st_drop_geometry(monde[!monde$iso_a3_eh %in% codes, ])
  diagnostic <- rbind(
    data.frame(cas = "referentiel_sans_polygone",
               code = vapply(hors_carte, `[[`, character(1), "cca3"),
               nom = vapply(hors_carte, function(p) p$name$common, character(1))),
    data.frame(cas = "polygone_sans_correspondance",
               code = sans_code$iso_a3_eh, nom = sans_code$admin)
  )
  write.csv(diagnostic, "graphs/diagnostic-geo.csv", row.names = FALSE,
            fileEncoding = "UTF-8")
  cartes <- construire_carte(monde, liens)

  carte <- ggplot(cartes) +
    geom_sf(aes(fill = etat), colour = "white", linewidth = 0.1) +
    facet_wrap(~classe, ncol = 2) +
    scale_fill_manual(values = c("Référence étudiée" = "#287491", "Hypothèse" = "#c46d22",
                                 "Non représenté" = "#e0e0e0"), drop = FALSE) +
    coord_sf(crs = "+proj=robin", datum = NA) +
    labs(title = "Les noms de la dinde regardent ailleurs",
         subtitle = "Territoires où une langue du référentiel correspond à un mot de notre sélection",
         caption = paste("Plusieurs panneaux possibles par pays · Gris : non représenté, pas nécessairement absent",
                         "Langues : mledoze/countries (ODbL) · Fond : Natural Earth", sep = "\n")) +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 21),
          plot.subtitle = element_text(size = 12),
          strip.text = element_text(face = "bold", size = 14, hjust = 0),
          plot.caption = element_text(hjust = 0, size = 10),
          legend.position = "none", panel.spacing = unit(0.9, "lines"))
  ggsave("graphs/carte-references.png", carte, width = 15, height = 13, dpi = 150,
         bg = "white")

  renvois$position <- rev(seq_len(nrow(renvois)))
  renvois$gauche <- paste0(renvois$exemple, " · ", renvois$langue, " : ", renvois$mot)
  fleches <- ggplot(renvois, aes(y = position)) +
    geom_segment(aes(x = 0.52, xend = 0.72, yend = position),
                 arrow = grid::arrow(length = grid::unit(0.15, "inches")),
                 linewidth = 0.7, colour = "#287491") +
    geom_text(aes(x = 0, label = gauche), hjust = 0, size = 4.7) +
    geom_text(aes(x = 0.76, label = detail), hjust = 0, size = 4.7, fontface = "bold") +
    annotate("text", x = 0, y = max(renvois$position) + 0.8,
             label = "Un lieu d'exemple et son mot", hjust = 0, fontface = "bold", size = 4) +
    annotate("text", x = 0.76, y = max(renvois$position) + 0.8,
             label = "Lieu évoqué", hjust = 0, fontface = "bold", size = 4) +
    coord_cartesian(xlim = c(0, 1.3), ylim = c(0.5, max(renvois$position) + 1.3),
                    clip = "off") +
    labs(title = "Une dinde, plusieurs destinations",
         subtitle = "Les flèches relient un mot à la référence de son nom, pas à une route commerciale",
         caption = "Exemples choisis · Les renvois au Pérou sont des hypothèses") +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 20),
          plot.subtitle = element_text(size = 11),
          plot.caption = element_text(hjust = 0, size = 10),
          plot.margin = margin(15, 20, 15, 20))
  ggsave("graphs/renvois.png", fleches, width = 13, height = 6, dpi = 150, bg = "white")

  cat("Langues documentees :", nrow(mots), "\n")
  for (classe in classes) {
    pays_classe <- unique(liens$code_pays[!is.na(liens$categorie) & liens$categorie == classe])
    cat(classe, ": territoires du referentiel =", length(pays_classe),
        "; polygones visibles =", sum(monde$iso_a3_eh %in% pays_classe), "\n")
  }
}

if (sys.nframe() == 0L) main()
