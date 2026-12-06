library(ggplot2)

personnages <- c(
  Rachel = "Rachel Green",
  Monica = "Monica Geller",
  Phoebe = "Phoebe Buffay",
  Joey = "Joey Tribbiani",
  Chandler = "Chandler Bing",
  Ross = "Ross Geller"
)

calculer_relations <- function(transcriptions) {
  colonnes <- c("speaker", "season", "episode", "scene")
  absentes <- setdiff(colonnes, names(transcriptions))
  if (length(absentes)) {
    stop("Colonnes manquantes : ", paste(absentes, collapse = ", "))
  }
  if (!nrow(transcriptions)) stop("Le jeu de données ne contient aucune réplique.")

  cle_scene <- paste(
    transcriptions[["season"]],
    transcriptions[["episode"]],
    transcriptions[["scene"]],
    sep = "-"
  )
  scenes <- unique(cle_scene)
  locuteurs <- as.character(transcriptions[["speaker"]])
  lignes_principaux <- which(!is.na(locuteurs) & locuteurs %in% unname(personnages))
  presence <- matrix(
    FALSE,
    nrow = length(scenes),
    ncol = length(personnages),
    dimnames = list(NULL, names(personnages))
  )
  if (length(lignes_principaux)) {
    presence[cbind(
      match(cle_scene[lignes_principaux], scenes),
      match(locuteurs[lignes_principaux], unname(personnages))
    )] <- TRUE
  }

  nombre_personnages <- rowSums(presence)
  paires <- utils::combn(seq_along(personnages), 2)
  tableaux_paires <- lapply(seq_len(ncol(paires)), function(i) {
    a <- paires[1, i]
    b <- paires[2, i]
    ensemble <- presence[, a] & presence[, b]
    union <- presence[, a] | presence[, b]
    data.frame(
      personnage_1 = names(personnages)[a],
      personnage_2 = names(personnages)[b],
      scenes_communes = sum(ensemble),
      scenes_a_deux = sum(ensemble & nombre_personnages == 2),
      indice_jaccard = sum(ensemble) / sum(union),
      stringsAsFactors = FALSE
    )
  })
  tableaux_trios <- lapply(utils::combn(seq_along(personnages), 3, simplify = FALSE),
                           function(indices) {
    exactement_trois <- nombre_personnages == 3 &
      rowSums(presence[, indices, drop = FALSE]) == 3
    data.frame(
      personnages = paste(names(personnages)[indices], collapse = " – "),
      scenes_a_trois = sum(exactement_trois),
      stringsAsFactors = FALSE
    )
  })

  list(
    presence = presence,
    scenes_personnage = colSums(presence),
    personnages = data.frame(
      personnage = names(personnages),
      scenes_avec_replique = unname(colSums(presence)),
      stringsAsFactors = FALSE
    ),
    paires = do.call(rbind, tableaux_paires),
    trios = do.call(rbind, tableaux_trios),
    indicateurs = data.frame(
      indicateur = c(
        "Scenes dans la source",
        "Scenes avec au moins un personnage principal parlant",
        "Scenes avec exactement deux personnages principaux parlants",
        "Scenes avec exactement trois personnages principaux parlants"
      ),
      valeur = c(
        length(scenes),
        sum(nombre_personnages > 0),
        sum(nombre_personnages == 2),
        sum(nombre_personnages == 3)
      )
    )
  )
}

matrice_paires <- function(relations, mesure) {
  niveaux <- names(personnages)
  resultat <- expand.grid(
    personnage_1 = niveaux,
    personnage_2 = niveaux,
    stringsAsFactors = FALSE
  )
  resultat$nombre <- NA_real_
  for (i in seq_len(nrow(resultat))) {
    a <- resultat$personnage_1[i]
    b <- resultat$personnage_2[i]
    if (a == b) {
      if (mesure == "scenes_communes") {
        resultat$nombre[i] <- relations$scenes_personnage[a]
      }
    } else {
      paire <- relations$paires[
        (relations$paires$personnage_1 == a & relations$paires$personnage_2 == b) |
          (relations$paires$personnage_1 == b & relations$paires$personnage_2 == a),
      ]
      resultat$nombre[i] <- paire[[mesure]]
    }
  }
  resultat$personnage_1 <- factor(resultat$personnage_1, levels = niveaux)
  resultat$personnage_2 <- factor(resultat$personnage_2, levels = rev(niveaux))
  resultat$etiquette <- ifelse(is.na(resultat$nombre), "", as.character(resultat$nombre))
  plage <- range(resultat$nombre, na.rm = TRUE)
  seuil_contraste <- plage[1] + 0.65 * diff(plage)
  resultat$couleur_texte <- ifelse(
    !is.na(resultat$nombre) & resultat$nombre > seuil_contraste,
    "#FFFFFF", "#12372F"
  )
  resultat
}

graphe_paires <- function(relations, mesure) {
  donnees <- matrice_paires(relations, mesure)
  sous_titre <- switch(
    mesure,
    scenes_communes = "Diagonale : scènes où le personnage parle · autres cases : scènes communes",
    scenes_a_deux = "Exactement deux des six personnages principaux parlent dans la scène",
    indice_jaccard = "Scènes communes / scènes où au moins l'un des deux personnages parle"
  )
  titre <- switch(
    mesure,
    scenes_communes = "Qui partage le plus de scènes ?",
    scenes_a_deux = "Les scènes en tête-à-tête",
    indice_jaccard = "Quelle part de leurs scènes ont-ils en commun ?"
  )
  etiquettes <- if (mesure == "indice_jaccard") {
    ifelse(is.na(donnees$nombre), "", sprintf("%.1f%%", donnees$nombre * 100))
  } else {
    donnees$etiquette
  }
  ggplot(donnees, aes(x = personnage_1, y = personnage_2, fill = nombre)) +
    geom_tile(colour = "white", linewidth = 0.8) +
    geom_text(
      aes(label = etiquettes, colour = couleur_texte),
      size = 5, fontface = "bold", show.legend = FALSE
    ) +
    scale_colour_identity() +
    scale_fill_gradient(
      low = "#E8F1EB", high = "#247A68", na.value = "#F5F5F2",
      name = if (mesure == "indice_jaccard") "Indice de Jaccard" else "Nombre de scènes",
      labels = if (mesure == "indice_jaccard") scales::label_percent() else scales::label_number()
    ) +
    coord_equal() +
    labs(title = titre, subtitle = sous_titre, x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", colour = "#193C36", size = 17),
      plot.subtitle = element_text(colour = "#526D66"),
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 35, hjust = 1, face = "bold"),
      axis.text.y = element_text(face = "bold"),
      legend.position = "right"
    )
}

graphe_trios <- function(trios) {
  ggplot(trios, aes(
    x = reorder(personnages, scenes_a_trois),
    y = scenes_a_trois,
    fill = scenes_a_trois
  )) +
    geom_col(width = 0.78, show.legend = FALSE) +
    geom_text(aes(label = scenes_a_trois), hjust = -0.25, colour = "#193C36", size = 3.2) +
    coord_flip(clip = "off") +
    scale_fill_gradient(low = "#B9DCCB", high = "#247A68") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(
      title = "Les trios qui partagent une scène",
      subtitle = "Scènes où exactement ces trois personnages principaux parlent",
      x = NULL, y = "Nombre de scènes"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      plot.title = element_text(face = "bold", colour = "#193C36", size = 17),
      plot.subtitle = element_text(colour = "#526D66"),
      panel.grid.major.y = element_blank(),
      plot.margin = margin(10, 24, 10, 10)
    )
}

main <- function() {
  if (!requireNamespace("friends", quietly = TRUE)) {
    stop("Installez d'abord le package de données avec install.packages('friends').")
  }
  version_source <- as.character(utils::packageVersion("friends"))
  if (version_source != "0.1.0") {
    stop("Cette analyse a été vérifiée avec friends 0.1.0 ; version trouvée : ",
         version_source, ".")
  }
  source <- new.env(parent = emptyenv())
  utils::data("friends", package = "friends", envir = source)
  if (!exists("friends", envir = source, inherits = FALSE)) {
    stop("Le package friends ne contient pas l'objet de données attendu.")
  }
  donnees <- get("friends", envir = source, inherits = FALSE)
  locuteurs <- unique(as.character(donnees[["speaker"]]))
  if (!all(unname(personnages) %in% locuteurs)) {
    stop("Le jeu de données ne contient pas les six personnages principaux attendus.")
  }
  relations <- calculer_relations(donnees)

  dir.create("graphs", showWarnings = FALSE)
  write.csv(relations$paires, "graphs/paires.csv", row.names = FALSE)
  write.csv(relations$personnages, "graphs/personnages.csv", row.names = FALSE)
  write.csv(relations$trios, "graphs/trios.csv", row.names = FALSE)
  write.csv(relations$indicateurs, "graphs/indicateurs.csv", row.names = FALSE)
  ggsave(
    "graphs/scenes-communes.png",
    graphe_paires(relations, "scenes_communes"),
    width = 9, height = 7, dpi = 180, bg = "white", device = ragg::agg_png
  )
  ggsave(
    "graphs/scenes-a-deux.png",
    graphe_paires(relations, "scenes_a_deux"),
    width = 9, height = 7, dpi = 180, bg = "white", device = ragg::agg_png
  )
  ggsave(
    "graphs/indice-jaccard.png",
    graphe_paires(relations, "indice_jaccard"),
    width = 9, height = 7, dpi = 180, bg = "white", device = ragg::agg_png
  )
  ggsave(
    "graphs/trios.png", graphe_trios(relations$trios),
    width = 9, height = 9, dpi = 180, bg = "white", device = ragg::agg_png
  )
  print(relations$indicateurs)
  print(relations$paires[order(relations$paires$scenes_communes), ])
  print(relations$trios[order(-relations$trios$scenes_a_trois), ])
}

if (sys.nframe() == 0) main()
