colonnes_requises <- c(
  "game_id", "season", "season_type", "game_play_number", "period_number",
  "clock_display_value", "home_score", "away_score", "game_spread", "game_date"
)

verifier_pbp <- function(pbp) {
  absentes <- setdiff(colonnes_requises, names(pbp))
  if (length(absentes) > 0L) {
    stop("Colonnes play-by-play absentes : ", paste(absentes, collapse = ", "))
  }
  if (nrow(pbp) == 0L) stop("Le play-by-play est vide.")
  if (anyNA(pbp$game_id) || anyNA(pbp$game_play_number)) {
    stop("Les identifiants de match et numéros de jeu ne peuvent pas être manquants.")
  }
  pbp
}

annee_saison_fin <- function(saison) {
  valeur <- as.character(saison)
  annee <- suppressWarnings(as.integer(substr(valeur, 1L, 4L)))
  intervalle <- grepl("^\\d{4}-\\d{2}$", valeur)
  annee[intervalle] <- annee[intervalle] + 1L
  annee
}

horloge_en_secondes <- function(horloge) {
  parties <- strsplit(as.character(horloge), ":", fixed = TRUE)
  vapply(parties, function(partie) {
    if (length(partie) != 2L) return(NA_real_)
    minutes <- suppressWarnings(as.numeric(partie[1L]))
    secondes <- suppressWarnings(as.numeric(partie[2L]))
    if (!is.finite(minutes) || !is.finite(secondes) ||
        minutes < 0 || secondes < 0 || secondes >= 60) {
      return(NA_real_)
    }
    60 * minutes + secondes
  }, numeric(1))
}

extraire_etat <- function(match, identifiant) {
  match <- match[order(match$game_play_number), , drop = FALSE]
  exclusion <- function(raison) {
    list(
      etats = NULL,
      exclusion = data.frame(
        game_id = as.character(identifiant),
        raison = raison,
        stringsAsFactors = FALSE
      )
    )
  }
  scores_finaux <- which(!is.na(match$home_score) & !is.na(match$away_score))
  if (length(scores_finaux) == 0L) {
    return(exclusion("scores finaux absents"))
  }
  dernier <- match[scores_finaux[length(scores_finaux)], , drop = FALSE]
  score_domicile_final <- dernier$home_score[[1L]]
  score_exterieur_final <- dernier$away_score[[1L]]
  if (score_domicile_final == score_exterieur_final) {
    return(exclusion("égalité finale dans la source"))
  }

  avant_quatrieme <- match[
    !is.na(match$period_number) &
      match$period_number == 3L &
      !is.na(match$home_score) &
      !is.na(match$away_score),
    ,
    drop = FALSE
  ]
  if (nrow(avant_quatrieme) == 0L) {
    return(exclusion("score à la fin du troisième quart-temps absent"))
  }
  avant_quatrieme <- avant_quatrieme[nrow(avant_quatrieme), , drop = FALSE]

  quatrieme <- match[
    !is.na(match$period_number) &
      match$period_number == 4L &
      !is.na(match$home_score) &
      !is.na(match$away_score),
    ,
    drop = FALSE
  ]
  if (nrow(quatrieme) == 0L) {
    return(exclusion("événements du quatrième quart-temps absents"))
  }
  secondes_quatrieme <- horloge_en_secondes(quatrieme$clock_display_value)
  horloge_valide <- is.finite(secondes_quatrieme) &
    secondes_quatrieme >= 0 & secondes_quatrieme <= 720
  quatrieme <- quatrieme[horloge_valide, , drop = FALSE]
  secondes_quatrieme <- secondes_quatrieme[horloge_valide]
  if (nrow(quatrieme) == 0L ||
      max(secondes_quatrieme) < 600 ||
      min(secondes_quatrieme) > 5) {
    return(exclusion("horloge du quatrième quart-temps incomplète"))
  }

  temps <- sort(
    unique(c(seq(720, 60, by = -15), seq(60, 0, by = -5))),
    decreasing = TRUE
  )
  etats_reglementaires <- rbind(avant_quatrieme, quatrieme)
  etats_reglementaires$seconds_remaining <- c(720, secondes_quatrieme)
  etats_reglementaires <- etats_reglementaires[
    order(etats_reglementaires$game_play_number),
    ,
    drop = FALSE
  ]
  lignes <- vapply(temps, function(cible) {
    candidats <- which(etats_reglementaires$seconds_remaining >= cible)
    if (length(candidats) == 0L) return(NA_integer_)
    temps_candidats <- etats_reglementaires$seconds_remaining[candidats]
    temps_le_plus_proche <- min(temps_candidats)
    derniers_candidats <- candidats[temps_candidats == temps_le_plus_proche]
    derniers_candidats[length(derniers_candidats)]
  }, integer(1))
  if (anyNA(lignes)) {
    return(exclusion("play-by-play incomplet dans le quatrième quart-temps"))
  }

  spreads_valides <- unique(match$game_spread[is.finite(match$game_spread)])
  spread <- if (length(spreads_valides) == 1L) spreads_valides else NA_real_

  etats <- etats_reglementaires[lignes, , drop = FALSE]
  donnees <- data.frame(
    game_id = as.character(identifiant),
    season_end = annee_saison_fin(etats$season),
    game_date = as.character(etats$game_date),
    seconds_remaining = temps,
    score_margin_home = etats$home_score - etats$away_score,
    home_win = as.integer(score_domicile_final > score_exterieur_final),
    game_spread = spread,
    stringsAsFactors = FALSE
  )
  list(etats = donnees, exclusion = NULL)
}

construire_etats <- function(pbp) {
  pbp <- verifier_pbp(pbp)
  type_saison <- suppressWarnings(as.integer(as.character(pbp$season_type)))
  saison_fin <- annee_saison_fin(pbp$season)
  garder <- type_saison %in% c(2L, 3L) &
    !is.na(saison_fin) & saison_fin >= 2002L & saison_fin <= 2025L
  pbp <- pbp[garder, , drop = FALSE]
  if (nrow(pbp) == 0L) {
    stop("Aucun match de saison régulière ou de playoffs entre 2002 et 2025.")
  }

  matchs <- split(pbp, pbp$game_id, drop = TRUE)
  resultat <- lapply(names(matchs), function(identifiant) {
    extraire_etat(matchs[[identifiant]], identifiant)
  })
  valides <- vapply(resultat, function(x) !is.null(x$etats), logical(1))
  if (!any(valides)) {
    stop("Aucun match ne possède une couverture exploitable du quatrième quart-temps.")
  }
  etats <- do.call(rbind, lapply(resultat[valides], `[[`, "etats"))
  exclusions <- if (any(!valides)) {
    do.call(rbind, lapply(resultat[!valides], `[[`, "exclusion"))
  } else {
    data.frame(game_id = character(), raison = character())
  }
  rownames(etats) <- NULL
  if (anyNA(etats$season_end)) stop("Une saison n'a pas pu être déterminée.")
  if (anyNA(etats$home_win)) stop("Le vainqueur final est absent d'un match.")
  list(etats = etats, exclusions = exclusions)
}

formule_score_temps <- stats::as.formula(
  paste(
    "home_win ~ splines::ns(score_margin_home, df = 5) *",
    "splines::ns(seconds_remaining, df = 4)"
  )
)

formule_avec_cote <- stats::as.formula(
  paste(
    "home_win ~ splines::ns(score_margin_home, df = 5) *",
    "splines::ns(seconds_remaining, df = 4) +",
    "splines::ns(game_spread, df = 3) *",
    "splines::ns(seconds_remaining, df = 3)"
  )
)

ajuster_modele <- function(formule, donnees) {
  modele <- stats::glm(
    formule,
    data = donnees,
    family = stats::binomial(),
    control = stats::glm.control(maxit = 100L)
  )
  if (!isTRUE(modele$converged)) stop("Le modèle logistique n'a pas convergé.")
  modele
}

evaluer_modele <- function(donnees, prediction, nom) {
  if (length(prediction) != nrow(donnees) ||
      any(!is.finite(prediction))) {
    stop("Prédictions invalides pour le modèle ", nom, ".")
  }
  prediction <- pmin(pmax(prediction, 1e-6), 1 - 1e-6)
  donnees$erreur_brier <- (prediction - donnees$home_win)^2
  donnees$erreur_log <- -(
    donnees$home_win * log(prediction) +
      (1 - donnees$home_win) * log(1 - prediction)
  )
  matchs <- split(donnees, donnees$game_id, drop = TRUE)
  par_match <- do.call(rbind, lapply(matchs, function(x) {
    data.frame(
      brier = mean(x$erreur_brier),
      log_loss = mean(x$erreur_log)
    )
  }))
  n_matchs <- nrow(par_match)
  if (n_matchs < 2L) stop("Au moins deux matchs sont requis pour évaluer un modèle.")
  resumer <- function(x) {
    moyenne <- mean(x)
    marge <- stats::qt(0.975, df = n_matchs - 1L) *
      stats::sd(x) / sqrt(n_matchs)
    c(moyenne = moyenne, ic95_inferieur = moyenne - marge,
      ic95_superieur = moyenne + marge)
  }
  brier <- resumer(par_match$brier)
  log_loss <- resumer(par_match$log_loss)
  data.frame(
    modele = nom,
    matchs = n_matchs,
    etats = nrow(donnees),
    brier = brier["moyenne"],
    brier_ic95_inferieur = brier["ic95_inferieur"],
    brier_ic95_superieur = brier["ic95_superieur"],
    log_loss = log_loss["moyenne"],
    log_loss_ic95_inferieur = log_loss["ic95_inferieur"],
    log_loss_ic95_superieur = log_loss["ic95_superieur"],
    row.names = NULL
  )
}

calibration_par_tranche <- function(donnees, prediction, nom) {
  prediction <- pmin(pmax(prediction, 0), 1)
  tranche <- cut(
    prediction,
    breaks = seq(0, 1, by = 0.05),
    include.lowest = TRUE,
    right = TRUE
  )
  resume <- stats::aggregate(
    cbind(prediction, home_win) ~ tranche,
    data = transform(donnees, prediction = prediction, tranche = tranche),
    FUN = mean
  )
  effectifs <- as.data.frame(table(tranche))
  names(effectifs) <- c("tranche", "etats")
  resume$etats <- effectifs$etats[match(resume$tranche, effectifs$tranche)]
  resume$modele <- nom
  resume
}

etiquette_probabilite <- function(probabilite) {
  if (any(!is.finite(probabilite) | probabilite < 0 | probabilite > 1)) {
    stop("Probabilité hors de l'intervalle [0, 1].")
  }
  ifelse(
    probabilite < 0.01, "<1 %",
    ifelse(probabilite > 0.99, ">99 %",
           paste0(round(100 * probabilite), " %"))
  )
}

dessiner_probabilites <- function(grille, sortie) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Le package ggplot2 est requis pour produire le graphique.")
  }
  etiquettes <- c(
    "0–1 %", "1–5 %", "5–10 %", "10–25 %", "25–50 %",
    "50–75 %", "75–90 %", "90–95 %", "95–99 %", "99–100 %"
  )
  grille$tranche <- cut(
    grille$probability_home_win,
    breaks = c(0, 0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99, 1),
    labels = etiquettes, include.lowest = TRUE, right = FALSE
  )
  if (anyNA(grille$tranche)) stop("Probabilités invalides sur la grille.")
  reperes <- grille[
    grille$seconds_remaining %in% c(240, 60) &
      grille$score_margin_home %in% c(-10, -5, 0, 5, 10),
    , drop = FALSE
  ]
  reperes$etiquette <- etiquette_probabilite(reperes$probability_home_win)
  niveaux <- c(0.05, 0.25, 0.50, 0.75, 0.95)
  matrice <- stats::xtabs(
    probability_home_win ~ seconds_remaining + score_margin_home,
    data = grille
  )
  contours <- grDevices::contourLines(
    x = as.numeric(rownames(matrice)), y = as.numeric(colnames(matrice)),
    z = unclass(matrice), levels = niveaux
  )
  etiquettes_contours <- do.call(rbind, lapply(niveaux, function(niveau) {
    morceaux <- contours[vapply(contours, function(x) x$level == niveau, logical(1))]
    if (length(morceaux) == 0L) stop("Courbe de niveau introuvable : ", niveau)
    points <- do.call(rbind, lapply(morceaux, function(x) {
      data.frame(seconds_remaining = x$x, score_margin_home = x$y)
    }))
    point <- points[which.min(abs(points$seconds_remaining - 540)), , drop = FALSE]
    point$etiquette <- etiquette_probabilite(niveau)
    point
  }))

  graphique <- ggplot2::ggplot(
    grille,
    ggplot2::aes(
      x = seconds_remaining,
      y = score_margin_home,
      fill = tranche
    )
  ) +
    ggplot2::geom_raster() +
    ggplot2::geom_contour(
      breaks = niveaux,
      colour = "#172D3A", alpha = 0.7, linewidth = 0.4,
      inherit.aes = FALSE,
      mapping = ggplot2::aes(
        x = seconds_remaining, y = score_margin_home, z = probability_home_win
      )
    ) +
    ggplot2::geom_label(
      data = reperes, ggplot2::aes(label = etiquette),
      fill = "white", colour = "#172D3A", alpha = 0.92,
      size = 3.7, linewidth = 0, fontface = "bold",
      show.legend = FALSE
    ) +
    ggplot2::geom_label(
      data = etiquettes_contours,
      ggplot2::aes(x = seconds_remaining, y = score_margin_home, label = etiquette),
      inherit.aes = FALSE, fill = "white", colour = "#172D3A",
      size = 3.4, linewidth = 0.3, label.padding = grid::unit(0.12, "lines"),
      show.legend = FALSE
    ) +
    ggplot2::scale_x_reverse(
      breaks = c(seq(720, 0, by = -120), 60),
      labels = function(x) paste0(x %/% 60, " min")
    ) +
    ggplot2::scale_y_continuous(breaks = seq(-20, 20, by = 5)) +
    ggplot2::scale_fill_manual(
      values = c(
        "#7F3B08", "#B35806", "#E08214", "#FDB863", "#FEE0B6",
        "#D1E5F0", "#92C5DE", "#4393C3", "#2166AC", "#053061"
      ),
      drop = FALSE,
      guide = ggplot2::guide_legend(reverse = TRUE)
    ) +
    ggplot2::labs(
      title = "Probabilité de victoire de l'équipe à domicile",
      subtitle = "Courbes : mêmes probabilités · Encadrés à 4 et 1 min : valeurs estimées",
      x = "Temps restant au quatrième quart-temps",
      y = "Écart domicile − extérieur (points)",
      fill = "Chances de\nvictoire",
      caption = paste(
        "Modèle score-temps, évalué sur les saisons 2023–2025.",
        "Valeurs arrondies ; <1 % et >99 % ne signifient pas 0 % ou 100 %."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", colour = "#233A4D", size = 17
      ),
      plot.subtitle = ggplot2::element_text(colour = "#536B7B"),
      plot.caption = ggplot2::element_text(
        size = 9, colour = "#647782", hjust = 0
      ),
      legend.key.height = grid::unit(0.55, "cm"),
      panel.grid = ggplot2::element_blank()
    )
  ggplot2::ggsave(
    sortie, graphique, width = 10, height = 7, dpi = 180, bg = "white"
  )
}

creer_graphique_probabilites <- function(modele, sortie) {
  grille <- expand.grid(
    score_margin_home = seq(-20, 20, by = 1),
    seconds_remaining = seq(720, 0, by = -5)
  )
  grille$probability_home_win <- stats::predict(
    modele, newdata = grille, type = "response"
  )
  if (any(!is.finite(grille$probability_home_win))) {
    stop("Le modèle a produit des probabilités non finies sur la grille.")
  }
  write.csv(
    grille, file.path("graphs", "probabilites-modele-score-temps.csv"),
    row.names = FALSE, fileEncoding = "UTF-8"
  )
  dessiner_probabilites(grille, sortie)
  grille
}

main <- function() {
  dossier <- file.path("data", "raw")
  saisons <- 2002:2025
  fichiers <- file.path(dossier, sprintf("nba_pbp_%d.rds", saisons))
  absents <- fichiers[!file.exists(fichiers)]
  if (length(absents) > 0L) {
    stop(
      "Données saisonnières absentes. Exécutez Rscript fetch_pbp.R ; ",
      "fichiers absents : ", paste(basename(absents), collapse = ", ")
    )
  }
  etats_par_saison <- vector("list", length(fichiers))
  exclusions_par_saison <- vector("list", length(fichiers))
  qualite_par_saison <- vector("list", length(fichiers))
  for (i in seq_along(fichiers)) {
    message("Préparation de ", basename(fichiers[i]), "…")
    pbp_saison <- readRDS(fichiers[i])
    resultat_saison <- construire_etats(pbp_saison)
    etats_par_saison[[i]] <- resultat_saison$etats
    exclusions_par_saison[[i]] <- resultat_saison$exclusions
    qualite_par_saison[[i]] <- data.frame(
      saison = saisons[i],
      matchs_source = length(unique(pbp_saison$game_id)),
      matchs_utilises = length(unique(resultat_saison$etats$game_id)),
      matchs_exclus = nrow(resultat_saison$exclusions),
      matchs_cote_disponible = length(unique(
        resultat_saison$etats$game_id[
          is.finite(resultat_saison$etats$game_spread)
        ]
      )),
      stringsAsFactors = FALSE
    )
    rm(pbp_saison)
    invisible(gc())
  }
  etats <- do.call(rbind, etats_par_saison)
  exclusions <- do.call(rbind, exclusions_par_saison)
  qualite <- do.call(rbind, qualite_par_saison)
  rm(etats_par_saison)
  rownames(etats) <- NULL

  train <- etats[etats$season_end <= 2022L, , drop = FALSE]
  test <- etats[etats$season_end >= 2023L &
                  etats$season_end <= 2025L, , drop = FALSE]
  if (length(unique(train$game_id)) < 1000L ||
      length(unique(test$game_id)) < 100L) {
    stop("Couverture insuffisante des saisons d'entraînement ou de test.")
  }

  modele_score_temps <- ajuster_modele(formule_score_temps, train)
  prediction_base <- stats::predict(
    modele_score_temps, newdata = test, type = "response"
  )
  resultats <- list(
    evaluer_modele(test, prediction_base, "score_temps")
  )

  train_cote <- train[is.finite(train$game_spread), , drop = FALSE]
  test_cote <- test[is.finite(test$game_spread), , drop = FALSE]
  if (length(unique(train_cote$game_id)) < 1000L ||
      length(unique(test_cote$game_id)) < 100L) {
    stop("Couverture insuffisante des cotes pré-match.")
  }
  modele_cote <- ajuster_modele(formule_avec_cote, train_cote)
  prediction_base_cote <- stats::predict(
    modele_score_temps, newdata = test_cote, type = "response"
  )
  prediction_avec_cote <- stats::predict(
    modele_cote, newdata = test_cote, type = "response"
  )
  resultats[[length(resultats) + 1L]] <- evaluer_modele(
    test_cote, prediction_base_cote, "score_temps_meme_echantillon"
  )
  resultats[[length(resultats) + 1L]] <- evaluer_modele(
    test_cote, prediction_avec_cote, "score_temps_cote"
  )
  resultats <- do.call(rbind, resultats)

  scenarios <- expand.grid(
    score_margin_home = c(-7L, -5L, 5L, 7L),
    seconds_remaining = c(120L, 60L, 30L)
  )
  scenarios$probability_home_win <- stats::predict(
    modele_score_temps, newdata = scenarios, type = "response"
  )

  calibration <- rbind(
    calibration_par_tranche(test_cote, prediction_base_cote,
                            "score_temps_meme_echantillon"),
    calibration_par_tranche(test_cote, prediction_avec_cote,
                            "score_temps_cote")
  )

  dir.create("graphs", showWarnings = FALSE)
  write.csv(etats, file.path("graphs", "etats-quatrieme-quart.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(exclusions, file.path("graphs", "matchs-exclus.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(qualite, file.path("graphs", "couverture-saisons.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultats, file.path("graphs", "evaluation-modeles.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(calibration, file.path("graphs", "calibration.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(scenarios, file.path("graphs", "scenarios-score-temps.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  creer_graphique_probabilites(
    modele_score_temps, file.path("graphs", "probabilites-victoire.png")
  )
  print(resultats)
  message(
    "Analyse terminée : ", length(unique(etats$game_id)),
    " matchs et ", nrow(etats), " états."
  )
}

if (sys.nframe() == 0L) main()
