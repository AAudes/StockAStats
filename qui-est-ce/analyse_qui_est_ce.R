library(ggplot2)

couleurs_cheveux <- c("blond", "roux", "noir", "marron", "blanc")
attributs_binaires <- c(
  "femme", "yeux_bleus", "moustache", "barbe", "chapeau", "lunettes",
  "chauve", "gros_nez", "grosses_levres", "joues_roses"
)
noms_methodes <- c(
  "Methode 0 : un nom a la fois",
  "Methode 1 : attribut aleatoire",
  "Methode 2 : meilleur attribut",
  "Methode 3 : attributs combines"
)
noms_attributs <- c(
  cheveux_blond = "cheveux blonds",
  cheveux_roux = "cheveux roux",
  cheveux_noir = "cheveux noirs",
  cheveux_marron = "cheveux marron",
  cheveux_blanc = "cheveux blancs",
  femme = "femme",
  yeux_bleus = "yeux bleus",
  moustache = "moustache",
  barbe = "barbe",
  chapeau = "chapeau",
  lunettes = "lunettes",
  chauve = "calvitie",
  gros_nez = "gros nez",
  grosses_levres = "grosses lèvres",
  joues_roses = "joues roses"
)

lire_personnages <- function(path = file.path("data", "personnages.csv")) {
  donnees <- read.csv(
    path, sep = ";", stringsAsFactors = FALSE,
    fileEncoding = "UTF-8", check.names = FALSE
  )
  colonnes <- c("personnage", "cheveux", attributs_binaires)
  if (!all(colonnes %in% names(donnees))) {
    stop("Le fichier doit contenir les colonnes attendues pour les personnages.")
  }
  if (nrow(donnees) != 24L || anyNA(donnees[colonnes]) ||
      anyDuplicated(donnees$personnage) ||
      !all(donnees$cheveux %in% couleurs_cheveux)) {
    stop("Le tableau doit décrire les 24 personnages sans valeur manquante.")
  }
  for (attribut in attributs_binaires) {
    if (!all(donnees[[attribut]] %in% c("oui", "non"))) {
      stop("Valeur invalide pour l'attribut : ", attribut)
    }
  }
  donnees
}

construire_questions <- function(personnages) {
  questions <- as.data.frame(
    lapply(couleurs_cheveux, function(couleur) {
      as.integer(personnages$cheveux == couleur)
    }),
    check.names = FALSE
  )
  names(questions) <- paste0("cheveux_", couleurs_cheveux)
  for (attribut in attributs_binaires) {
    questions[[attribut]] <- as.integer(personnages[[attribut]] == "oui")
  }
  rownames(questions) <- personnages$personnage
  if (any(colSums(questions) > 5L) || anyDuplicated(questions)) {
    stop("Les questions doivent avoir au plus cinq oui et distinguer les personnages.")
  }
  questions
}

simuler_partie <- function(cible, questions, methode) {
  if (length(cible) != 1L || is.na(cible) ||
      cible < 1L || cible > nrow(questions)) {
    stop("Le personnage cible est invalide.")
  }
  if (!methode %in% c("aleatoire", "equilibree")) {
    stop("Méthode inconnue : ", methode)
  }

  candidats <- seq_len(nrow(questions))
  restantes <- seq_len(ncol(questions))
  tours <- 0L

  while (length(candidats) > 1L) {
    if (!length(restantes)) {
      stop("Les attributs ne permettent pas d'identifier le personnage.")
    }
    if (methode == "aleatoire") {
      question <- sample(restantes, 1L)
    } else {
      effectifs_oui <- colSums(questions[candidats, restantes, drop = FALSE])
      informatives <- effectifs_oui > 0L & effectifs_oui < length(candidats)
      if (!any(informatives)) {
        stop("Aucune question simple ne distingue les personnages restants.")
      }
      ecarts <- abs(effectifs_oui[informatives] / length(candidats) - 0.5)
      options <- restantes[informatives][ecarts == min(ecarts)]
      question <- sample(options, 1L)
    }
    restantes <- restantes[restantes != question]
    valeurs <- questions[candidats, question]
    if (length(unique(valeurs)) < 2L) next

    tours <- tours + 1L
    candidats <- candidats[valeurs == questions[cible, question]]
  }
  tours
}

compter_bits <- function(x, largeur) {
  vapply(
    x,
    function(valeur) sum(as.integer(intToBits(valeur)[seq_len(largeur)])),
    integer(1)
  )
}

preparer_questions_combinees <- function(questions) {
  nombre_questions <- ncol(questions)
  masques_questions <- seq_len(2^nombre_questions - 1L)
  puissances <- bitwShiftL(1L, 0:(nombre_questions - 1L))
  names(puissances) <- colnames(questions)
  masques_personnages <- as.integer(as.matrix(questions) %*% puissances)
  reponses <- outer(
    masques_questions, masques_personnages,
    function(q, p) bitwAnd(as.integer(q), as.integer(p)) != 0L
  )
  list(
    masques_questions = masques_questions,
    puissances = puissances,
    reponses = reponses
  )
}

choisir_question_combinee <- function(candidats, combinees) {
  comptes_oui <- rowSums(combinees$reponses[, candidats, drop = FALSE])
  valides <- which(comptes_oui > 0L & comptes_oui < length(candidats))
  if (!length(valides)) {
    stop("Aucune question combinée ne distingue les personnages restants.")
  }
  ecarts <- abs(comptes_oui[valides] - length(candidats) / 2)
  options <- valides[ecarts == min(ecarts)]
  complexite <- compter_bits(
    combinees$masques_questions[options], length(combinees$puissances)
  )
  options <- options[complexite == min(complexite)]
  min(options)
}

phrase_question_combinee <- function(indice, combinees) {
  masque <- combinees$masques_questions[indice]
  attributs <- which(bitwAnd(masque, combinees$puissances) != 0L)
  paste(noms_attributs[names(combinees$puissances)[attributs]], collapse = " OU ")
}

simuler_methode_combinee <- function(
  questions, combinees = preparer_questions_combinees(questions)
) {
  vapply(seq_len(nrow(questions)), function(cible) {
    candidats <- seq_len(nrow(questions))
    tours <- 0L
    while (length(candidats) > 1L) {
      question <- choisir_question_combinee(candidats, combinees)
      oui <- combinees$reponses[question, candidats]
      candidats <- candidats[oui == combinees$reponses[question, cible]]
      tours <- tours + 1L
    }
    tours
  }, integer(1))
}

tableau_questions_simples <- function(questions) {
  oui <- colSums(questions)
  resultat <- data.frame(
    question = unname(noms_attributs[colnames(questions)]),
    oui = as.integer(oui),
    non = nrow(questions) - as.integer(oui),
    ecart_a_moitie = abs(as.integer(oui) - nrow(questions) / 2),
    stringsAsFactors = FALSE
  )
  resultat[order(resultat$ecart_a_moitie, resultat$question), ]
}

construire_arbre_decision <- function(
  questions, profondeur = 3L,
  combinees = preparer_questions_combinees(questions)
) {
  if (length(profondeur) != 1L || is.na(profondeur) ||
      profondeur < 1L || profondeur != floor(profondeur)) {
    stop("La profondeur de l'arbre doit être un entier positif.")
  }
  noeuds <- list()
  branches <- list()

  parcourir <- function(candidats, niveau, chemin, debut) {
    largeur <- 2^(profondeur - niveau)
    x <- debut + (largeur - 1) / 2
    y <- profondeur - niveau
    noms_candidats <- rownames(questions)
    if (niveau == profondeur || length(candidats) == 1L) {
      label <- paste0(
        "Après ", niveau, " question", if (niveau > 1L) "s" else "",
        "\n", length(candidats), " candidat",
        if (length(candidats) > 1L) "s" else ""
      )
      noeuds[[length(noeuds) + 1L]] <<- data.frame(
        id = chemin, niveau = niveau, x = x, y = y, type = "reste",
        label = label, pool = length(candidats),
        personnages = paste(noms_candidats[candidats], collapse = ", "),
        stringsAsFactors = FALSE
      )
      return(invisible(NULL))
    }

    indice_question <- choisir_question_combinee(candidats, combinees)
    reponses <- combinees$reponses[indice_question, candidats]
    oui <- candidats[reponses]
    non <- candidats[!reponses]
    texte_question <- phrase_question_combinee(indice_question, combinees)
    noeuds[[length(noeuds) + 1L]] <<- data.frame(
      id = chemin, niveau = niveau, x = x, y = y, type = "question",
      label = paste0(
        "Q", niveau + 1L, "\n", texte_question, "\n",
        length(candidats), " candidats"
      ),
      pool = length(candidats),
      personnages = paste(noms_candidats[candidats], collapse = ", "),
      stringsAsFactors = FALSE
    )

    demi_largeur <- largeur / 2
    enfants <- list(
      list(noms = "oui", candidats = oui, debut = debut),
      list(noms = "non", candidats = non, debut = debut + demi_largeur)
    )
    for (enfant in enfants) {
      chemin_enfant <- paste(chemin, enfant$noms, sep = "-")
      x_enfant <- enfant$debut + (demi_largeur - 1) / 2
      branches[[length(branches) + 1L]] <<- data.frame(
        de = chemin,
        branche = enfant$noms,
        candidats = length(enfant$candidats),
        x = x, y = y, xend = x_enfant, yend = y - 1,
        label = paste0(
          if (enfant$noms == "oui") "Oui" else "Non",
          " : ", length(enfant$candidats)
        ),
        stringsAsFactors = FALSE
      )
      parcourir(
        enfant$candidats, niveau + 1L, chemin_enfant, enfant$debut
      )
    }
    invisible(NULL)
  }

  parcourir(seq_len(nrow(questions)), 0L, "racine", 1)
  list(
    noeuds = do.call(rbind, noeuds),
    branches = do.call(rbind, branches),
    profondeur = profondeur
  )
}

graphe_arbre_decision <- function(arbre) {
  etiquettes_branches <- arbre$branches
  etiquettes_branches$x_texte <- (etiquettes_branches$x + etiquettes_branches$xend) / 2
  etiquettes_branches$y_texte <- (etiquettes_branches$y + etiquettes_branches$yend) / 2
  ggplot() +
    geom_segment(
      data = arbre$branches,
      aes(x = x, y = y, xend = xend, yend = yend),
      colour = "#9AA9A5", linewidth = 0.55
    ) +
    geom_text(
      data = etiquettes_branches,
      aes(x = x_texte, y = y_texte, label = label),
      colour = "#526D66", size = 2.7, vjust = -0.5
    ) +
    geom_label(
      data = arbre$noeuds,
      aes(x = x, y = y, label = label, fill = type),
      colour = "#193C36", size = 2.8, lineheight = 0.95,
      linewidth = 0.25, label.padding = grid::unit(0.16, "lines")
    ) +
    scale_fill_manual(values = c(question = "#E5F0E9", reste = "#FFF2D8")) +
    coord_cartesian(
      xlim = c(0.45, 2^arbre$profondeur + 0.55),
      ylim = c(-0.55, arbre$profondeur + 0.55),
      clip = "off"
    ) +
    labs(
      title = "L'arbre des trois premières questions",
      subtitle = "Chaque branche indique combien de personnages restent possibles",
      caption = "Question choisie par partage le plus équilibré ; les égalités suivent un ordre fixe."
    ) +
    theme_void(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 18, colour = "#193C36"),
      plot.subtitle = element_text(colour = "#526D66"),
      plot.caption = element_text(size = 9, colour = "#60766F", hjust = 0),
      plot.margin = margin(12, 12, 12, 12),
      legend.position = "none"
    )
}

distribution_questions <- function(tours, methode) {
  comptes <- table(tours)
  data.frame(
    methode = methode,
    questions = as.integer(names(comptes)),
    parties = as.integer(comptes),
    proportion = as.integer(comptes) / length(tours),
    stringsAsFactors = FALSE
  )
}

resumer_methodes <- function(distributions) {
  do.call(rbind, lapply(split(distributions, distributions$methode), function(x) {
    data.frame(
      methode = x$methode[1],
      parties = sum(x$parties),
      moyenne_questions = sum(x$questions * x$proportion),
      minimum = min(x$questions[x$parties > 0]),
      maximum = max(x$questions[x$parties > 0]),
      stringsAsFactors = FALSE
    )
  }))
}

comparer_distributions <- function(distribution_a, distribution_b, adversaire) {
  probabilites <- outer(
    distribution_a$proportion, distribution_b$proportion, `*`
  )
  difference <- outer(
    distribution_a$questions, distribution_b$questions, `-`
  )
  victoire <- sum(probabilites[difference < 0])
  defaite <- sum(probabilites[difference > 0])
  nul <- sum(probabilites[difference == 0])
  data.frame(
    adversaire = adversaire,
    victoire = victoire,
    nul = nul,
    defaite = defaite,
    stringsAsFactors = FALSE
  )
}

graphe_distribution <- function(distributions) {
  distributions$methode <- factor(distributions$methode, levels = noms_methodes)
  ggplot(distributions, aes(x = factor(questions), y = proportion)) +
    geom_col(fill = "#397F72", width = 0.72) +
    facet_wrap(~methode, ncol = 2, scales = "free_x") +
    scale_y_continuous(
      labels = function(x) paste0(round(100 * x), " %"),
      expand = expansion(mult = c(0, 0.08))
    ) +
    labs(
      title = "Combien de questions pour trouver le personnage ?",
      subtitle = "Méthodes 1 et 2 : simulations ; méthode 3 : parcours des 24 personnages",
      x = "Nombre de questions",
      y = "Part des parties"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 18, colour = "#193C36"),
      plot.subtitle = element_text(colour = "#526D66"),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", colour = "#193C36")
    )
}

graphe_matchs <- function(matchs) {
  donnees <- rbind(
    data.frame(adversaire = matchs$adversaire, resultat = "Moins de questions",
               proportion = matchs$victoire),
    data.frame(adversaire = matchs$adversaire, resultat = "Même nombre",
               proportion = matchs$nul),
    data.frame(adversaire = matchs$adversaire, resultat = "Plus de questions",
               proportion = matchs$defaite)
  )
  donnees$adversaire <- factor(donnees$adversaire, levels = unique(matchs$adversaire))
  donnees$resultat <- factor(
    donnees$resultat,
    levels = c("Moins de questions", "Même nombre", "Plus de questions")
  )
  ggplot(donnees, aes(x = adversaire, y = proportion, fill = resultat)) +
    geom_col(width = 0.68) +
    scale_y_continuous(
      labels = function(x) paste0(round(100 * x), " %"),
      limits = c(0, 1), expand = c(0, 0)
    ) +
    scale_fill_manual(values = c(
      "Moins de questions" = "#25865B",
      "Même nombre" = "#AAB4BA",
      "Plus de questions" = "#C94C36"
    )) +
    labs(
      title = "Combien de questions en moins avec la méthode 3 ?",
      subtitle = "Deux personnages tirés indépendamment ; moins de questions est un avantage théorique",
      x = "Méthode comparée",
      y = "Part des comparaisons",
      fill = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 18, colour = "#193C36"),
      plot.subtitle = element_text(colour = "#526D66"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

analyser <- function(n = 10000L, graine = 20261206L) {
  if (length(n) != 1L || is.na(n) || !is.finite(n) ||
      n < 1 || n > .Machine$integer.max || n != floor(n)) {
    stop("Le nombre de simulations doit être un entier positif.")
  }
  if (length(graine) != 1L || is.na(graine) || !is.finite(graine) ||
      graine < 0 || graine > .Machine$integer.max || graine != floor(graine)) {
    stop("La graine doit être un entier positif valide.")
  }

  personnages <- lire_personnages()
  questions <- construire_questions(personnages)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(as.integer(graine))
  cibles <- sample(seq_len(nrow(questions)), as.integer(n), replace = TRUE)
  tours_aleatoires <- vapply(
    cibles, simuler_partie, integer(1), questions = questions, methode = "aleatoire"
  )
  tours_equilibres <- vapply(
    cibles, simuler_partie, integer(1), questions = questions, methode = "equilibree"
  )
  questions_combinees <- preparer_questions_combinees(questions)
  tours_combines <- simuler_methode_combinee(questions, questions_combinees)
  questions_simples <- tableau_questions_simples(questions)
  arbre <- construire_arbre_decision(questions, combinees = questions_combinees)
  tours_sequentiels <- seq_len(nrow(questions))

  distributions <- do.call(rbind, list(
    distribution_questions(tours_sequentiels, noms_methodes[1]),
    distribution_questions(tours_aleatoires, noms_methodes[2]),
    distribution_questions(tours_equilibres, noms_methodes[3]),
    distribution_questions(tours_combines, noms_methodes[4])
  ))
  resumer <- resumer_methodes(distributions)
  distribution_combinee <- distributions[distributions$methode == noms_methodes[4], ]
  matchs <- rbind(
    comparer_distributions(
      distribution_combinee,
      distributions[distributions$methode == noms_methodes[2], ],
      noms_methodes[2]
    ),
    comparer_distributions(
      distribution_combinee,
      distributions[distributions$methode == noms_methodes[3], ],
      noms_methodes[3]
    )
  )
  list(
    personnages = personnages,
    questions = questions,
    questions_simples = questions_simples,
    arbre = arbre,
    distributions = distributions,
    indicateurs = resumer,
    matchs = matchs
  )
}

main <- function(n = 10000L, graine = 20261206L) {
  resultat <- analyser(n, graine)
  dir.create("graphs", showWarnings = FALSE)
  write.csv(resultat$distributions, file.path("graphs", "distribution-questions.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultat$indicateurs, file.path("graphs", "indicateurs.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultat$matchs, file.path("graphs", "matchs.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultat$questions_simples, file.path("graphs", "questions-simples.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(resultat$arbre$noeuds, file.path("graphs", "arbre-premieres-questions.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  ggsave(file.path("graphs", "distribution-questions.png"),
         graphe_distribution(resultat$distributions),
         width = 10, height = 7, dpi = 180, bg = "white")
  ggsave(file.path("graphs", "resultats-matchs.png"),
         graphe_matchs(resultat$matchs),
         width = 8, height = 5, dpi = 180, bg = "white")
  ggsave(file.path("graphs", "arbre-premieres-questions.png"),
         graphe_arbre_decision(resultat$arbre),
         width = 12, height = 8, dpi = 180, bg = "white")
  print(resultat$indicateurs)
  print(resultat$matchs)
  invisible(resultat)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 2L) {
    stop("Usage : Rscript analyse_qui_est_ce.R [nombre_de_simulations] [graine]")
  }
  n <- if (length(args) >= 1L) suppressWarnings(as.numeric(args[1])) else 10000L
  graine <- if (length(args) >= 2L) suppressWarnings(as.numeric(args[2])) else 20261206L
  main(n, graine)
}
