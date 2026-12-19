source("plateau.R", encoding = "UTF-8")

creer_partie <- function(plafonds = rep(3L, 4), maisons_max = 32L) {
  if (length(plafonds) != 4L || any(!plafonds %in% c(3L, 4L, 5L))) {
    stop("Il faut quatre plafonds de construction parmi 3, 4 et 5.")
  }
  if (length(maisons_max) != 1L || maisons_max < 32L ||
      maisons_max != floor(maisons_max)) stop("Stock de maisons invalide.")
  e <- new.env(parent = emptyenv())
  e$argent <- rep(1500, 4)
  e$actif <- rep(TRUE, 4)
  e$position <- rep(0L, 4)
  e$prison <- rep(0L, 4)
  e$sortie <- vector("list", 4)
  e$proprietaire <- integer(40)
  e$hypotheque <- rep(FALSE, 40)
  e$niveau <- integer(40)
  e$maisons <- maisons_max
  e$maisons_max <- maisons_max
  e$hotels <- 12L
  e$plafonds <- plafonds
  e$chance <- sample.int(16)
  e$caisse <- sample.int(16)
  e$penuries <- 0L
  e$achats <- 0L
  e$echanges <- 0L
  e
}

echanger <- function(e, joueur) {
  if (!e$actif[joueur]) return(invisible(NULL))
  for (autre in setdiff(which(e$actif), joueur)) {
    for (g1 in seq_len(8)) {
      c1 <- cases_groupe(g1) + 1L
      manquant1 <- c1[e$proprietaire[c1] != joueur]
      if (length(manquant1) != 1L || e$proprietaire[manquant1] != autre ||
          any(e$hypotheque[c1]) || any(e$niveau[c1] != 0L)) next
      for (g2 in setdiff(seq_len(8), g1)) {
        c2 <- cases_groupe(g2) + 1L
        manquant2 <- c2[e$proprietaire[c2] != autre]
        if (length(manquant2) != 1L || e$proprietaire[manquant2] != joueur ||
            any(e$hypotheque[c2]) || any(e$niveau[c2] != 0L)) next
        e$proprietaire[manquant1] <- joueur
        e$proprietaire[manquant2] <- autre
        e$echanges <- e$echanges + 1L
        return(invisible(NULL))
      }
    }
  }
  invisible(NULL)
}

cases_groupe <- function(g) plateau$case[plateau$groupe == g]
ligne_case <- function(pos) match(pos, plateau$case)
groupe_complet <- function(e, joueur, g) {
  cases <- cases_groupe(g)
  all(e$proprietaire[cases + 1L] == joueur)
}

valeur_case <- function(pos) {
  i <- ligne_case(pos)
  if (!is.na(i)) return(plateau$prix[i])
  if (pos %in% c(5, 15, 25, 35)) return(200)
  if (pos %in% c(12, 28)) return(150)
  stop("Case non achetable : ", pos)
}

loyer_case <- function(e, pos, des, special = "") {
  index <- pos + 1L
  if (e$hypotheque[index]) return(0)
  proprietaire <- e$proprietaire[index]
  if (!proprietaire) stop("Le loyer exige un propriétaire.")
  i <- ligne_case(pos)
  if (!is.na(i)) {
    niveau <- e$niveau[index]
    montant <- plateau[i, paste0("l", niveau)][[1]]
    if (niveau == 0L && groupe_complet(e, proprietaire, plateau$groupe[i])) {
      montant <- 2 * montant
    }
    return(montant)
  }
  if (pos %in% c(5, 15, 25, 35)) {
    nombre <- sum(e$proprietaire[c(5, 15, 25, 35) + 1L] == proprietaire)
    return(25 * 2^(nombre - 1L) * if (special == "gare") 2 else 1)
  }
  if (pos %in% c(12, 28)) {
    nombre <- sum(e$proprietaire[c(12, 28) + 1L] == proprietaire)
    return(des * if (special == "service" || nombre == 2) 10 else 4)
  }
  stop("Loyer inconnu.")
}

encherir <- function(e, pos, depart) {
  acheteurs <- which(e$actif)
  if (!length(acheteurs)) return(invisible(NULL))
  offres <- pmax(0, pmin(valeur_case(pos), floor(e$argent[acheteurs] - 200)))
  max_offre <- max(offres)
  if (max_offre < 1) return(invisible(NULL))
  ex_aequo <- acheteurs[offres == max_offre]
  ordre <- (seq_len(4) + depart - 2L) %% 4L + 1L
  gagnant <- ordre[ordre %in% ex_aequo][1]
  autres <- offres[acheteurs != gagnant]
  prix <- min(max_offre, if (length(autres)) max(autres) + 1 else 1)
  e$argent[gagnant] <- e$argent[gagnant] - prix
  e$proprietaire[pos + 1L] <- gagnant
  e$hypotheque[pos + 1L] <- FALSE
  invisible(NULL)
}

liquider <- function(e, joueur, dette) {
  for (g in seq_len(8)) {
    cases <- cases_groupe(g)
    niveaux <- e$niveau[cases + 1L]
    if (!all(e$proprietaire[cases + 1L] == joueur) || !any(niveaux > 0)) next
    cout <- plateau$construction[match(cases[1], plateau$case)]
    e$argent[joueur] <- e$argent[joueur] + sum(niveaux) * cout / 2
    e$maisons <- e$maisons + sum(niveaux[niveaux < 5])
    e$hotels <- e$hotels + sum(niveaux == 5)
    e$niveau[cases + 1L] <- 0L
    if (e$argent[joueur] >= dette) return(invisible(NULL))
  }
  possessions <- which(e$proprietaire == joueur & !e$hypotheque) - 1L
  for (pos in possessions) {
    e$hypotheque[pos + 1L] <- TRUE
    e$argent[joueur] <- e$argent[joueur] + valeur_case(pos) / 2
    if (e$argent[joueur] >= dette) break
  }
  invisible(NULL)
}

regler <- function(e, joueur, montant, beneficiaire = 0L) {
  if (montant <= 0 || !e$actif[joueur]) return(invisible(NULL))
  if (e$argent[joueur] < montant) liquider(e, joueur, montant)
  if (e$argent[joueur] >= montant) {
    e$argent[joueur] <- e$argent[joueur] - montant
    if (beneficiaire > 0L) e$argent[beneficiaire] <- e$argent[beneficiaire] + montant
    return(invisible(NULL))
  }
  possessions <- which(e$proprietaire == joueur) - 1L
  e$actif[joueur] <- FALSE
  if (beneficiaire > 0L && e$actif[beneficiaire]) {
    e$argent[beneficiaire] <- e$argent[beneficiaire] + e$argent[joueur]
    e$proprietaire[possessions + 1L] <- beneficiaire
    interets <- sum(vapply(possessions[e$hypotheque[possessions + 1L]],
                           function(pos) ceiling(valeur_case(pos) * 0.05), numeric(1)))
    e$argent[joueur] <- 0
    if (interets > 0) regler(e, beneficiaire, interets)
  } else {
    e$argent[joueur] <- 0
    e$proprietaire[possessions + 1L] <- 0L
    e$hypotheque[possessions + 1L] <- FALSE
    for (pos in possessions) encherir(e, pos, joueur)
  }
  for (paquet in e$sortie[[joueur]]) {
    e[[paquet]] <- c(e[[paquet]], 9L)
  }
  e$sortie[joueur] <- list(NULL)
  invisible(NULL)
}

construire <- function(e, joueur) {
  if (!e$actif[joueur]) return(invisible(NULL))
  for (pos in which(e$proprietaire == joueur & e$hypotheque) - 1L) {
    prix <- valeur_case(pos)
    cout <- prix / 2 + ceiling(prix / 20)
    if (e$argent[joueur] - cout >= 200) {
      e$argent[joueur] <- e$argent[joueur] - cout
      e$hypotheque[pos + 1L] <- FALSE
    }
  }
  for (g in seq_len(8)) {
    cases <- cases_groupe(g)
    indices <- cases + 1L
    if (!groupe_complet(e, joueur, g) || any(e$hypotheque[indices])) next
    cout <- plateau$construction[match(cases[1], plateau$case)]
    repeat {
      niveaux <- e$niveau[indices]
      min_niveau <- min(niveaux)
      if (min_niveau >= e$plafonds[joueur] ||
          e$argent[joueur] - cout < 200) break
      cible <- indices[which.min(niveaux)]
      if (min_niveau < 4L && e$maisons == 0L) {
        e$penuries <- e$penuries + 1L
        break
      }
      if (min_niveau == 4L && e$hotels == 0L) break
      e$argent[joueur] <- e$argent[joueur] - cout
      e$niveau[cible] <- e$niveau[cible] + 1L
      if (min_niveau < 4L) e$maisons <- e$maisons - 1L else {
        e$maisons <- e$maisons + 4L
        e$hotels <- e$hotels - 1L
      }
      e$achats <- e$achats + 1L
    }
  }
  invisible(NULL)
}

avancer_vers <- function(e, joueur, destination) {
  if (destination <= e$position[joueur]) e$argent[joueur] <- e$argent[joueur] + 200
  e$position[joueur] <- destination
}

prison <- function(e, joueur) {
  e$position[joueur] <- 10L
  e$prison[joueur] <- 1L
}

resoudre_case <- function(e, joueur, des, special = "") {
  if (!e$actif[joueur]) return(invisible(NULL))
  pos <- e$position[joueur]
  if (pos == 30L) {
    prison(e, joueur)
    return(invisible(NULL))
  }
  if (pos %in% c(4L, 38L)) {
    regler(e, joueur, if (pos == 4L) 200 else 100)
    return(invisible(NULL))
  }
  if (pos %in% c(2L, 17L, 33L, 7L, 22L, 36L)) {
    paquet <- if (pos %in% c(7L, 22L, 36L)) "chance" else "caisse"
    carte <- e[[paquet]][1L]
    e[[paquet]] <- e[[paquet]][-1L]
    if (carte == 9L) {
      e$sortie[[joueur]] <- c(e$sortie[[joueur]], paquet)
      return(invisible(NULL))
    }
    e[[paquet]] <- c(e[[paquet]], carte)
    if (paquet == "chance") {
      if (carte %in% c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 14L)) {
        dest <- switch(as.character(carte),
                       "1" = 39L, "2" = 0L, "3" = 24L, "4" = 11L,
                       "5" = NA_integer_, "6" = NA_integer_, "7" = NA_integer_, "14" = 5L)
        if (carte %in% c(5L, 6L)) {
          options <- c(5L, 15L, 25L, 35L)
          dest <- options[which.min((options - pos - 1L) %% 40L)]
        }
        if (carte == 7L) {
          options <- c(12L, 28L)
          dest <- options[which.min((options - pos - 1L) %% 40L)]
        }
        avancer_vers(e, joueur, dest)
        des2 <- if (carte == 7L) sum(sample.int(6L, 2L, replace = TRUE)) else des
        resoudre_case(e, joueur, des2,
                      if (carte %in% c(5L, 6L)) "gare" else if (carte == 7L) "service" else "")
      } else if (carte == 8L) e$argent[joueur] <- e$argent[joueur] + 50
      else if (carte == 10L) {
        e$position[joueur] <- (pos - 3L) %% 40L
        resoudre_case(e, joueur, des)
      } else if (carte == 11L) prison(e, joueur)
      else if (carte == 12L) {
        niveaux <- e$niveau[e$proprietaire == joueur]
        regler(e, joueur, 25 * sum(niveaux[niveaux < 5]) + 100 * sum(niveaux == 5))
      } else if (carte == 13L) regler(e, joueur, 15)
      else if (carte == 15L) {
        for (adversaire in setdiff(which(e$actif), joueur)) {
          if (e$actif[joueur]) regler(e, joueur, 50, adversaire)
        }
      } else if (carte == 16L) e$argent[joueur] <- e$argent[joueur] + 150
    } else {
      if (carte == 1L) avancer_vers(e, joueur, 0L)
      else if (carte == 2L) prison(e, joueur)
      else if (carte %in% c(3L, 4L, 5L, 6L, 7L, 8L, 10L, 11L, 12L, 13L)) {
        montants <- c(200, 50, 100, 100, 100, 20, 10, 25, -50, -100)
        montant <- montants[match(carte, c(3L:8L, 10L:13L))]
        if (montant >= 0) e$argent[joueur] <- e$argent[joueur] + montant
        else regler(e, joueur, -montant)
      } else if (carte == 14L) regler(e, joueur, 50)
      else if (carte == 15L) {
        niveaux <- e$niveau[e$proprietaire == joueur]
        regler(e, joueur, 40 * sum(niveaux[niveaux < 5]) + 115 * sum(niveaux == 5))
      } else if (carte == 16L) {
        for (adversaire in setdiff(which(e$actif), joueur)) {
          if (e$actif[joueur] && e$actif[adversaire]) regler(e, adversaire, 10, joueur)
        }
      }
    }
    return(invisible(NULL))
  }
  if (pos %in% c(0L, 10L, 20L)) return(invisible(NULL))
  proprietaire <- e$proprietaire[pos + 1L]
  if (proprietaire == 0L) {
    prix <- valeur_case(pos)
    if (e$argent[joueur] - prix >= 200) {
      e$argent[joueur] <- e$argent[joueur] - prix
      e$proprietaire[pos + 1L] <- joueur
    } else encherir(e, pos, joueur)
  } else if (proprietaire != joueur) {
    regler(e, joueur, loyer_case(e, pos, des, special), proprietaire)
  }
  invisible(NULL)
}

tour <- function(e, joueur) {
  if (!e$actif[joueur]) return(invisible(NULL))
  construire(e, joueur)
  if (e$prison[joueur] > 0L) {
    if (length(e$sortie[[joueur]]) > 0L) {
      paquet <- e$sortie[[joueur]][1]
      e[[paquet]] <- c(e[[paquet]], 9L)
      e$sortie[[joueur]] <- e$sortie[[joueur]][-1]
      e$prison[joueur] <- 0L
    } else {
      des <- sample.int(6L, 2L, replace = TRUE)
      if (des[1] == des[2] || e$prison[joueur] == 3L) {
        if (des[1] != des[2]) regler(e, joueur, 50)
        if (!e$actif[joueur]) return(invisible(NULL))
        e$prison[joueur] <- 0L
        destination <- (10L + sum(des)) %% 40L
        e$position[joueur] <- destination
        resoudre_case(e, joueur, sum(des))
      } else e$prison[joueur] <- e$prison[joueur] + 1L
      return(invisible(NULL))
    }
  }
  doubles <- 0L
  repeat {
    des <- sample.int(6L, 2L, replace = TRUE)
    double <- des[1] == des[2]
    if (double) doubles <- doubles + 1L else doubles <- 0L
    if (doubles == 3L) {
      prison(e, joueur)
      break
    }
    ancienne <- e$position[joueur]
    e$position[joueur] <- (ancienne + sum(des)) %% 40L
    if (ancienne + sum(des) >= 40) e$argent[joueur] <- e$argent[joueur] + 200
    resoudre_case(e, joueur, sum(des))
    if (!double || !e$actif[joueur] || e$prison[joueur] > 0L) break
  }
  invisible(NULL)
}

verifier_partie <- function(e) {
  niveaux <- e$niveau
  if (e$maisons + sum(niveaux[niveaux < 5]) != e$maisons_max ||
      e$hotels + sum(niveaux == 5) != 12L || e$maisons < 0 || e$hotels < 0 ||
      any(e$argent < 0) || any(e$proprietaire < 0 | e$proprietaire > 4) ||
      any(e$proprietaire != 0 & !e$actif[pmax(1, e$proprietaire)]) ||
      any(e$hypotheque & e$proprietaire == 0)) stop("État de partie incohérent.")
  for (g in seq_len(8)) {
    indices <- cases_groupe(g) + 1L
    if (any(niveaux[indices] > 0)) {
      if (length(unique(e$proprietaire[indices])) != 1L ||
          any(e$hypotheque[indices]) || diff(range(niveaux[indices])) > 1L) {
        stop("Construction non valide.")
      }
    }
  }
  invisible(TRUE)
}

jouer <- function(plafond, maisons_max = 32L, max_tours = 500L,
                  verifier = FALSE, siege = 1L, echanges = FALSE) {
  plafonds <- rep(3L, 4)
  plafonds[siege] <- plafond
  e <- creer_partie(plafonds, maisons_max)
  for (round in seq_len(max_tours)) {
    for (joueur in seq_len(4)) {
      if (e$actif[joueur]) tour(e, joueur)
      if (echanges && e$actif[joueur]) echanger(e, joueur)
      if (verifier) verifier_partie(e)
      if (sum(e$actif) <= 1L) break
    }
    if (sum(e$actif) <= 1L) break
  }
  gagnant <- if (sum(e$actif) == 1L) which(e$actif) else NA_integer_
  data.frame(plafond = plafond, stock = maisons_max, siege = siege,
             tours = round, gagnant = gagnant, gagne = !is.na(gagnant) && gagnant == siege,
             termine = !is.na(gagnant), penuries = e$penuries,
             constructions = e$achats, echanges = e$echanges)
}
