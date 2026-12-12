library(sf)

polygone_regulier <- function(n, centre, rayon, angle) {
  angles <- angle + 2 * pi * seq.int(0, n - 1) / n
  points <- cbind(centre[1] + rayon * cos(angles),
                  centre[2] + rayon * sin(angles))
  st_sfc(st_polygon(list(rbind(points, points[1, ]))))
}

rectangle <- function(centre, echelle, angle, rapport) {
  sommets <- rbind(c(-1, -1), c(1, -1), c(1, 1), c(-1, 1))
  sommets[, 1] <- sommets[, 1] * echelle * sqrt(rapport) / 2
  sommets[, 2] <- sommets[, 2] * echelle / sqrt(rapport) / 2
  rotation <- matrix(c(cos(angle), sin(angle), -sin(angle), cos(angle)), 2, 2)
  sommets <- t(rotation %*% t(sommets))
  sommets <- sweep(sommets, 2, centre, "+")
  st_sfc(st_polygon(list(rbind(sommets, sommets[1, ]))))
}

score_iou <- function(pays, forme) {
  intersection <- suppressWarnings(st_intersection(pays, forme))
  aire_commune <- sum(as.numeric(st_area(intersection)))
  aire_totale <- sum(as.numeric(st_area(pays))) +
    sum(as.numeric(st_area(forme))) - aire_commune
  if (!is.finite(aire_totale) || aire_totale <= 0) stop("Aire invalide.")
  aire_commune / aire_totale
}

ajuster_forme <- function(pays, type, angles = 6L, maxit = 500L) {
  if (length(pays) != 1L || !is.na(st_crs(pays))) {
    stop("Une geometrie plane normalisee sans projection est attendue.")
  }
  n <- switch(type, triangle = 3L, carre = 4L, pentagone = 5L,
              hexagone = 6L, heptagone = 7L, octogone = 8L,
              cercle = 128L, rectangle = 4L,
              stop("Forme inconnue : ", type))
  aire <- as.numeric(st_area(pays))
  if (!is.finite(aire) || aire <= 0) stop("Aire du pays invalide.")
  centre <- st_coordinates(st_centroid(pays))[1, ]
  aire_unitaire <- if (type == "rectangle") 1 else n * sin(2 * pi / n) / 2
  echelle <- sqrt(aire / aire_unitaire)
  periode <- if (type == "rectangle") pi else 2 * pi / n
  orientations <- if (type == "cercle") 0 else
    seq(0, periode, length.out = angles + 1L)[seq_len(angles)]
  rapports <- if (type == "rectangle") c(0.5, 1, 2, 4) else 1
  creer <- function(parametres) {
    taille <- exp(parametres[3])
    angle <- if (type == "cercle") 0 else parametres[4]
    if (type == "rectangle") {
      rectangle(parametres[1:2], taille, angle, exp(parametres[5]))
    } else {
      polygone_regulier(n, parametres[1:2], taille, angle)
    }
  }
  objectif <- function(parametres) {
    if (any(!is.finite(parametres)) || abs(parametres[3]) > 15 ||
        (type == "rectangle" && abs(parametres[5]) > 10)) return(2)
    1 - score_iou(pays, creer(parametres))
  }
  meilleur <- NULL
  for (angle in orientations) {
    for (rapport in rapports) {
      debut <- c(centre, log(echelle))
      if (type != "cercle") debut <- c(debut, angle)
      if (type == "rectangle") debut <- c(debut, log(rapport))
      resultat <- optim(debut, objectif, method = "Nelder-Mead",
                        control = list(maxit = maxit, reltol = 1e-8))
      if (is.null(meilleur) || resultat$value < meilleur$value) meilleur <- resultat
    }
  }
  list(score = 1 - meilleur$value, forme = creer(meilleur$par),
       parametres = meilleur$par, convergence = meilleur$convergence)
}

normaliser_pays <- function(pays) {
  if (nrow(pays) != 1L || is.na(st_crs(pays))) stop("Un pays geographique est attendu.")
  morceaux <- st_cast(st_geometry(pays), "POLYGON")
  if (!length(morceaux)) stop("Pays sans polygone.")
  aires <- as.numeric(st_area(morceaux))
  if (any(!is.finite(aires)) || max(aires) <= 0) stop("Aires invalides.")
  morceau <- morceaux[which.max(aires)]
  repere <- st_coordinates(st_centroid(morceau))[1, ]
  projection <- sprintf("+proj=laea +lat_0=%.8f +lon_0=%.8f +datum=WGS84 +units=m",
                        repere[2], repere[1])
  plan <- st_transform(morceau, projection)
  aire <- as.numeric(st_area(plan))
  centre <- st_coordinates(st_centroid(plan))[1, ]
  normalise <- (st_geometry(plan) - centre) / sqrt(aire)
  list(geom = normalise, projection = projection, centre = centre, echelle = sqrt(aire),
       part_surface = max(aires) / sum(aires))
}
