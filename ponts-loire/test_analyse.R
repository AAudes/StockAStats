source("analyse.R", encoding = "UTF-8")

reponse <- list(
  code = "Ok",
  waypoints = rep(list(list(distance = 1)), 3),
  routes = list(list(
    distance = 1000, duration = 100,
    legs = list(list(steps = list(list(mode = "driving"))),
                list(steps = list(list(mode = "driving"))))
  ))
)
stopifnot(identical(verifier_itineraire(reponse)$distance, 1000))
reponse$routes[[1]]$legs[[2]]$steps[[1]]$mode <- "ferry"
stopifnot(inherits(try(verifier_itineraire(reponse), silent = TRUE), "try-error"))
reponse$routes[[1]]$legs[[2]]$steps[[1]]$mode <- "driving"
reponse$waypoints[[2]]$distance <- 101
stopifnot(inherits(try(verifier_itineraire(reponse), silent = TRUE), "try-error"))
cat("Tests de verification des itineraires : OK\n")

source("inventaire.R", encoding = "UTF-8")
exemple <- data.frame(
  pont = c("A", "B", "C"), voie_numero = c(TRUE, FALSE, TRUE),
  longitude = c(2, 2.01, 2.02), latitude = c(47, 47, 47)
)
ecarts <- calculer_ecarts_candidats(exemple)
stopifnot(nrow(ecarts) == 1L, ecarts$pont_aval_candidat == "A",
          ecarts$pont_amont_candidat == "C",
          ecarts$distance_directe_km > 1, ecarts$distance_directe_km < 2)
exemple$voie_numero <- FALSE
stopifnot(inherits(try(calculer_ecarts_candidats(exemple), silent = TRUE), "try-error"))
cat("Tests de selection des ecarts candidats : OK\n")

source("controle_ign.R", encoding = "UTF-8")
eau <- st_sfc(st_linestring(rbind(c(0, 0), c(0, 10))), crs = 2154)
routes <- st_sf(id = c("croise", "evite"), geometry = st_sfc(
  st_linestring(rbind(c(-1, 5), c(1, 5))),
  st_linestring(rbind(c(1, 3), c(2, 3))), crs = 2154
))
stopifnot(identical(selectionner_croisements(routes, eau)$id, "croise"))
cat("Tests de croisement geometrique : OK\n")

cache <- tempfile()
writeLines('{"numberMatched":0,"numberReturned":0}', cache)
writeLines("requete differente", paste0(cache, ".url"))
stopifnot(inherits(try(lire_wfs("troncon_de_route", "test", cache = cache,
                                vide_autorise = TRUE), silent = TRUE), "try-error"))
unlink(c(cache, paste0(cache, ".url")))
cat("Test de correspondance du cache WFS : OK\n")

source("couverture_rhone.R", encoding = "UTF-8")
grille <- zones_riveraines(eau, taille_m = 5)
stopifnot(length(grille) > 0L,
          all(lengths(st_intersects(grille, eau)) > 0L))
stopifnot(inherits(try(zones_riveraines(eau, taille_m = 0), silent = TRUE), "try-error"))
cat("Tests de grille riveraine : OK\n")
