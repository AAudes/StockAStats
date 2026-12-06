source("analyse_lissajous.R")

presque_egal <- function(x, y, tolerance = 1e-10) {
  if (length(x) != length(y) || any(!is.finite(x)) ||
      any(abs(x - y) > tolerance)) {
    stop("Les valeurs ne sont pas égales à la tolérance demandée.")
  }
}

for (a in 1:7) {
  for (b in 1:7) {
    courbe <- courbe_lissajous(a, b)
    presque_egal(courbe$x[1], courbe$x[nrow(courbe)])
    presque_egal(courbe$y[1], courbe$y[nrow(courbe)])
    if (any(abs(courbe$x) > 1) || any(abs(courbe$y) > 1)) {
      stop("Une courbe dépasse le carré unité.")
    }
  }
}

presque_egal(coordonnees_lissajous(1, 1, 0)$x, 1)
presque_egal(coordonnees_lissajous(1, 1, 0)$y, 0)
presque_egal(coordonnees_lissajous(1, 1, pi / 2)$x, 0)
presque_egal(coordonnees_lissajous(1, 1, pi / 2)$y, 1)
presque_egal(nrow(donnees_lissajous(points = 11)), 49 * 11)

attend_erreur <- function(expr) {
  a_echoue <- tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
  if (!a_echoue) stop("Une entrée invalide aurait dû produire une erreur.")
}

for (a in c(0, -1, 1.5, NA_real_, Inf)) {
  attend_erreur(coordonnees_lissajous(a, 1, 0))
}
attend_erreur(coordonnees_lissajous(1, 1, c(0, NA_real_)))
attend_erreur(courbe_lissajous(1, 1, 1))
message("Tests des courbes de Lissajous réussis.")
