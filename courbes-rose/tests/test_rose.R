source("analyse_rose.R")

presque_egal <- function(x, y, tolerance = 1e-10) {
  if (length(x) != length(y) || any(!is.finite(x)) ||
      any(abs(x - y) > tolerance)) {
    stop("Les valeurs ne sont pas égales à la tolérance demandée.")
  }
}

for (n in 1:6) {
  for (d in 1:6) {
    courbe <- courbe_rose(n, d)
    presque_egal(courbe$x[1], courbe$x[nrow(courbe)])
    presque_egal(courbe$y[1], courbe$y[nrow(courbe)])
    if (max(sqrt(courbe$x^2 + courbe$y^2)) > 1 + 1e-12) {
      stop("Une courbe dépasse le cercle unité.")
    }
  }
}

presque_egal(coordonnees_rose(1, 1, 0)$x, 1)
presque_egal(coordonnees_rose(1, 1, pi / 4)$x, 0.5)
presque_egal(coordonnees_rose(1, 1, pi / 4)$y, 0.5)
presque_egal(coordonnees_rose(2, 1, pi / 2)$x, 0)
presque_egal(coordonnees_rose(2, 1, pi / 2)$y, -1)
presque_egal(nrow(donnees_rose(points = 11)), 36 * 11)

attend_erreur <- function(expr) {
  a_echoue <- tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
  if (!a_echoue) stop("Une entrée invalide aurait dû produire une erreur.")
}

for (n in c(0, -1, 1.5, NA_real_, Inf)) {
  attend_erreur(coordonnees_rose(n, 1, 0))
}
attend_erreur(coordonnees_rose(1, 1, c(0, NA_real_)))
attend_erreur(courbe_rose(1, 1, 1))
message("Tests des courbes de Rose réussis.")
