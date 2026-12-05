source("analyse_chevre.R")

proche <- function(a, b, tol = 1e-9) {
  if (length(a) != length(b) || any(!is.finite(a)) || any(abs(a - b) > tol)) {
    stop("Valeurs différentes : ", paste(a, collapse = ", "), " / ", paste(b, collapse = ", "))
  }
}

attend_erreur <- function(expr) {
  erreur <- tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
  if (!erreur) stop("Une erreur était attendue.")
}

for (valeur in c(NA_real_, Inf, -0.1, 1.1)) {
  attend_erreur(aire_accessible(valeur, 0.5, 0.4))
  attend_erreur(longueur_pour_surface(0.5, valeur))
  attend_erreur(longueur_pour_surface(0.5, 0.5, valeur))
}
for (rayon in c(NA_real_, Inf, -1)) attend_erreur(aire_accessible(0.5, 0.5, rayon))
for (n in c(NA_real_, Inf, 1, 2.5)) attend_erreur(calculer_grille(n))

proche(aire_accessible(0, 0, 0.4), pi * 0.4^2 / 4)
proche(aire_accessible(0.5, 0, 0.3), pi * 0.3^2 / 2)
proche(aire_accessible(0.5, 0.5, 0.4), pi * 0.4^2)
proche(aire_accessible(0.2, 0.8, 0), 0)
proche(aire_accessible(0, 0, sqrt(2)), 1)
proche(longueur_pour_surface(0, 0), sqrt(2 / pi))
proche(longueur_pour_surface(0.5, 0.5), sqrt(0.5 / pi))
proche(longueur_pour_surface(0.5, 0.5, 0), 0)
proche(longueur_pour_surface(0.2, 0.3, 1), sqrt(0.8^2 + 0.7^2))

aire_numerique <- function(x, y, r) {
  if (r == 0) return(0)
  gauche <- max(0, x - r)
  droite <- min(1, x + r)
  if (gauche >= droite) return(0)
  coupures <- c(gauche, droite, x)
  for (h in c(y, 1 - y)) {
    if (r > h) {
      delta <- sqrt(r^2 - h^2)
      coupures <- c(coupures, x - delta, x + delta)
    }
  }
  coupures <- sort(unique(coupures[coupures >= gauche & coupures <= droite]))
  hauteur <- function(t) {
    h <- sqrt(pmax(0, r^2 - (t - x)^2))
    pmax(0, pmin(1, y + h) - pmax(0, y - h))
  }
  sum(vapply(seq_len(length(coupures) - 1L), function(i) {
    integrate(hauteur, coupures[i], coupures[i + 1], rel.tol = 1e-10,
              subdivisions = 1000)$value
  }, numeric(1)))
}

set.seed(2026)
for (i in seq_len(100)) {
  x <- runif(1); y <- runif(1); r <- runif(1, 0, sqrt(2))
  proche(aire_accessible(x, y, r), aire_numerique(x, y, r), tol = 2e-8)
  proche(aire_accessible(x, y, r), aire_accessible(1 - x, y, r))
  proche(aire_accessible(x, y, r), aire_accessible(y, x, r))
  longueur <- longueur_pour_surface(x, y)
  proche(aire_accessible(x, y, longueur), 0.5, tol = 1e-9)
}

min_r <- sqrt(0.5 / pi)
for (x in c(min_r, 0.5, 1 - min_r)) {
  for (y in c(min_r, 0.5, 1 - min_r)) {
    proche(longueur_pour_surface(x, y), min_r)
  }
}
message("Tests géométriques et quadrature indépendante réussis.")
