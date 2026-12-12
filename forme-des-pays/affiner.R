source("formes.R", encoding = "UTF-8")
source("sources.R", encoding = "UTF-8")

arguments <- commandArgs(trailingOnly = TRUE)
formes <- c("triangle", "carre", "rectangle", "pentagone", "hexagone",
            "heptagone", "octogone", "cercle")
if (length(arguments) != 2L || !arguments[1] %in% formes) {
  stop("Indiquer une forme et un code de pays.")
}
type <- arguments[1]
code <- arguments[2]
fichier <- file.path("resultats", paste0("cache-detail-v2-", type), paste0(code, ".rds"))
if (!file.exists(fichier)) stop("Resultat detaille manquant pour ", code)
entree <- readRDS(fichier)
referentiels <- lire_referentiels()
contour <- lire_contour(code, referentiels)
empreinte <- unname(tools::md5sum(c("formes.R", "sources.R", contour$fichier)))
if (!identical(entree$empreinte, empreinte)) stop("Cache obsolete pour ", code)
normalise <- normaliser_pays(contour$objet)
resultat <- ajuster_forme(normalise$geom, type, maxit = 2000L)
if (resultat$convergence != 0) stop("L'optimisation prolongee n'a pas converge pour ", code)
if (resultat$score + 1e-10 < entree$score$score_detail) {
  stop("L'optimisation prolongee a degrade le score pour ", code)
}
forme_plane <- resultat$forme * normalise$echelle + normalise$centre
st_crs(forme_plane) <- st_crs(normalise$projection)
entree$geometrie <- st_transform(forme_plane, 4326)[[1]]
entree$score$score_detail <- resultat$score
entree$score$convergence_detail <- resultat$convergence
entree$iterations_max <- 2000L
saveRDS(entree, fichier)
cat(code, type, ": score affine =", resultat$score, "\n")
