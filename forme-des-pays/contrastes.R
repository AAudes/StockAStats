source("formes.R", encoding = "UTF-8")
source("sources.R", encoding = "UTF-8")
library(ggplot2)

formes <- c(triangle = "Triangle \u00e9quilat\u00e9ral", carre = "Carr\u00e9",
            rectangle = "Rectangle", pentagone = "Pentagone r\u00e9gulier",
            hexagone = "Hexagone r\u00e9gulier", heptagone = "Heptagone r\u00e9gulier",
            octogone = "Octogone r\u00e9gulier", cercle = "Cercle")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 1L || !arguments[1] %in% names(formes)) {
  stop("Indiquer une forme : ", paste(names(formes), collapse = ", "))
}
type <- arguments[1]
reference <- if (type %in% c("rectangle", "cercle")) "carre" else "cercle"
referentiels <- lire_referentiels()

lire_scores <- function(type, detail = FALSE) {
  suffixe <- if (detail) "-detail" else ""
  x <- read.csv(file.path("resultats", paste0(type, suffixe, ".csv")),
                fileEncoding = "UTF-8")
  if (anyDuplicated(x$code)) stop("Codes dupliques pour ", type)
  x
}
brut <- merge(lire_scores(type), lire_scores(reference), by = "code",
              suffixes = c("", "_reference"))
brut <- brut[brut$code %in% referentiels$eligibles & brut$score >= 0.7, ]
brut <- brut[order(-(brut$score - brut$score_reference), brut$code), ]
communs <- intersect(lire_scores(type, TRUE)$code, lire_scores(reference, TRUE)$code)
codes <- unique(c(head(brut$code, 10), communs))
codes <- intersect(codes, referentiels$eligibles)
if (!length(codes)) stop("Aucun candidat.")

cache <- file.path("resultats", paste0("cache-contrastes-", type))
dir.create(cache, showWarnings = FALSE)

calculer_detail <- function(code, forme) {
  contour <- lire_contour(code, referentiels)
  normalise <- normaliser_pays(contour$objet)
  simplifier <- forme == "rectangle" && contour$source == "geoBoundaries" &&
    nrow(st_coordinates(normalise$geom)) > 20000L
  empreinte <- unname(tools::md5sum(c("formes.R", "sources.R", contour$fichier,
                                      if (simplifier) "preciser.R")))
  dossier <- if (simplifier) "cache-detail-simplifie-" else "cache-detail-v2-"
  precedent <- file.path("resultats", paste0(dossier, forme), paste0(code, ".rds"))
  fichier <- file.path(cache, paste0(forme, "-", code, ".rds"))
  if (file.exists(precedent)) {
    entree <- readRDS(precedent)
    if (!identical(entree$empreinte, empreinte)) stop("Cache obsolete : ", precedent)
  } else if (file.exists(fichier)) {
    entree <- readRDS(fichier)
    if (!identical(entree$empreinte, empreinte)) stop("Cache obsolete : ", fichier)
  } else {
    geom <- normalise$geom
    if (simplifier) {
      geom <- st_simplify(geom, dTolerance = 5 / normalise$echelle,
                          preserveTopology = TRUE)
      if (score_iou(normalise$geom, geom) < 0.998) stop("Simplification excessive : ", code)
    }
    resultat <- ajuster_forme(geom, forme)
    if (simplifier) resultat$score <- score_iou(normalise$geom, resultat$forme)
    plan <- resultat$forme * normalise$echelle + normalise$centre
    st_crs(plan) <- st_crs(normalise$projection)
    entree <- list(empreinte = empreinte,
                   geometrie = st_transform(plan, 4326)[[1]],
                   score = data.frame(code = code, score_detail = resultat$score,
                                      convergence_detail = resultat$convergence))
    saveRDS(entree, fichier)
  }
  list(score = entree$score$score_detail,
       convergence = entree$score$convergence_detail,
       geometrie = entree$geometrie)
}

resultats <- vector("list", length(codes))
modeles <- vector("list", length(codes))
for (i in seq_along(codes)) {
  code <- codes[i]
  cat(type, i, "/", length(codes), code, "\n")
  cible <- calculer_detail(code, type)
  comparaison <- calculer_detail(code, reference)
  resultats[[i]] <- data.frame(code = code, score = cible$score,
                              score_reference = comparaison$score,
                              convergence = cible$convergence,
                              convergence_reference = comparaison$convergence)
  modeles[[i]] <- list(cible = cible$geometrie, reference = comparaison$geometrie)
}
resultats <- do.call(rbind, resultats)
resultats$nom <- brut$nom[match(resultats$code, brut$code)]
manquants <- is.na(resultats$nom)
if (any(manquants)) {
  noms <- lire_scores(type)
  resultats$nom[manquants] <- noms$nom[match(resultats$code[manquants], noms$code)]
}
if (anyNA(resultats$nom)) stop("Nom de pays manquant.")
resultats$ecart_points <- 100 * (resultats$score - resultats$score_reference)
resultats <- resultats[order(-resultats$ecart_points, resultats$code), ]
non_convergents <- resultats$convergence != 0 | resultats$convergence_reference != 0
if (any(non_convergents)) {
  warning("Candidats exclus pour non-convergence : ",
          paste(resultats$code[non_convergents], collapse = ", "))
}
admissibles <- resultats[!non_convergents & resultats$score >= 0.7, ]
if (nrow(admissibles) < 3L) stop("Moins de trois candidats convergents.")
top <- head(admissibles, 3)
if (any(top$ecart_points <= 0)) stop("Moins de trois contrastes positifs.")
top$forme <- type
top$reference <- reference
top$n_candidats <- length(codes)
top$n_non_convergents <- sum(non_convergents)

pays <- list()
geometries <- list()
for (i in seq_len(nrow(top))) {
  code <- top$code[i]
  normalise <- normaliser_pays(lire_contour(code, referentiels)$objet)
  modeles_pays <- modeles[[match(code, codes)]]
  etiquette <- sprintf("%s\n%.1f %% contre %.1f %%\n+%.1f points",
                       top$nom[i], 100 * top$score[i], 100 * top$score_reference[i],
                       top$ecart_points[i])
  for (j in seq_len(2)) {
    cible <- j == 1
    panneau <- if (cible) formes[[type]] else formes[[reference]]
    forme_geo <- if (cible) modeles_pays$cible else modeles_pays$reference
    modele <- st_transform(st_sfc(forme_geo, crs = 4326), normalise$projection)
    modele <- (modele - normalise$centre) / normalise$echelle
    k <- (i - 1L) * 2L + j
    pays[[k]] <- st_sf(etiquette = etiquette, panneau = panneau, geometry = normalise$geom)
    geometries[[k]] <- st_sf(etiquette = etiquette, panneau = panneau, geometry = modele)
  }
}
pays <- do.call(rbind, pays)
geometries <- do.call(rbind, geometries)
pays$etiquette <- factor(pays$etiquette, levels = unique(pays$etiquette))
geometries$etiquette <- factor(geometries$etiquette, levels = levels(pays$etiquette))
pays$panneau <- factor(pays$panneau, levels = formes[c(type, reference)])
geometries$panneau <- factor(geometries$panneau, levels = formes[c(type, reference)])
carte <- ggplot() +
  geom_sf(data = pays, fill = "#bae6fd", colour = "#0369a1", linewidth = 0.3) +
  geom_sf(data = geometries, fill = NA, colour = "#be123c", linewidth = 0.8) +
  facet_grid(panneau ~ etiquette) +
  labs(title = paste0(formes[[type]], " ou ", tolower(formes[[reference]]), " ?"),
       subtitle = paste0("Exemples o\u00f9 la premi\u00e8re forme s'ajuste mieux \u2014 ",
                         "score \u2265 70 % ; pr\u00e9s\u00e9lection exploratoire"),
       caption = paste("Natural Earth ; geoBoundaries ; \u00a9 contributeurs OpenStreetMap",
                       "selon les sources | Plus grand morceau")) +
  theme_void(base_size = 12) +
  theme(strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
dir.create("graphs", showWarnings = FALSE)
ggsave(file.path("graphs", paste0("contraste-", type, ".png")), carte,
       width = 12, height = 8, dpi = 150, bg = "white")
write.csv(top, file.path("graphs", paste0("contraste-", type, ".csv")),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resultats, file.path("resultats", paste0("contraste-", type, ".csv")),
          row.names = FALSE, fileEncoding = "UTF-8")
manifest <- read.csv("data/geoboundaries-manifest.csv", fileEncoding = "UTF-8")
sources <- lapply(top$code, function(code) {
  if (!code %in% referentiels$petits) {
    return(data.frame(code = code, source = "Natural Earth 1:10m",
                      annee = NA_character_, licence = "Public domain",
                      url_source = "https://www.naturalearthdata.com/",
                      url_licence = "https://www.naturalearthdata.com/about/terms-of-use/",
                      url_donnees = "https://www.naturalearthdata.com/downloads/10m-cultural-vectors/"))
  }
  meta <- manifest[manifest$code == code, ]
  if (nrow(meta) != 1L) stop("Source absente du manifeste pour ", code)
  data.frame(code = code, source = meta$source, annee = meta$annee,
             licence = meta$licence, url_source = meta$url_source,
             url_licence = meta$url_licence, url_donnees = meta$url)
})
write.csv(do.call(rbind, sources),
          file.path("graphs", paste0("contraste-", type, "-sources.csv")),
          row.names = FALSE, fileEncoding = "UTF-8")
print(top)
