source("simulation.R", encoding = "UTF-8")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 3L ||
    !arguments[1] %in% c("3", "4", "5") ||
    !arguments[2] %in% c("avec", "sans") ||
    is.na(suppressWarnings(as.integer(arguments[3])))) {
  stop("Usage : Rscript experimenter.R {3|4|5} {avec|sans} nombre_de_parties")
}
plafond <- as.integer(arguments[1])
avec <- arguments[2] == "avec"
n <- as.integer(arguments[3])
if (n < 4L || n %% 4L != 0L || as.character(n) != arguments[3]) {
  stop("Le nombre de parties doit être un multiple de quatre.")
}
dir.create("resultats", showWarnings = FALSE)
for (stock in c(32L, 1000L)) {
  graine <- 20261219L + plafond * 10000L + as.integer(avec) * 1000L + stock
  set.seed(graine)
  cat("Plafond :", plafond, "échanges :", avec, "stock :", stock, "\n")
  resultats <- vector("list", n)
  for (i in seq_len(n)) {
    resultats[[i]] <- jouer(plafond, maisons_max = stock, max_tours = 1000L,
                            siege = (i - 1L) %% 4L + 1L, echanges = avec)
    if (i %% 50L == 0L) cat(i, "/", n, "\n")
  }
  resultats <- do.call(rbind, resultats)
  resultats$avec_echanges <- avec
  resultats$graine <- graine
  fichier <- file.path("resultats",
                       sprintf("simulation-%d-%s-%d.csv", plafond, arguments[2], stock))
  if (file.exists(fichier)) stop("Résultat déjà présent : ", fichier)
  write.csv(resultats, fichier, row.names = FALSE)
}
