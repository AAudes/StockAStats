library(rvest)
library(jsonlite)

date_francaise <- function(x) {
  mois <- c("janvier", "fevrier", "mars", "avril", "mai", "juin",
            "juillet", "aout", "septembre", "octobre", "novembre", "decembre")
  x <- iconv(trimws(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  unname(vapply(x, function(date) {
    if (is.na(date) || !nzchar(date)) return(NA_character_)
    elements <- strsplit(date, " +")[[1]]
    if (length(elements) != 3 || is.na(match(elements[2], mois))) {
      stop("Date française non reconnue : ", date)
    }
    valeur <- sprintf("%04d-%02d-%02d", as.integer(elements[3]),
                      match(elements[2], mois), as.integer(sub("er$", "", elements[1])))
    if (is.na(as.Date(valeur))) stop("Date invalide : ", date)
    valeur
  }, character(1)))
}

lire_sycomore <- function(legislature) {
  url <- paste0("https://www2.assemblee-nationale.fr/sycomore/liste/", legislature + 47L)
  page <- read_html(url)
  tableau <- html_table(html_element(page, "table"), fill = TRUE)
  liens <- html_attr(html_elements(page, 'table a[href*="/sycomore/fiche/"]'), "href")
  titre <- html_text2(xml2::xml_parent(html_element(page, "h1")))
  bornes <- regmatches(titre, regexec("\\[([^]]+) - ([^]]+)\\]", titre))[[1]]
  texte <- html_text2(html_element(page, "body"))
  compte <- regmatches(texte, regexec("Nombre de députés trouvés\\s*:\\s*([0-9]+)", texte))[[1]]
  if (length(bornes) != 3 || !all(c("Nom", "Né le") %in% names(tableau)) ||
      length(compte) != 2 || as.integer(compte[2]) != nrow(tableau) ||
      length(liens) != nrow(tableau) || anyDuplicated(liens)) {
    stop("Format inattendu pour la législature ", legislature, " : ", url)
  }
  debut <- date_francaise(bornes[2])
  personnes <- data.frame(
    legislature = legislature, identifiant = liens,
    naissance = date_francaise(tableau[["Né le"]]),
    source = "Sycomore", stringsAsFactors = FALSE
  )
  list(personnes = personnes,
       legislature = data.frame(legislature = legislature, debut = debut))
}

extraire_acteur <- function(acteur, date_collecte) {
  mandats <- acteur$mandats$mandat
  if (is.null(mandats)) return(NULL)
  if (!is.null(names(mandats))) mandats <- list(mandats)
  mandats <- Filter(function(m) {
    prise <- m$mandature$datePriseFonction
    identical(m$typeOrgane, "ASSEMBLEE") && m$legislature %in% c("16", "17") &&
      is.character(prise) && length(prise) == 1 && !is.na(prise) &&
      as.Date(prise) <= date_collecte
  }, mandats)
  if (!length(mandats)) return(NULL)
  naissance <- acteur$etatCivil$infoNaissance$dateNais
  if (!is.character(naissance) || length(naissance) != 1) naissance <- NA_character_
  legislatures <- unique(vapply(mandats, function(m) as.integer(m$legislature), integer(1)))
  data.frame(legislature = legislatures, identifiant = acteur$uid[["#text"]],
             naissance = naissance, source = "Assemblée nationale", stringsAsFactors = FALSE)
}

lire_acteurs <- function(archive, date_collecte) {
  dossier <- tempfile("deputes-acteurs-")
  if (!dir.create(dossier)) stop("Impossible de créer le dossier temporaire.")
  on.exit(unlink(dossier, recursive = TRUE), add = TRUE)
  entrees <- unzip(archive, list = TRUE)$Name
  entrees <- grep("^json/acteur/[^/]+\\.json$", entrees, value = TRUE)
  if (!length(entrees)) stop("Aucun fichier acteur dans l'archive.")
  unzip(archive, files = entrees, exdir = dossier)
  resultat <- lapply(entrees, function(entree) {
    acteur <- fromJSON(file.path(dossier, entree), simplifyVector = FALSE)$acteur
    extraire_acteur(acteur, date_collecte)
  })
  personnes <- do.call(rbind, resultat)
  if (is.null(personnes) || anyDuplicated(personnes[c("legislature", "identifiant")])) {
    stop("Acteurs absents ou identifiants dupliqués dans l'archive.")
  }
  personnes
}

main <- function() {
  date_collecte <- Sys.Date()
  historiques <- lapply(1:16, function(i) {
    resultat <- lire_sycomore(i)
    cat("Législature", i, ":", nrow(resultat$personnes), "personnes\n")
    Sys.sleep(0.5)
    resultat
  })
  url <- paste0("https://data.assemblee-nationale.fr/static/openData/repository/17/amo/",
                "tous_acteurs_mandats_organes_xi_legislature/",
                "AMO30_tous_acteurs_tous_mandats_tous_organes_historique.json.zip")
  archive <- tempfile(fileext = ".zip")
  on.exit(unlink(archive), add = TRUE)
  if (download.file(url, archive, mode = "wb", quiet = TRUE) != 0) {
    stop("Téléchargement impossible : ", url)
  }
  actuelle <- lire_acteurs(archive, date_collecte)
  personnes <- do.call(rbind, c(lapply(historiques[1:15], `[[`, "personnes"), list(actuelle)))
  legislatures <- do.call(rbind, c(lapply(historiques, `[[`, "legislature"),
                                   list(data.frame(legislature = 17L, debut = "2024-07-08"))))
  personnes <- personnes[order(personnes$legislature, personnes$identifiant), ]
  dir.create("data", showWarnings = FALSE)
  write.csv(personnes, file.path("data", "deputes.csv"), row.names = FALSE, na = "")
  write.csv(legislatures, file.path("data", "legislatures.csv"), row.names = FALSE)
  writeLines(format(date_collecte), file.path("data", "date-collecte.txt"))
  print(table(actuelle$legislature))
}

if (sys.nframe() == 0) main()
