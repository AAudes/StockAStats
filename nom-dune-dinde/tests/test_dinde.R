source("analyse_dinde.R", encoding = "UTF-8")
mots <- read.csv("data/mots.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
pays <- fromJSON("data/countries.json", simplifyVector = FALSE)
liens <- associer_langues(pays, mots)

est_associe <- function(pays, langue, classe) {
  any(liens$code_pays == pays & liens$code_langue == langue &
        !is.na(liens$categorie) & liens$categorie == classe, na.rm = TRUE)
}
stopifnot(est_associe("FRA", "fra", "Inde"),
          est_associe("TUR", "tur", "Inde"),
          est_associe("GBR", "eng", "Turquie"),
          est_associe("NLD", "nld", "Calicut"),
          est_associe("IDN", "ind", "Calicut"),
          est_associe("PRT", "por", "Pérou ?"),
          est_associe("IND", "hin", "Pérou ?"),
          est_associe("MYS", "msa", "Pays-Bas"),
          est_associe("CAN", "eng", "Turquie"),
          est_associe("CAN", "fra", "Inde"))
stopifnot(all(is.na(liens$categorie[!is.na(liens$code_langue) & liens$code_langue == "zho"])))
stopifnot(all(is.na(liens$categorie[liens$code_pays == "AUT"])))

monde <- st_read("data/monde-natural-earth-110m.gpkg", quiet = TRUE)
carte <- construire_carte(monde, liens)
stopifnot(nrow(carte) == nrow(monde) * length(classes))
verifier <- function(code, classe) {
  x <- carte[carte$iso_a3_eh == code & as.character(carte$classe) == classe, ]
  nrow(x) == 1L && x$selection
}
stopifnot(verifier("CAN", "Inde"), verifier("CAN", "Turquie"),
          verifier("IND", "Pérou : hypothèse"))
stopifnot(!any(carte$selection[carte$iso_a3_eh == "-99"]))
cat("Tests de correspondance : OK\n")
