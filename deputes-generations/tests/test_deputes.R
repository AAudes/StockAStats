source("analyse_deputes.R", encoding = "UTF-8")
source("collecter_donnees.R", encoding = "UTF-8")

stopifnot(identical(date_francaise(c("1 janvier 2000", "29 février 2000", "")),
                    c("2000-01-01", "2000-02-29", NA_character_)))
stopifnot(inherits(try(date_francaise("1 mois-inconnu 2000"), silent = TRUE), "try-error"))
stopifnot(identical(age_reference(c("2000-07-09", "2000-07-08", "2000-07-07"),
                                  rep("2024-07-08", 3)), c(23L, 24L, 24L)))
mandat <- function(legislature, prise, organe = "ASSEMBLEE") {
  list(typeOrgane = organe, legislature = legislature,
       mandature = list(datePriseFonction = prise))
}
acteur <- list(uid = list("#text" = "PA1"),
               etatCivil = list(infoNaissance = list(dateNais = "1980-01-01")),
               mandats = list(mandat = list(mandat("16", "2022-06-22"),
                                             mandat("16", "2023-01-01"),
                                             mandat("17", "2027-01-01"),
                                             mandat("17", "2024-07-08", "COMMISSION"))))
selection <- extraire_acteur(acteur, as.Date("2026-12-05"))
stopifnot(nrow(selection) == 1, selection$legislature == 16)
acteur$mandats$mandat <- mandat("17", "2024-07-08")
stopifnot(extraire_acteur(acteur, as.Date("2026-12-05"))$legislature == 17)
exemple <- data.frame(legislature = 1L, debut = as.Date("2000-01-01"),
                      naissance = as.Date(c("1950-01-01", "1959-01-01", NA)),
                      age = c(50, 41, NA), decennie = c(1950, 1950, NA))
resultat <- resumer(list(personnes = exemple))
stopifnot(resultat$statistiques$effectif == 3,
          resultat$statistiques$dates_connues == 2,
          resultat$statistiques$age_median == 45.5,
          resultat$repartition$part == 1)
donnees <- lire_donnees()
resume <- resumer(donnees)
sommes <- aggregate(part ~ legislature, resume$repartition, sum)
stopifnot(all(abs(sommes$part - 1) < 1e-10),
          nrow(resume$statistiques) == 17,
          all(resume$statistiques$dates_connues <= resume$statistiques$effectif))
cat("Dates, âges et répartitions : OK\n")
