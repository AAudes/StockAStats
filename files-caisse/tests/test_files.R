source("simulation.R", encoding = "UTF-8")

initiale <- faire_file(rep(5, 4), rep(30, 4))
autre <- faire_file(50, 190)
x <- evaluer_situation(initiale, autre, 30)
stopifnot(x$rester == 150, x$clients == 220, x$change_clients,
          x$oracle == 150)

autre_rapide <- faire_file(1, 20)
x <- evaluer_situation(initiale, autre_rapide, 30)
stopifnot(x$clients == 100, x$panier == 100, x$oracle == 100)

egalite <- evaluer_situation(initiale, faire_file(rep(1, 2), c(70, 50)), 30)
stopifnot(!egalite$change_clients, egalite$clients == egalite$rester)

deja_servi <- evaluer_situation(faire_file(1, 30), autre, 30)
stopifnot(!deja_servi$peut_changer, !deja_servi$change_clients,
          deja_servi$clients == deja_servi$rester)

arrivees <- faire_file(c(1, 1), c(30, 30), c(0, 80))
x <- evaluer_situation(initiale, arrivees, 30)
stopifnot(x$clients == 100)
stopifnot(nrow(clients_restants(initiale, 60)) == 2,
          attente_estimee(faire_file(10, 100), 15) == 30)

a <- simuler(200, 42)
b <- simuler(200, 42)
stopifnot(identical(a, b), all(a$oracle <= a$rester),
          all(a$oracle <= a$clients), all(a$oracle <= a$panier),
          all(a$clients[!a$change_clients] == a$rester[!a$change_clients]),
          all(a$panier[!a$change_panier] == a$rester[!a$change_panier]))
cat("Tests des files : OK\n")
