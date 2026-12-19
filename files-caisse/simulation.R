faire_file <- function(articles, durees, arrivees = rep(0, length(articles))) {
  if (length(articles) != length(durees) || length(durees) != length(arrivees) ||
      any(!is.finite(articles)) || any(articles < 0) ||
      any(!is.finite(durees)) || any(durees <= 0) ||
      any(!is.finite(arrivees)) || any(arrivees < 0) || is.unsorted(arrivees)) {
    stop("Clients, durées ou arrivées invalides.")
  }
  debut <- fin <- numeric(length(durees))
  for (i in seq_along(durees)) {
    debut[i] <- max(arrivees[i], if (i == 1L) 0 else fin[i - 1L])
    fin[i] <- debut[i] + durees[i]
  }
  data.frame(articles = articles, arrivee = arrivees, debut = debut, fin = fin)
}

clients_restants <- function(file, instant) {
  file[file$arrivee <= instant & file$fin > instant, , drop = FALSE]
}

attente_estimee <- function(file, instant) {
  restant <- clients_restants(file, instant)
  if (!nrow(restant)) return(0)
  ecoule <- pmax(0, instant - restant$debut)
  sum(pmax(0, 15 + 3 * restant$articles - ecoule))
}

evaluer_situation <- function(file_initiale, file_autre, duree_client,
                              decision = 60, deplacement = 10) {
  if (!is.finite(duree_client) || duree_client <= 0 ||
      !is.finite(decision) || decision < 0 ||
      !is.finite(deplacement) || deplacement < 0) stop("Paramètres invalides.")
  fin_initiale <- if (nrow(file_initiale)) tail(file_initiale$fin, 1) else 0
  autre_visible <- file_autre[file_autre$arrivee <= decision, , drop = FALSE]
  fin_autre <- if (nrow(autre_visible)) tail(autre_visible$fin, 1) else 0
  rester <- fin_initiale + duree_client
  peut_changer <- fin_initiale > decision
  changer <- if (peut_changer) {
    max(fin_autre, decision + deplacement) + duree_client
  } else rester
  nb_initial <- nrow(clients_restants(file_initiale, decision))
  nb_autre <- nrow(clients_restants(file_autre, decision))
  par_clients <- peut_changer && nb_autre < nb_initial
  par_panier <- peut_changer &&
    attente_estimee(file_autre, decision) + deplacement <
      attente_estimee(file_initiale, decision)
  data.frame(rester = rester,
             clients = if (par_clients) changer else rester,
             panier = if (par_panier) changer else rester,
             oracle = min(rester, changer),
             change_clients = par_clients, change_panier = par_panier,
             peut_changer = peut_changer)
}

generer_situation <- function() {
  n_initial <- sample(3:8, 1)
  n_autre <- sample(3:8, 1)
  n_arrivees <- rpois(1, 0.6)
  creer <- function(n, arrivees) {
    articles <- 1 + rnbinom(n, size = 2, mu = 12)
    durees <- rgamma(n, shape = 4, scale = (15 + 3 * articles) / 4)
    faire_file(articles, durees, arrivees)
  }
  initiale <- creer(n_initial, rep(0, n_initial))
  autres_arrivees <- sort(runif(n_arrivees, 0, 60))
  autre <- creer(n_autre + n_arrivees, c(rep(0, n_autre), autres_arrivees))
  duree_client <- rgamma(1, shape = 4, scale = (15 + 3 * 12) / 4)
  evaluer_situation(initiale, autre, duree_client)
}

simuler <- function(n = 10000L, graine = 20261219L) {
  if (length(n) != 1L || !is.finite(n) || n < 1 || n != floor(n)) {
    stop("Le nombre de simulations doit être un entier positif.")
  }
  set.seed(graine)
  do.call(rbind, replicate(n, generer_situation(), simplify = FALSE))
}
