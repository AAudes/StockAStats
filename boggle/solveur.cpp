#include <Rcpp.h>
#include <array>
#include <algorithm>
#include <climits>
#include <cstdint>
#include <string>
#include <vector>

using namespace Rcpp;

struct TrieNode {
  std::array<int, 26> suivant;
  int mot;
  TrieNode() : mot(-1) { suivant.fill(-1); }
};

class Solveur {
  std::vector<TrieNode> trie;
  std::vector<std::string> mots;
  std::vector<int> vus;
  int tour = 0;

  void visiter(const std::array<int, 16>& grille, int position, int noeud,
               uint16_t utilises, std::vector<int>& trouves) {
    int lettre = grille[position];
    int prochain = trie[noeud].suivant[lettre];
    if (prochain < 0) return;
    if (lettre == ('Q' - 'A')) {
      prochain = trie[prochain].suivant['U' - 'A'];
      if (prochain < 0) return;
    }
    int mot = trie[prochain].mot;
    if (mot >= 0 && vus[mot] != tour) {
      vus[mot] = tour;
      trouves.push_back(mot);
    }
    uint16_t masque = static_cast<uint16_t>(utilises | (1u << position));
    int ligne = position / 4, colonne = position % 4;
    for (int dl = -1; dl <= 1; ++dl) {
      for (int dc = -1; dc <= 1; ++dc) {
        int l = ligne + dl, c = colonne + dc;
        if ((dl == 0 && dc == 0) || l < 0 || l >= 4 || c < 0 || c >= 4) continue;
        int suivant = 4 * l + c;
        if (!(masque & (1u << suivant))) visiter(grille, suivant, prochain, masque, trouves);
      }
    }
  }

public:
  explicit Solveur(CharacterVector dictionnaire) : trie(1) {
    mots.reserve(dictionnaire.size());
    for (R_xlen_t i = 0; i < dictionnaire.size(); ++i) {
      if (CharacterVector::is_na(dictionnaire[i])) stop("Mot manquant.");
      std::string mot = as<std::string>(dictionnaire[i]);
      if (mot.size() < 3 || mot.size() > 32) stop("Longueur de mot invalide.");
      int noeud = 0;
      for (char lettre : mot) {
        if (lettre < 'A' || lettre > 'Z') stop("Le dictionnaire doit contenir uniquement A-Z.");
        int indice = lettre - 'A';
        int suivant = trie[noeud].suivant[indice];
        if (suivant < 0) {
          suivant = static_cast<int>(trie.size());
          trie[noeud].suivant[indice] = suivant;
          trie.emplace_back();
        }
        noeud = suivant;
      }
      if (trie[noeud].mot >= 0) stop("Le dictionnaire contient un doublon.");
      trie[noeud].mot = static_cast<int>(mots.size());
      mots.push_back(mot);
    }
    if (mots.empty()) stop("Dictionnaire vide.");
    vus.resize(mots.size(), 0);
  }

  std::vector<int> chercher(const std::array<int, 16>& grille) {
    if (tour == INT_MAX) {
      std::fill(vus.begin(), vus.end(), 0);
      tour = 0;
    }
    ++tour;
    std::vector<int> trouves;
    for (int i = 0; i < 16; ++i) visiter(grille, i, 0, 0, trouves);
    return trouves;
  }

  const std::string& mot(int i) const { return mots[i]; }
  size_t taille() const { return mots.size(); }
};

int points(int longueur) {
  if (longueur <= 4) return 1;
  if (longueur == 5) return 2;
  if (longueur == 6) return 3;
  if (longueur == 7) return 5;
  return 11;
}

std::array<int, 16> lire_grille(CharacterVector grille) {
  if (grille.size() != 16) stop("La grille doit contenir 16 cases.");
  std::array<int, 16> resultat;
  for (int i = 0; i < 16; ++i) {
    if (CharacterVector::is_na(grille[i])) stop("Case manquante.");
    std::string case_ = as<std::string>(grille[i]);
    if (case_ == "QU") case_ = "Q";
    if (case_.size() != 1 || case_[0] < 'A' || case_[0] > 'Z')
      stop("Chaque case doit être une lettre A-Z ou QU.");
    resultat[i] = case_[0] - 'A';
  }
  return resultat;
}

// [[Rcpp::export]]
CharacterVector resoudre_cpp(CharacterVector grille, CharacterVector dictionnaire) {
  Solveur solveur(dictionnaire);
  auto indices = solveur.chercher(lire_grille(grille));
  CharacterVector resultat(indices.size());
  for (size_t i = 0; i < indices.size(); ++i) resultat[i] = solveur.mot(indices[i]);
  return resultat;
}

// [[Rcpp::export]]
List simuler_cpp(CharacterVector dictionnaire, CharacterVector des, int n) {
  if (n <= 0 || des.size() != 16) stop("Nombre de grilles ou dés invalide.");
  std::array<std::string, 16> faces;
  for (int i = 0; i < 16; ++i) {
    if (CharacterVector::is_na(des[i])) stop("Dé manquant.");
    faces[i] = as<std::string>(des[i]);
    if (faces[i].size() != 6) stop("Chaque dé doit avoir six faces.");
    for (char face : faces[i]) if (face < 'A' || face > 'Z') stop("Face invalide.");
  }
  Solveur solveur(dictionnaire);
  IntegerVector scores(n), nombre_mots(n), longueur_max(n), nombre_e(n);
  std::vector<int> frequences(solveur.taille(), 0), meilleur_mots;
  std::array<int, 16> meilleure_grille;
  int meilleur_score = -1, meilleur_id = -1;
  RNGScope rng;
  for (int i = 0; i < n; ++i) {
    if (i % 10000 == 0) checkUserInterrupt();
    std::array<int, 16> grille;
    for (int d = 0; d < 16; ++d)
      grille[d] = faces[d][static_cast<int>(R::unif_rand() * 6)] - 'A';
    for (int j = 15; j > 0; --j) {
      int k = static_cast<int>(R::unif_rand() * (j + 1));
      std::swap(grille[j], grille[k]);
    }
    auto trouves = solveur.chercher(grille);
    int score = 0, longueur = 0, e = 0;
    for (int lettre : grille) if (lettre == 'E' - 'A') ++e;
    for (int mot : trouves) {
      int taille = static_cast<int>(solveur.mot(mot).size());
      score += points(taille);
      longueur = std::max(longueur, taille);
      if (taille == 7 || taille == 8) ++frequences[mot];
    }
    scores[i] = score;
    nombre_mots[i] = static_cast<int>(trouves.size());
    longueur_max[i] = longueur;
    nombre_e[i] = e;
    if (score > meilleur_score) {
      meilleur_score = score;
      meilleur_id = i + 1;
      meilleure_grille = grille;
      meilleur_mots = trouves;
    }
  }
  CharacterVector grille(16), mots_meilleur(meilleur_mots.size());
  for (int i = 0; i < 16; ++i) {
    char lettre = static_cast<char>('A' + meilleure_grille[i]);
    grille[i] = lettre == 'Q' ? "QU" : std::string(1, lettre);
  }
  for (size_t i = 0; i < meilleur_mots.size(); ++i)
    mots_meilleur[i] = solveur.mot(meilleur_mots[i]);
  std::vector<std::string> mots_frequents;
  std::vector<int> comptes;
  for (size_t i = 0; i < frequences.size(); ++i) {
    if (frequences[i] > 0) {
      mots_frequents.push_back(solveur.mot(static_cast<int>(i)));
      comptes.push_back(frequences[i]);
    }
  }
  return List::create(
    _["scores"] = DataFrame::create(_["score"] = scores, _["nombre_mots"] = nombre_mots,
                                    _["longueur_max"] = longueur_max, _["nombre_e"] = nombre_e),
    _["frequences"] = DataFrame::create(_["mot"] = mots_frequents, _["grilles"] = comptes),
    _["meilleure_grille"] = grille, _["meilleurs_mots"] = mots_meilleur,
    _["meilleur_id"] = meilleur_id
  );
}
