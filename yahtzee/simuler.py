import argparse
import csv
import os
import random
import sys
from pathlib import Path

os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "vendor"))

import numpy as np
from yahtzee import dice, scoring, solver
from yahtzee.game import Scorecard
from yahtzee.players import HeuristicPlayer, OptimalPlayer


def charger_table():
    cache = ROOT / "vendor" / "yahtzee" / "ev_table.npy"
    if not cache.is_file():
        raise FileNotFoundError("Table absente : exécuter calculer_table.py d'abord.")
    table = np.load(cache, allow_pickle=False)
    if table.shape != (8192, 64, 2) or not np.isfinite(table).all():
        raise ValueError("Table de valeurs invalide.")
    if abs(float(table[0, 0, 0]) - 254.5896) > 0.02:
        raise ValueError("La table ne correspond pas au score initial de référence.")
    return table


def jouer(agent, rng):
    card = Scorecard()
    ordre = []
    for _ in range(scoring.NUM_CATEGORIES):
        faces = [rng.randint(1, 6) for _ in range(5)]
        for remaining in (2, 1):
            counts = dice.faces_to_counts(faces)
            keep = agent.choose_keep(card, counts, remaining)
            if any(k > c for k, c in zip(keep, counts)):
                raise ValueError("Dés conservés impossibles.")
            if sum(keep) == 5:
                break
            faces = dice.roll_to_faces(keep) + [
                rng.randint(1, 6) for _ in range(5 - sum(keep))
            ]
        counts = dice.faces_to_counts(faces)
        category = agent.choose_category(card, counts)
        card.apply(category, counts)
        ordre.append(category)
    if not card.is_complete():
        raise RuntimeError("Grille incomplète.")
    return card, ordre


def ecrire_csv(chemin, lignes, champs):
    with chemin.open("w", newline="", encoding="utf-8") as fichier:
        writer = csv.DictWriter(fichier, fieldnames=champs)
        writer.writeheader()
        writer.writerows(lignes)


def simuler(n, seed, table):
    if n < 1:
        raise ValueError("Le nombre de parties doit être positif.")
    agents = [
        ("optimal", OptimalPlayer(table, "Optimal")),
        ("heuristique", HeuristicPlayer("Heuristique")),
    ]
    parties = []
    cases = []
    for index, (nom, agent) in enumerate(agents):
        rng = random.Random(seed + index)
        for i in range(n):
            card, ordre = jouer(agent, rng)
            parties.append({
                "strategie": nom,
                "partie": i + 1,
                "score": card.total(),
                "superieur": card.upper_subtotal(),
                "bonus_superieur": card.upper_bonus(),
                "bonus_yahtzee": card.yahtzee_bonus,
            })
            for tour, category in enumerate(ordre, 1):
                cases.append({
                    "strategie": nom,
                    "partie": i + 1,
                    "tour": tour,
                    "categorie": category,
                    "points": card.boxes[category],
                })
            if (i + 1) % 100 == 0:
                print(f"{nom} : {i + 1}/{n}", flush=True)
    return parties, cases


def exemples(table):
    agent = OptimalPlayer(table)
    exemples_des = [
        [1, 1, 1, 5, 6],
        [1, 2, 3, 4, 6],
        [2, 2, 3, 3, 6],
        [2, 3, 4, 5, 6],
        [5, 5, 5, 6, 6],
        [1, 2, 3, 5, 6],
    ]
    debut = Scorecard()
    fin = Scorecard(boxes={
        c: (3 * (c + 1) if c < 6 else 20 if c == scoring.CHANCE else 0)
        for c in range(scoring.NUM_CATEGORIES) if c != scoring.FULL_HOUSE
    })
    situations = [("Grille vierge", debut, faces) for faces in exemples_des]
    situations.append(("Dernière case : full", fin, [2, 2, 3, 3, 6]))
    lignes = []
    for situation, card, faces in situations:
        counts = dice.faces_to_counts(faces)
        keep = agent.choose_keep(card, counts, 2)
        k = dice.KEEP_INDEX[keep]
        valeurs = solver.keep_values(
            solver.terminal_value_column(*card.state(), table), 2
        )
        lignes.append({
            "situation": situation,
            "des": " ".join(map(str, faces)),
            "conserver": " ".join(map(str, dice.roll_to_faces(keep))) or "aucun",
            "relancer": 5 - sum(keep),
            "esperance_finale": card.total() + float(valeurs[k]),
        })
    return lignes


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--parties", type=int, default=2000)
    parser.add_argument("--graine", type=int, default=20261219)
    args = parser.parse_args()
    table = charger_table()
    parties, cases = simuler(args.parties, args.graine, table)
    output = ROOT / "resultats"
    output.mkdir(exist_ok=True)
    ecrire_csv(output / "parties.csv", parties, list(parties[0]))
    ecrire_csv(output / "cases.csv", cases, list(cases[0]))
    ouvertures = exemples(table)
    ecrire_csv(output / "ouvertures.csv", ouvertures, list(ouvertures[0]))
    print(f"Score optimal exact au départ : {table[0, 0, 0]:.4f}")
    print(f"Résultats : {output}")


if __name__ == "__main__":
    main()
