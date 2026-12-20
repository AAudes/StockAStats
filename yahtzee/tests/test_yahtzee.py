import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "vendor"))
sys.path.insert(0, str(ROOT))

import numpy as np
from yahtzee import dice, scoring, solver
from yahtzee.game import Scorecard
from yahtzee.players import OptimalPlayer
from simuler import charger_table, exemples, jouer
import random


class YahtzeeTests(unittest.TestCase):
    def test_probabilites(self):
        self.assertEqual((dice.NUM_ROLLS, dice.NUM_KEEPS), (252, 462))
        self.assertAlmostEqual(float(dice.ROLL_PROB.sum()), 1)
        self.assertTrue(np.allclose(dice.T.sum(axis=1), 1))

    def test_score_et_bonus(self):
        self.assertEqual(scoring.raw_score(scoring.FULL_HOUSE,
                                           dice.faces_to_counts([2, 2, 5, 5, 5])), 25)
        self.assertEqual(scoring.raw_score(scoring.LARGE_STRAIGHT,
                                           dice.faces_to_counts([1, 2, 3, 4, 6])), 0)
        card = Scorecard()
        card.apply(scoring.YAHTZEE, dice.faces_to_counts([3, 3, 3, 3, 3]))
        counts = dice.faces_to_counts([3, 3, 3, 3, 3])
        self.assertEqual(card.legal_categories(counts), [scoring.THREES])
        self.assertEqual(card.apply(scoring.THREES, counts), (15, 100))

    def test_zero_yahtzee_joker_sans_bonus(self):
        card = Scorecard()
        card.apply(scoring.YAHTZEE, dice.faces_to_counts([1, 2, 3, 4, 6]))
        counts = dice.faces_to_counts([2, 2, 2, 2, 2])
        self.assertEqual(card.legal_categories(counts), [scoring.TWOS])
        self.assertEqual(card.apply(scoring.TWOS, counts), (10, 0))

    def test_esperance_et_partie(self):
        table = charger_table()
        self.assertAlmostEqual(float(table[0, 0, 0]), 254.5896, delta=0.02)
        card, ordre = jouer(OptimalPlayer(table), random.Random(42))
        self.assertTrue(card.is_complete())
        self.assertEqual(len(set(ordre)), 13)
        self.assertEqual(card.total(), sum(card.boxes.values()) +
                         card.upper_bonus() + card.yahtzee_bonus)

    def test_coherence_choix_categorie(self):
        table = charger_table()
        mask, upper, flag = (1 << scoring.YAHTZEE), 40, 1
        terminal = solver.terminal_value_column(mask, upper, flag, table)
        for counts in dice.ROLLS:
            legal = scoring.legal_categories(mask, flag, counts)
            expected = max(solver.category_value(mask, upper, flag, counts, cat, table)
                           for cat in legal)
            self.assertAlmostEqual(expected, terminal[dice.ROLL_INDEX[counts]], places=6)

    def test_decision_depend_de_la_grille(self):
        lignes = exemples(charger_table())
        meme_lancer = [ligne for ligne in lignes if ligne["des"] == "2 2 3 3 6"]
        self.assertEqual([ligne["conserver"] for ligne in meme_lancer],
                         ["3 3", "2 2 3 3"])


if __name__ == "__main__":
    unittest.main()
