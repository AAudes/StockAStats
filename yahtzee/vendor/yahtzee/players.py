"""Players: an optimal (DP-driven) AI and an interactive human.

Every player exposes two decisions:
  * choose_keep(card, counts, rerolls_left) -> keep-multiset (face-count tuple)
  * choose_category(card, counts)           -> category index
"""

from __future__ import annotations

import numpy as np

from . import dice
from . import scoring as sc
from . import solver


class OptimalPlayer:
    """Plays every decision to maximise expected final score, by consulting the
    solved value table."""

    def __init__(self, EV: np.ndarray, name: str = "AI (optimal)"):
        self.EV = EV
        self.name = name

    def choose_keep(self, card, counts, rerolls_left):
        mask, upper, flag = card.state()
        kv2, kv1 = solver.turn_policy(mask, upper, flag, self.EV)
        kv = kv2 if rerolls_left == 2 else kv1
        roll_idx = dice.ROLL_INDEX[counts]
        cand = dice.keeps_array(roll_idx)
        best_k = int(cand[np.argmax(kv[cand])])
        return dice.KEEPS[best_k]

    def choose_category(self, card, counts):
        mask, upper, flag = card.state()
        legal = card.legal_categories(counts)
        return max(
            legal,
            key=lambda c: solver.category_value(mask, upper, flag, counts, c, self.EV),
        )

    # optional: expected score from the current state (for display)
    def expected_score(self, card) -> float:
        mask, upper, flag = card.state()
        return card.total() + float(self.EV[mask, upper, flag])


class HeuristicPlayer:
    """A "typical human" player: greedy and short-sighted, using the rules of
    thumb most casual players actually follow. No lookahead, no expected-value
    maths.

    Modelled behaviours (deliberately including the common mistakes):
      * Chases Yahtzee whenever three of a kind appears.
      * Keeps a made full house / straight rather than breaking it up, even
        when breaking it up would be worth more.
      * Scores whatever gives the most points *this turn*.
      * Hoards Yahtzee and Four of a Kind until late, and dumps zeros into the
        low upper boxes first.
      * Ignores the 63-point upper-bonus pace entirely.
    """

    name = "Human-style AI"

    # order in which a casual player tends to give up a box when stuck
    SACRIFICE_ORDER = (
        sc.ONES, sc.TWOS, sc.THREES,
        sc.FOUR_KIND, sc.FULL_HOUSE, sc.LARGE_STRAIGHT,
        sc.SMALL_STRAIGHT, sc.THREE_KIND,
        sc.FOURS, sc.FIVES, sc.SIXES,
        sc.CHANCE, sc.YAHTZEE,           # Yahtzee hoarded to the very end
    )

    def __init__(self, name: str = "Human-style AI"):
        self.name = name

    # --- helpers -----------------------------------------------------------
    @staticmethod
    def _runs(counts):
        """Longest run of consecutive present faces, and the faces in it."""
        best: list[int] = []
        cur: list[int] = []
        for f in range(1, 7):
            if counts[f - 1] > 0:
                cur.append(f)
                if len(cur) > len(best):
                    best = list(cur)
            else:
                cur = []
        return best

    def choose_keep(self, card, counts, rerolls_left):
        open_ = set(card.open_categories())
        n_max = max(counts)
        face_max = max(range(6), key=lambda i: (counts[i], i))  # ties -> higher face

        # 1. A Yahtzee is never broken up.
        if n_max == 5:
            return counts

        run = self._runs(counts)

        # 2. Made large straight: keep it (if the box is still open).
        if len(run) == 5 and sc.LARGE_STRAIGHT in open_:
            return counts

        # 3. Four to a straight -> chase it.
        if len(run) >= 4 and (sc.SMALL_STRAIGHT in open_ or sc.LARGE_STRAIGHT in open_):
            keep = [0] * 6
            for f in run[:4]:
                keep[f - 1] = 1
            # keep a 5th consecutive die if we somehow have it
            if len(run) >= 5:
                keep[run[4] - 1] = 1
            return tuple(keep)

        # 4. Made full house: casual players sit on it.
        srt = sorted(counts, reverse=True)
        if srt[0] == 3 and srt[1] == 2 and sc.FULL_HOUSE in open_:
            return counts

        # 5. Three or more of a kind -> chase Yahtzee / four of a kind.
        if n_max >= 3:
            keep = [0] * 6
            keep[face_max] = counts[face_max]
            return tuple(keep)

        # 6. Two pairs with full house open -> keep both pairs.
        pairs = [i for i in range(6) if counts[i] == 2]
        if len(pairs) == 2 and sc.FULL_HOUSE in open_:
            keep = [0] * 6
            for i in pairs:
                keep[i] = 2
            return tuple(keep)

        # 7. A pair -> keep it (highest pair).
        if pairs:
            keep = [0] * 6
            keep[max(pairs)] = 2
            return tuple(keep)

        # 8. Nothing going on: keep the big dice (the folk wisdom).
        keep = [0] * 6
        for i in (4, 5):  # fives and sixes
            keep[i] = counts[i]
        return tuple(keep)

    def choose_category(self, card, counts):
        legal = card.legal_categories(counts)
        scored = [(c, card.preview(c, counts)[0]) for c in legal]
        best_pts = max(p for _, p in scored)
        pts_of = dict(scored)

        if best_pts > 0:
            # Mild upper-bonus awareness: a typical player knows "three of each"
            # is the target, so with 3+ of a face they'll often take the matching
            # upper box even when a lower box pays a little more.
            face = max(range(6), key=lambda i: (counts[i], i))
            if counts[face] >= 3 and face in legal:
                if pts_of[face] >= best_pts - 8:
                    return face

            # otherwise greedy: most points now, tie-broken toward keeping the
            # boxes they're attached to (Yahtzee, Chance) for later.
            cands = [c for c, p in scored if p == best_pts]
            return max(cands, key=lambda c: self.SACRIFICE_ORDER.index(c)
                       if c in self.SACRIFICE_ORDER else 0)

        # forced to take a zero: give up the least-loved open box first
        for c in self.SACRIFICE_ORDER:
            if c in legal:
                return c
        return legal[0]


class HumanPlayer:
    def __init__(self, name: str = "You", advisor: OptimalPlayer | None = None):
        self.name = name
        self.advisor = advisor  # optional optimal player to show hints

    def choose_keep(self, card, counts, rerolls_left):
        faces = dice.roll_to_faces(counts)
        print(f"    Dice: {faces}   ({rerolls_left} reroll(s) left)")
        if self.advisor is not None:
            rec = dice.roll_to_faces(self.advisor.choose_keep(card, counts, rerolls_left))
            print(f"    (optimal hint: keep {rec if rec else 'nothing'})")
        while True:
            raw = input("    Keep which dice? faces e.g. '5 5 6', 'all', 'none': ").strip().lower()
            if raw in ("all", "a", "k"):
                return counts
            if raw in ("none", "n", "reroll", "r", ""):
                return tuple([0] * 6)
            try:
                wanted = [int(x) for x in raw.replace(",", " ").split()]
                if any(f < 1 or f > 6 for f in wanted):
                    raise ValueError
            except ValueError:
                print("    Please enter face values between 1 and 6.")
                continue
            keep = [0] * 6
            ok = True
            for f in wanted:
                if keep[f - 1] + 1 > counts[f - 1]:
                    print(f"    You don't have that many {f}s.")
                    ok = False
                    break
                keep[f - 1] += 1
            if ok:
                return tuple(keep)

    def choose_category(self, card, counts):
        legal = card.legal_categories(counts)
        print(f"    Final dice: {dice.roll_to_faces(counts)}")
        print("    Available categories:")
        rec = self.advisor.choose_category(card, counts) if self.advisor else None
        for c in legal:
            box, bonus = card.preview(c, counts)
            extra = f"  (+{bonus} Yahtzee bonus)" if bonus else ""
            star = "  <- optimal" if c == rec else ""
            print(f"      [{c:2d}] {sc.CATEGORY_NAMES[c]:<16} {box:3d} pts{extra}{star}")
        while True:
            raw = input("    Choose category number: ").strip()
            try:
                c = int(raw)
            except ValueError:
                print("    Enter a category number from the list.")
                continue
            if c in legal:
                return c
            print("    That category is not available for this roll.")
