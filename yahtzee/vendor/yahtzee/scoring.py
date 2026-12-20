"""Yahtzee scoring rules, including the upper-section bonus and the
Yahtzee joker / 100-point-bonus rules.

Category indices (bit positions in the scorecard mask):
    0..5  -> Ones, Twos, ... Sixes  (upper section)
    6     -> Three of a Kind
    7     -> Four of a Kind
    8     -> Full House
    9     -> Small Straight
    10    -> Large Straight
    11    -> Yahtzee
    12    -> Chance
"""

from __future__ import annotations

ONES, TWOS, THREES, FOURS, FIVES, SIXES = range(6)
THREE_KIND = 6
FOUR_KIND = 7
FULL_HOUSE = 8
SMALL_STRAIGHT = 9
LARGE_STRAIGHT = 10
YAHTZEE = 11
CHANCE = 12

NUM_CATEGORIES = 13
ALL_FILLED_MASK = (1 << NUM_CATEGORIES) - 1  # 8191

UPPER_CATEGORIES = tuple(range(6))
LOWER_CATEGORIES = tuple(range(6, 13))

CATEGORY_NAMES = [
    "Ones", "Twos", "Threes", "Fours", "Fives", "Sixes",
    "Three of a Kind", "Four of a Kind", "Full House",
    "Small Straight", "Large Straight", "Yahtzee", "Chance",
]

UPPER_BONUS_THRESHOLD = 63
UPPER_BONUS = 35
YAHTZEE_BONUS = 100


def is_yahtzee(counts: tuple[int, ...]) -> bool:
    return any(n == 5 for n in counts)


def _pip_sum(counts: tuple[int, ...]) -> int:
    return sum((i + 1) * n for i, n in enumerate(counts))


def _has_straight(counts: tuple[int, ...], length: int) -> bool:
    present = [n > 0 for n in counts]
    run = 0
    for p in present:
        run = run + 1 if p else 0
        if run >= length:
            return True
    return False


def raw_score(category: int, counts: tuple[int, ...]) -> int:
    """Base score for a category ignoring joker rules and bonuses."""
    if category < 6:  # upper section
        face = category + 1
        return face * counts[category]
    if category == THREE_KIND:
        return _pip_sum(counts) if max(counts) >= 3 else 0
    if category == FOUR_KIND:
        return _pip_sum(counts) if max(counts) >= 4 else 0
    if category == FULL_HOUSE:
        c = sorted(counts, reverse=True)
        return 25 if (c[0] == 3 and c[1] == 2) else 0
    if category == SMALL_STRAIGHT:
        return 30 if _has_straight(counts, 4) else 0
    if category == LARGE_STRAIGHT:
        return 40 if _has_straight(counts, 5) else 0
    if category == YAHTZEE:
        return 50 if is_yahtzee(counts) else 0
    if category == CHANCE:
        return _pip_sum(counts)
    raise ValueError(category)


def joker_placement(mask: int, counts: tuple[int, ...]) -> bool:
    """True when the Yahtzee Joker *placement* rules apply for this roll:

    the dice are a Yahtzee and the Yahtzee box is already filled. This holds
    whether that box was filled with 50 or 0 -- it governs forced placement and
    full-credit scoring. The separate +100 bonus additionally requires the box
    to show 50 (see ``bonus_eligible``).
    """
    return is_yahtzee(counts) and (mask >> YAHTZEE) & 1 == 1


def legal_categories(mask: int, yahtzee_flag: bool, counts: tuple[int, ...]) -> list[int]:
    """Which open categories may be chosen for this roll.

    Normally: any open box. Under the Joker placement rule, Yahtzee's
    forced-placement restricts the choice:
      * if the matching upper box is open -> must use it;
      * else if any lower box is open      -> choose among open lower boxes;
      * else                               -> must zero an open upper box.

    (``yahtzee_flag`` is accepted for a uniform call signature but does not
    affect legality -- only the bonus.)
    """
    open_boxes = [c for c in range(NUM_CATEGORIES) if not (mask >> c) & 1]
    if not joker_placement(mask, counts):
        return open_boxes

    face = counts.index(5)  # 0-based face index of the Yahtzee
    upper_box = face  # category index of that upper box
    if upper_box in open_boxes:
        return [upper_box]
    lower_open = [c for c in open_boxes if c in LOWER_CATEGORIES]
    if lower_open:
        return lower_open
    return open_boxes  # only upper boxes left -> forced to zero one


def score_move(
    category: int,
    counts: tuple[int, ...],
    mask: int,
    yahtzee_flag: bool,
) -> int:
    """Points scored for placing this roll in ``category`` (including joker
    full-credit and the +100 Yahtzee bonus, but NOT the upper 35 bonus which
    is handled at the scorecard level)."""
    joker = joker_placement(mask, counts)
    bonus = YAHTZEE_BONUS if (joker and yahtzee_flag) else 0

    if joker and category in (FULL_HOUSE, SMALL_STRAIGHT, LARGE_STRAIGHT):
        # joker grants full credit for these even though 5-of-a-kind wouldn't
        # normally qualify.
        base = {FULL_HOUSE: 25, SMALL_STRAIGHT: 30, LARGE_STRAIGHT: 40}[category]
        return base + bonus

    return raw_score(category, counts) + bonus
