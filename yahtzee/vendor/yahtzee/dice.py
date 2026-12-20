"""Dice combinatorics for Yahtzee.

Everything here is state-independent, so we compute it once and reuse it for
both the DP solver and live play.

Core objects
------------
* ROLLS       - the 252 distinct outcomes of 5 dice, each stored as a
                6-tuple of face counts ``(n1, n2, n3, n4, n5, n6)`` summing to 5.
* KEEPS       - the 462 distinct multisets you can *hold* between rolls
                (counts summing to 0..5).
* ROLL_PROB   - probability of each of the 252 rolls when throwing 5 fresh dice.
* T           - reroll transition matrix, shape (len(KEEPS), len(ROLLS)).
                ``T[k, r]`` = P(ending on roll ``r`` | you keep multiset ``k``
                and reroll the remaining dice).
* SUBSET_KEEP / SUBSET_ROLL - flattened (roll, keep) index pairs where ``keep``
                is a sub-multiset of ``roll`` (i.e. a legal thing to hold from
                that roll). Used for the "best keep" max steps.
"""

from __future__ import annotations

from functools import lru_cache
from itertools import combinations_with_replacement
from math import factorial

import numpy as np

FACES = 6
NUM_DICE = 5


def _counts_of(faces: tuple[int, ...]) -> tuple[int, ...]:
    c = [0] * FACES
    for f in faces:
        c[f - 1] += 1
    return tuple(c)


def _enumerate_counts(n: int) -> list[tuple[int, ...]]:
    """All face-count tuples for a multiset of exactly ``n`` dice."""
    out = []
    for combo in combinations_with_replacement(range(1, FACES + 1), n):
        out.append(_counts_of(combo))
    return out


# --- the 252 full rolls and the 462 keep multisets -------------------------
ROLLS: list[tuple[int, ...]] = _enumerate_counts(NUM_DICE)
ROLL_INDEX: dict[tuple[int, ...], int] = {c: i for i, c in enumerate(ROLLS)}

KEEPS: list[tuple[int, ...]] = []
for _n in range(NUM_DICE + 1):
    KEEPS.extend(_enumerate_counts(_n))
KEEP_INDEX: dict[tuple[int, ...], int] = {c: i for i, c in enumerate(KEEPS)}

NUM_ROLLS = len(ROLLS)   # 252
NUM_KEEPS = len(KEEPS)   # 462


def _multinomial_prob(added: tuple[int, ...]) -> float:
    """P of rolling this exact face-count vector with ``sum(added)`` dice."""
    d = sum(added)
    if d == 0:
        return 1.0
    ways = factorial(d)
    for a in added:
        ways //= factorial(a)
    return ways / (FACES ** d)


# probability of each initial 5-die roll
ROLL_PROB = np.array([_multinomial_prob(c) for c in ROLLS], dtype=np.float64)
assert abs(ROLL_PROB.sum() - 1.0) < 1e-12


def _build_transition() -> np.ndarray:
    """T[k, r] = P(land on roll r | keep multiset k, reroll the rest)."""
    T = np.zeros((NUM_KEEPS, NUM_ROLLS), dtype=np.float64)
    for k, keep in enumerate(KEEPS):
        n_keep = sum(keep)
        n_reroll = NUM_DICE - n_keep
        # each reachable roll r must contain `keep`; the extra dice are `added`.
        for added in _enumerate_counts(n_reroll):
            roll = tuple(keep[i] + added[i] for i in range(FACES))
            T[k, ROLL_INDEX[roll]] += _multinomial_prob(added)
    return T


T = _build_transition()
# every keep-state's row is a probability distribution over rolls
assert np.allclose(T.sum(axis=1), 1.0)


def _build_subset_pairs() -> tuple[np.ndarray, np.ndarray]:
    """All (roll, keep) pairs where keep is a sub-multiset of roll."""
    roll_ids: list[int] = []
    keep_ids: list[int] = []
    for r, roll in enumerate(ROLLS):
        # iterate keep-states that fit inside this roll
        for k, keep in enumerate(KEEPS):
            if all(keep[i] <= roll[i] for i in range(FACES)):
                roll_ids.append(r)
                keep_ids.append(k)
    return np.array(roll_ids, dtype=np.int64), np.array(keep_ids, dtype=np.int64)


SUBSET_ROLL, SUBSET_KEEP = _build_subset_pairs()


@lru_cache(maxsize=None)
def keeps_of_roll(roll_index: int) -> list[int]:
    """Keep-state indices that are legal holds for the given roll."""
    roll = ROLLS[roll_index]
    return [
        k for k, keep in enumerate(KEEPS)
        if all(keep[i] <= roll[i] for i in range(FACES))
    ]


@lru_cache(maxsize=None)
def keeps_array(roll_index: int) -> "np.ndarray":
    """Same as ``keeps_of_roll`` but as an int array, for fast numpy indexing."""
    return np.array(keeps_of_roll(roll_index), dtype=np.int64)


def roll_to_faces(counts: tuple[int, ...]) -> list[int]:
    """Turn a face-count tuple into a sorted list of die faces, e.g. (0,2,0,0,1,0)->[2,2,5]."""
    faces: list[int] = []
    for i, n in enumerate(counts):
        faces.extend([i + 1] * n)
    return faces


def faces_to_counts(faces) -> tuple[int, ...]:
    return _counts_of(tuple(faces))
