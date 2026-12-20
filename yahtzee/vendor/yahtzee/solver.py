"""Optimal Yahtzee solver.

Dynamic programming exactly as described in the video: start at the end of the
game and work backwards, at every position choosing the action (which dice to
reroll, which box to fill) that maximises the *expected* remaining score.

State (the reduced state from the video):
    mask          - 13-bit set of already-filled categories
    upper_capped  - upper-section running total, capped at 63 (that's all that
                    matters for the 35-point bonus)
    yahtzee_flag  - are we still eligible for future 100-point Yahtzee bonuses
                    (i.e. was the Yahtzee box filled with a scoring 50)?

Value table ``EV`` has shape (8192, 64, 2): the expected additional score from
the *start of a turn* in that state, under optimal play. ``EV[0, 0, 0]`` is the
optimal expected score for a whole game (~254.59).

We process masks from most-filled to least-filled and, for each mask, evaluate
all 64*2 = 128 (upper, flag) columns simultaneously with numpy for speed.
"""

from __future__ import annotations

import os
import time

import numpy as np

from . import scoring as sc
from .dice import (
    NUM_ROLLS,
    ROLL_PROB,
    ROLLS,
    SUBSET_KEEP,
    SUBSET_ROLL,
    T,
)

_CACHE_PATH = os.path.join(os.path.dirname(__file__), "ev_table.npy")

NUM_COLS = 128  # 64 upper values * 2 flag values
_COL_UPPER = np.repeat(np.arange(64), 2)      # upper value for each column
_COL_FLAG = np.tile(np.arange(2), 64)          # flag for each column

# Precompute base (non-joker) score of every category for every roll.
RAW = np.zeros((sc.NUM_CATEGORIES, NUM_ROLLS), dtype=np.float64)
for _c in range(sc.NUM_CATEGORIES):
    for _r, _counts in enumerate(ROLLS):
        RAW[_c, _r] = sc.raw_score(_c, _counts)

_IS_YAHTZEE = np.array([sc.is_yahtzee(c) for c in ROLLS])
_YAHTZEE_ROLL_IDS = np.nonzero(_IS_YAHTZEE)[0]


def _seg_max(per_keep: np.ndarray) -> np.ndarray:
    """Given values over keep-states (NUM_KEEPS, C), return the best achievable
    value per roll (NUM_ROLLS, C): for each roll, the max over keep-states that
    are legal holds of that roll."""
    out = np.full((NUM_ROLLS, per_keep.shape[1]), -np.inf, dtype=np.float64)
    np.maximum.at(out, SUBSET_ROLL, per_keep[SUBSET_KEEP])
    return out


def _terminal_values(mask: int, EV: np.ndarray) -> np.ndarray:
    """Value of *ending the turn* on each roll, for all 128 columns.

    V[r, col] = max over legal categories c of
                (points for placing roll r in c) + EV[successor].
    Returns shape (NUM_ROLLS, 128).
    """
    EV_flat = EV.reshape(8192, NUM_COLS)
    open_cats = [c for c in range(sc.NUM_CATEGORIES) if not (mask >> c) & 1]

    V = np.full((NUM_ROLLS, NUM_COLS), -np.inf, dtype=np.float64)

    for c in open_cats:
        succ_mask = mask | (1 << c)

        if c in sc.UPPER_CATEGORIES:
            # successor upper score changes; may earn the 35 bonus on crossing.
            # Fully vectorised over (upper_value, roll, flag).
            succ = EV[succ_mask]                                    # (64, 2)
            delta = RAW[c]                                          # (252,)
            up = np.arange(64)[:, None]                             # (64, 1)
            new_up = np.minimum(63, up + delta[None, :]).astype(np.int64)   # (64,252)
            gathered = succ[new_up]                                 # (64,252,2)
            bonus = np.where((new_up == 63) & (up < 63), float(sc.UPPER_BONUS), 0.0)
            val = delta[None, :, None] + gathered + bonus[:, :, None]       # (64,252,2)
            cand = val.transpose(1, 0, 2).reshape(NUM_ROLLS, NUM_COLS)
            np.maximum(V, cand, out=V)

        elif c == sc.YAHTZEE:
            # filling the Yahtzee box: a real Yahtzee scores 50 and turns the
            # bonus flag on for the successor state.
            succ_flag_kept = EV.reshape(8192, NUM_COLS)[succ_mask]  # flag unchanged
            succ_flag_on = EV[succ_mask][:, 1]                      # (64,) flag forced 1
            base = RAW[c]                                           # 50 on yahtzees else 0
            cand = base[:, None] + succ_flag_kept[None, :]
            # override the 6 Yahtzee rolls: successor flag becomes 1
            on_cols = succ_flag_on[_COL_UPPER]                      # (128,)
            for r in _YAHTZEE_ROLL_IDS:
                cand[r] = 50.0 + on_cols
            np.maximum(V, cand, out=V)

        else:
            # other lower categories: successor upper & flag unchanged.
            succ_cols = EV_flat[succ_mask]                          # (128,)
            cand = RAW[c][:, None] + succ_cols[None, :]
            np.maximum(V, cand, out=V)

    # ---- joker patch --------------------------------------------------------
    # Whenever the Yahtzee box is already filled, an extra Yahtzee triggers the
    # forced-placement + full-credit rules. This applies for BOTH flag values;
    # the flag only decides whether the +100 bonus is added. We recompute these
    # (roll, column) cells exactly and overwrite the generic values above.
    if (mask >> sc.YAHTZEE) & 1:
        up_range = np.arange(64)
        for r in _YAHTZEE_ROLL_IDS:
            counts = ROLLS[r]
            legal = sc.legal_categories(mask, True, counts)
            for flag in (0, 1):
                best = np.full(64, -np.inf, dtype=np.float64)
                for c in legal:
                    pts = sc.score_move(c, counts, mask, bool(flag))
                    succ_mask = mask | (1 << c)
                    if c in sc.UPPER_CATEGORIES:
                        delta = int(RAW[c, r])
                        new_up = np.minimum(63, up_range + delta)
                        gathered = EV[succ_mask][new_up, flag]
                        bonus = np.where((new_up == 63) & (up_range < 63),
                                         sc.UPPER_BONUS, 0.0)
                        val = pts + bonus + gathered
                    else:
                        # lower box (never Yahtzee itself -- it's filled);
                        # successor flag unchanged.
                        val = pts + EV[succ_mask][up_range, flag]
                    best = np.maximum(best, val)
                V[r, up_range * 2 + flag] = best

    return V


def _turn_value(mask: int, EV: np.ndarray) -> np.ndarray:
    """Expected optimal score from the start of a turn in ``mask`` (all 128
    columns), i.e. two reroll decisions followed by a category choice."""
    V = _terminal_values(mask, EV)              # (252, 128) final-roll values
    keep_before_last = T @ V                    # (462, 128)
    after_second_roll = _seg_max(keep_before_last)   # (252, 128)
    keep_before_first = T @ after_second_roll   # (462, 128)
    after_first_roll = _seg_max(keep_before_first)   # (252, 128)
    return ROLL_PROB @ after_first_roll         # (128,)


def solve(verbose: bool = True) -> np.ndarray:
    """Compute (and cache) the full expected-value table."""
    EV = np.zeros((8192, 64, 2), dtype=np.float64)

    masks_by_popcount: list[list[int]] = [[] for _ in range(14)]
    for m in range(8192):
        masks_by_popcount[bin(m).count("1")].append(m)

    start = time.time()
    # popcount 13 (full board) already 0. Process 12 down to 0.
    with np.errstate(all="ignore"):  # BLAS matmul raises spurious FPE flags
        for pc in range(12, -1, -1):
            for mask in masks_by_popcount[pc]:
                EV[mask] = _turn_value(mask, EV).reshape(64, 2)
            if verbose:
                print(f"  popcount {pc:2d}: {len(masks_by_popcount[pc]):4d} masks "
                      f"done ({time.time() - start:5.1f}s)")

    if verbose:
        print(f"Optimal expected score EV[empty] = {EV[0, 0, 0]:.4f}")
    return EV


def load_or_solve(verbose: bool = True) -> np.ndarray:
    if os.path.exists(_CACHE_PATH):
        return np.load(_CACHE_PATH)
    EV = solve(verbose=verbose)
    np.save(_CACHE_PATH, EV)
    return EV


# --- helpers shared with live play -----------------------------------------

def category_value(
    mask: int,
    upper_capped: int,
    flag: int,
    counts: tuple[int, ...],
    category: int,
    EV: np.ndarray,
) -> float:
    """Expected total value of placing ``counts`` in ``category`` from this
    state: immediate points (box + any +100 Yahtzee bonus + upper 35 on
    crossing) plus the optimal expected score of the resulting state.

    Mirrors exactly the per-category candidate used inside the DP, so the
    player's choices are the DP-optimal ones.
    """
    pts = sc.score_move(category, counts, mask, bool(flag))
    succ_mask = mask | (1 << category)

    if category in sc.UPPER_CATEGORIES:
        delta = sc.raw_score(category, counts)
        new_up = min(63, upper_capped + delta)
        bonus = sc.UPPER_BONUS if (new_up == 63 and upper_capped < 63) else 0
        return pts + bonus + float(EV[succ_mask, new_up, flag])

    succ_flag = flag
    if category == sc.YAHTZEE and sc.is_yahtzee(counts):
        succ_flag = 1
    return pts + float(EV[succ_mask, min(63, upper_capped), succ_flag])


def terminal_value_column(mask: int, upper_capped: int, flag: int, EV: np.ndarray) -> np.ndarray:
    """Length-252 vector: best end-of-turn value for each possible final roll
    in the given state."""
    return _terminal_values(mask, EV)[:, upper_capped * 2 + flag].copy()


def keep_values(term_col: np.ndarray, rerolls_left: int) -> np.ndarray:
    """Value of each of the 462 keep-multisets given ``rerolls_left`` rerolls
    remaining after the hold (1 or 2), for the current state's terminal column."""
    with np.errstate(all="ignore"):
        keep_val_last = T @ term_col                       # value if 1 reroll left
        if rerolls_left == 1:
            return keep_val_last
        after_second = _seg_max(keep_val_last[:, None])[:, 0]
        return T @ after_second                            # value if 2 rerolls left


# --- fast play-time policy cache -------------------------------------------
# During simulation the same (mask, upper, flag) recurs constantly, and the
# expensive part (the terminal-value table) depends only on the state, not on
# the dice. Cache the two keep-value vectors per state.
_POLICY_CACHE: dict[tuple[int, int, int], tuple[np.ndarray, np.ndarray]] = {}
_POLICY_CACHE_LIMIT = 60000


def turn_policy(mask: int, upper_capped: int, flag: int, EV: np.ndarray):
    """Return (keep_values_2rerolls, keep_values_1reroll) for this state."""
    key = (mask, upper_capped, flag)
    hit = _POLICY_CACHE.get(key)
    if hit is not None:
        return hit
    term = _terminal_values(mask, EV)[:, upper_capped * 2 + flag]
    with np.errstate(all="ignore"):
        kv1 = T @ term
        after_second = _seg_max(kv1[:, None])[:, 0]
        kv2 = T @ after_second
    if len(_POLICY_CACHE) >= _POLICY_CACHE_LIMIT:
        _POLICY_CACHE.clear()
    _POLICY_CACHE[key] = (kv2, kv1)
    return kv2, kv1


if __name__ == "__main__":
    ev = solve(verbose=True)
    np.save(_CACHE_PATH, ev)
    print(f"Saved table to {_CACHE_PATH}")
    print(f"Optimal expected score: {ev[0, 0, 0]:.4f}")
