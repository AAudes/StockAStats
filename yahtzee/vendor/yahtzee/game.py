"""Yahtzee game engine: a scorecard and the rules for applying moves.

This tracks the *real* game state (actual points, not the capped values the
solver uses internally). It exposes the reduced ``(mask, upper_capped, flag)``
state so the optimal player can consult the solved value table.
"""

from __future__ import annotations

from dataclasses import dataclass, field

from . import scoring as sc


@dataclass
class Scorecard:
    boxes: dict[int, int] = field(default_factory=dict)  # category -> recorded box points
    yahtzee_bonus: int = 0                                # accumulated +100 bonuses
    eligible: bool = False                                # Yahtzee box holds a scoring 50

    # --- queries -----------------------------------------------------------
    @property
    def mask(self) -> int:
        m = 0
        for c in self.boxes:
            m |= 1 << c
        return m

    def is_filled(self, category: int) -> bool:
        return category in self.boxes

    def open_categories(self) -> list[int]:
        return [c for c in range(sc.NUM_CATEGORIES) if c not in self.boxes]

    def is_complete(self) -> bool:
        return len(self.boxes) == sc.NUM_CATEGORIES

    def upper_subtotal(self) -> int:
        return sum(v for c, v in self.boxes.items() if c in sc.UPPER_CATEGORIES)

    def upper_capped(self) -> int:
        return min(sc.UPPER_BONUS_THRESHOLD, self.upper_subtotal())

    @property
    def flag(self) -> int:
        return 1 if self.eligible else 0

    def upper_bonus(self) -> int:
        return sc.UPPER_BONUS if self.upper_subtotal() >= sc.UPPER_BONUS_THRESHOLD else 0

    def total(self) -> int:
        return sum(self.boxes.values()) + self.upper_bonus() + self.yahtzee_bonus

    def state(self) -> tuple[int, int, int]:
        """Reduced solver state (mask, upper_capped, flag)."""
        return self.mask, self.upper_capped(), self.flag

    # --- legality & moves --------------------------------------------------
    def legal_categories(self, counts: tuple[int, ...]) -> list[int]:
        return sc.legal_categories(self.mask, self.eligible, counts)

    def preview(self, category: int, counts: tuple[int, ...]) -> tuple[int, int]:
        """Return (box_points, bonus_points) that applying this move would add,
        without mutating the card."""
        joker = sc.joker_placement(self.mask, counts)
        bonus = sc.YAHTZEE_BONUS if (joker and self.eligible) else 0
        box_points = sc.score_move(category, counts, self.mask, self.eligible) - bonus
        return box_points, bonus

    def apply(self, category: int, counts: tuple[int, ...]) -> tuple[int, int]:
        """Record ``counts`` in ``category``. Returns (box_points, bonus_points).
        Raises ValueError if the category is not a legal choice for this roll."""
        if category in self.boxes:
            raise ValueError(f"Category {sc.CATEGORY_NAMES[category]} already filled")
        if category not in self.legal_categories(counts):
            raise ValueError(
                f"{sc.CATEGORY_NAMES[category]} is not a legal placement for this roll "
                "(Yahtzee Joker rule)"
            )

        box_points, bonus = self.preview(category, counts)
        self.boxes[category] = box_points
        self.yahtzee_bonus += bonus
        if category == sc.YAHTZEE and sc.is_yahtzee(counts):
            self.eligible = True
        return box_points, bonus
