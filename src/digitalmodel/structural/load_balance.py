# ABOUTME: Load-balance checks for lifted or supported structures: strip-mass totals, reaction vs load
# ABOUTME: balance (force and moment), and sling/support load-sharing reconciliation. Pure Python.

"""
Load balance checks
===================

Three checks that catch most bookkeeping errors in a lift or support analysis
before anyone looks at stresses:

1. ``strip_mass_summary`` - the masses of N non-overlapping strips of a model
   must add up to the whole-model mass, and their mass-weighted centre must
   match the whole-model centre of gravity.
2. ``reaction_balance`` - support reactions must balance the applied load
   (weight minus buoyancy plus applied forces) in force, and their centroid
   must sit under the load's centre (moment balance).
3. ``load_sharing`` - the loads read at one level of a load path (e.g. lifting
   beams) must match the loads at the next level (e.g. sling legs, taking only
   the vertical component of an inclined leg) and the applied load.

All functions are unit-agnostic; pass consistent units.

>>> s = strip_mass_summary([(1.0, 0.0), (3.0, 4.0)])
>>> s.total, s.cog
(4.0, 3.0)
>>> b = reaction_balance(applied=-100.0, reactions=[60.0, 40.0], applied_x=4.0, reaction_x=[0.0, 10.0])
>>> b.force_residual, round(b.moment_residual, 9)
(0.0, 0.0)
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import dataclass
from typing import Iterable, Sequence

from digitalmodel.common.validate import finite, in_range, non_negative


@dataclass(frozen=True)
class StripMassSummary:
    total: float
    cog: float
    n: int
    reference_total: float | None = None
    reference_cog: float | None = None

    @property
    def mass_error(self) -> float | None:
        return None if self.reference_total is None else self.total - self.reference_total

    @property
    def mass_error_pct(self) -> float | None:
        if self.reference_total in (None, 0):
            return None
        return 100.0 * (self.total - self.reference_total) / self.reference_total

    @property
    def cog_error(self) -> float | None:
        return None if self.reference_cog is None else self.cog - self.reference_cog


def _readings(name, values):
    # Iteration over encoded text or a mapping yields byte codes or keys.
    byte_view = isinstance(values, memoryview) and values.itemsize == 1
    if byte_view or isinstance(values, (str, bytes, bytearray, Mapping)):
        raise TypeError(f"{name} must be a sequence of numeric readings")
    return values


def strip_mass_summary(
    strips: Iterable[tuple[float, float]],
    reference_total: float | None = None,
    reference_cog: float | None = None,
) -> StripMassSummary:
    """Sum (mass, centre) pairs. Returns total, mass-weighted centre, and errors vs a reference."""
    if reference_total is not None:
        reference_total = non_negative("reference_total", reference_total)
    if reference_cog is not None:
        reference_cog = finite("reference_cog", reference_cog)
    pairs = []
    for strip in _readings("strips", strips):
        m, x = _readings("strip", strip)
        pairs.append((non_negative("strip mass", m), finite("strip centre", x)))
    if not pairs:
        raise ValueError("no strips")
    total = math.fsum(m for m, _ in pairs)
    if total == 0:
        raise ValueError("total mass is zero")
    cog = math.fsum(m * x for m, x in pairs) / total
    return StripMassSummary(total, cog, len(pairs), reference_total, reference_cog)


def within_print_precision(value: float, printed: float, significant: int = 5) -> bool:
    """True if ``value`` rounds to ``printed`` at the given significant figures (listings print ~5)."""
    if isinstance(significant, bool) or not isinstance(significant, int) or significant < 1:
        raise ValueError(f"significant must be a whole number >= 1, got {significant!r}")  # #5364
    value = finite("value", value)
    printed = finite("printed", printed)
    # The rounding interval changes at powers of ten. Round the reading itself.
    return float(format(value, f".{significant}g")) == printed


@dataclass(frozen=True)
class ReactionBalance:
    applied: float
    reaction_sum: float
    force_residual: float
    force_residual_pct: float
    applied_x: float | None
    reaction_centroid: float | None
    moment_residual: float | None

    def ok(self, force_tol_pct: float = 0.5, centroid_tol: float | None = None) -> bool:
        good = abs(self.force_residual_pct) <= non_negative("force_tol_pct", force_tol_pct)
        if centroid_tol is not None:
            centroid_tol = non_negative("centroid_tol", centroid_tol)
            if self.reaction_centroid is None or self.applied_x is None:
                return False
            good = good and abs(self.reaction_centroid - self.applied_x) <= centroid_tol
        return good


def reaction_balance(
    applied: float,
    reactions: Sequence[float],
    applied_x: float | None = None,
    reaction_x: Sequence[float] | None = None,
) -> ReactionBalance:
    """Compare the applied vertical load (negative = down) with the support reactions (positive = up).

    ``force_residual = applied + sum(reactions)``; zero means balance. With positions, the
    moment residual is taken about x = 0 and the reaction centroid is returned for comparison
    with ``applied_x`` (the centre of the applied load).
    """
    applied = finite("applied", applied)
    reactions = [finite("reaction", r) for r in _readings("reactions", reactions)]
    if not reactions:
        raise ValueError("no reactions")
    if applied_x is not None:
        applied_x = finite("applied_x", applied_x)
    rsum = math.fsum(reactions)
    resid = applied + rsum
    pct = 100.0 * resid / abs(applied) if applied else float("inf")
    centroid = mres = None
    if reaction_x is not None:
        _readings("reaction_x", reaction_x)
        if len(reaction_x) != len(reactions):
            raise ValueError("reaction_x and reactions differ in length")
        moment = math.fsum(r * finite("reaction_x", x) for r, x in zip(reactions, reaction_x))
        if rsum:
            centroid = moment / rsum
        if applied_x is not None:
            mres = applied * applied_x + moment
    return ReactionBalance(applied, rsum, resid, pct, applied_x, centroid, mres)


def vertical_component(tension: float, angle_from_vertical_deg: float) -> float:
    """Vertical share of nonnegative sling tension at a signed angle in [-180, 180] degrees."""
    tension = non_negative("tension", tension)
    angle_from_vertical_deg = in_range("angle_from_vertical_deg", angle_from_vertical_deg, -180, 180)
    return tension * math.cos(math.radians(angle_from_vertical_deg))


@dataclass(frozen=True)
class LoadSharing:
    level_a_total: float
    level_b_total: float
    applied: float | None
    a_minus_b: float
    a_minus_applied: float | None
    b_minus_applied: float | None
    shares_a: tuple[float, ...]


def load_sharing(
    level_a: Sequence[float],
    level_b: Sequence[float],
    applied: float | None = None,
) -> LoadSharing:
    """Reconcile two levels of one load path (magnitudes, same direction) and the applied load.

    ``shares_a`` is each level-a load as a fraction of the level-a total, useful to spot a
    member carrying far more or less than its neighbours.
    """
    level_a = [non_negative("level_a", v) for v in _readings("level_a", level_a)]
    level_b = [non_negative("level_b", v) for v in _readings("level_b", level_b)]
    if not level_b:
        raise ValueError("level_b needs at least one reading")
    if applied is not None:
        applied = non_negative("applied", applied)
    ta, tb = math.fsum(level_a), math.fsum(level_b)
    if not ta:
        raise ValueError("level_a needs a positive total for load shares")
    shares = tuple(v / ta for v in level_a)
    return LoadSharing(
        ta, tb, applied, ta - tb,
        None if applied is None else ta - applied,
        None if applied is None else tb - applied,
        shares,
    )


def explain_gap(gap: float, candidates: dict[str, float], tol: float) -> list[tuple[str, float]]:
    """Rank named candidate explanations (single terms and pairs) by how well they close ``gap``.

    Returns ``(label, residual)`` sorted by |residual|; only those within ``tol`` are kept.
    """
    gap = finite("gap", gap)
    tol = non_negative("tol", tol)
    items = [(k, finite(f"candidate {k}", v)) for k, v in candidates.items()]
    trials: list[tuple[str, float]] = [(k, gap - v) for k, v in items]
    for i in range(len(items)):
        for j in range(i + 1, len(items)):
            trials.append((f"{items[i][0]} + {items[j][0]}", gap - items[i][1] - items[j][1]))
    trials.sort(key=lambda t: abs(t[1]))
    return [t for t in trials if abs(t[1]) <= tol]
