"""Heave natural period with riser tensioner stiffness, and deck air gap (#7739).

Screening port of a legacy dry-tree semisubmersible riser workbook.

Method::

    k_wp     = gamma_w * A_col * n_columns           (waterplane heave stiffness)
    T        = T0 / sqrt(1 + n_r * k_r / k_wp)       (riser stiffness in parallel)
    heave_up = RAO_heave * H_max / 2                 (workbook RAO_heave = 0.5)
    air_gap  = (deck - draft) + heave_up - crest

The period follows from a single-degree-of-freedom oscillator, omega = sqrt(k/m)
and T = 2 pi sqrt(m/k) (OpenStax, University Physics Volume 1, section 15.1,
Eqs. 15.9 and 15.10 assumed pending verification). With the riser springs
in parallel with the waterplane and the mass unchanged,
T/T0 = sqrt(k_wp / (k_wp + n_r k_r)).

Both k_wp and k_r use the same stiffness unit, lbf/ft in the workbook.
Specific weight times column area gives (lbf/ft^3) * ft^2 = lbf/ft.
The mass is held constant: added mass and riser mass changes are not modelled.
"""

from __future__ import annotations

import math
from fractions import Fraction

from digitalmodel.common.validate import finite, non_negative, positive

__all__ = [
    "WORKBOOK_HEAVE_RAO",
    "waterplane_heave_stiffness",
    "heave_period_with_risers",
    "deck_air_gap",
]

# Heave response per unit wave amplitude assumed by the workbook (#7739).
WORKBOOK_HEAVE_RAO = 0.5


def _count(name: str, value: object, minimum: int) -> int:
    if isinstance(value, bool) or not isinstance(value, int) or value < minimum:
        raise ValueError(f"{name} must be an integer >= {minimum}, got {value!r}")
    return value


def waterplane_heave_stiffness(
    gamma_w: float, column_waterplane_area: float, n_columns: int
) -> float:
    """Waterplane heave stiffness ``k_wp = gamma_w * A_col * n_columns``.

    Units are those of ``gamma_w * area`` (for example N/m or lbf/ft).
    """
    g = positive("gamma_w", gamma_w)
    a = positive("column_waterplane_area", column_waterplane_area)
    return g * a * _count("n_columns", n_columns, 1)


def heave_period_with_risers(
    T0: float, k_wp: float, k_riser: float, n_risers: int
) -> float:
    """Heave natural period, s, with ``n_risers`` tensioner springs added.

    ``T = T0 / sqrt(1 + n_risers * k_riser / k_wp)``; ``k_riser`` and ``k_wp``
    in the same units. ``n_risers = 0`` returns ``T0``.
    """
    t0 = positive("T0", T0)
    kwp = positive("k_wp", k_wp)
    kr = positive("k_riser", k_riser)
    n = _count("n_risers", n_risers, 0)
    return t0 / math.sqrt(1.0 + n * kr / kwp)


def deck_air_gap(
    deck_elevation: float,
    draft: float,
    H_max: float,
    crest: float,
    heave_rao: float = WORKBOOK_HEAVE_RAO,
) -> dict:
    """Deck air gap in the design wave, workbook sign convention.

    ``deck_elevation`` is measured from the keel, so ``deck - draft`` is the
    still-water air gap. The hull heave-up ``heave_rao * H_max / 2`` raises
    the deck; ``crest`` is the wave crest elevation above still water. A
    negative ``air_gap`` means wave impact on the deck. Lengths in one unit.

    All inputs are finite real scalars converted to floats. Only
    ``deck_elevation`` may be negative. The response is dimensionless.
    The returned ``impact`` flag uses the exact gap of those floats before
    ``heave_up`` and ``air_gap`` are rounded separately.
    """
    deck = finite("deck_elevation", deck_elevation)
    d = non_negative("draft", draft)
    h = non_negative("H_max", H_max)
    c = non_negative("crest", crest)
    rao = non_negative("heave_rao", heave_rao)
    # Near contact, rounding the product first can erase the entire gap.
    heave_up = Fraction(rao) * Fraction(h) / 2
    gap = Fraction(deck) - Fraction(d) + heave_up - Fraction(c)
    return {
        "heave_up": finite("heave_up", heave_up),
        "air_gap": finite("air_gap", gap),
        "impact": gap < 0,
    }
