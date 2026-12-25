"""Deck-to-wave clearance with the hull moved by a supplied heave.

Method from a legacy engineering workbook. Lengths are in m. The deck underside
and still water share one datum; the crest is measured above still water.

clearance = (deck + upward heave) - still water - crest

A positive upward heave raises the deck; pass a negative value for a downward
excursion. The air-gap arithmetic and the comparison with the supplied minimum
clearance reuse ``digitalmodel.asset_integrity.air_gap.calculate_air_gap``.
A crest of zero gives the deck height above still water.

Limits: the heave, crest and their phasing are supplied together as one
scenario; no phase, run-up, wave-structure interaction or worst-case search is
calculated. The required clearance is a caller criterion with no default.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import isfinite

from digitalmodel.asset_integrity.air_gap import (
    AirGapBasis,
    AirGapResult,
    Elevation,
    calculate_air_gap,
)


@dataclass(frozen=True)
class DeckClearanceInput:
    """Deck and still-water elevations on ``datum``; crest above still water."""

    deck_elevation_m: float
    still_water_elevation_m: float
    crest_height_m: float
    upward_heave_m: float
    required_clearance_m: float
    datum: str


def _finite(value: float, name: str) -> float:
    """Return ``value`` as float; refuse bool, non-numbers, non-finite and huge ints."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite number")
    try:
        number = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must be a finite number") from exc
    if not isfinite(number):
        raise ValueError(f"{name} must be a finite number")
    return number


def deck_clearance_with_heave(data: DeckClearanceInput) -> AirGapResult:
    """Return the air gap after moving the deck by the signed upward heave."""
    heave = _finite(data.upward_heave_m, "upward_heave_m")
    deck = _finite(data.deck_elevation_m, "deck_elevation_m")
    basis = AirGapBasis(
        Elevation(deck + heave, data.datum),
        Elevation(data.still_water_elevation_m, data.datum),
        data.crest_height_m,
        data.required_clearance_m,
    )
    return calculate_air_gap(basis, 0.0)
