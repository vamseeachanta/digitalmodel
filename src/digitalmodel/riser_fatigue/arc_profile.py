"""Fatigue damage along the riser arc length with the critical location (#810).

Runs :func:`~digitalmodel.riser_fatigue.touchdown.assess_touchdown_fatigue`
at each supplied station and returns the stations sorted by arc position,
the governing station of each location class present, and the overall
critical station. No S-N or Miner math is done here.

Governing means the largest DFF usage factor (design-life damage x DFF),
so stations with different DFFs are compared on the same basis. On a tie
the station nearer the hang-off (smaller arc position) governs.

The profile holds results at the assessed stations only; nothing is
interpolated between them.
"""

from __future__ import annotations

from dataclasses import dataclass

import pandas as pd

from digitalmodel.common import validate
from digitalmodel.riser_fatigue.touchdown import (
    TouchdownFatigueInput,
    TouchdownFatigueResult,
    assess_touchdown_fatigue,
)

__all__ = [
    "LOCATION_CLASSES",
    "ArcStation",
    "StationResult",
    "ArcFatigueProfile",
    "assess_arc_profile",
]

#: Location classes for SCR (hang-off, TDZ) and SLWR (adds sag and hog bends).
LOCATION_CLASSES = ("hang_off", "sag_bend", "hog_bend", "touchdown_zone", "other")


@dataclass(frozen=True)
class ArcStation:
    """One assessed station.

    ``arc_position_m`` is the arc length from the hang-off (m), finite and
    non-negative. ``location`` is one of :data:`LOCATION_CLASSES`.
    """

    station_id: str
    arc_position_m: float
    location: str
    fatigue_input: TouchdownFatigueInput


@dataclass(frozen=True)
class StationResult:
    """Fatigue result of one station."""

    station_id: str
    arc_position_m: float
    location: str
    result: TouchdownFatigueResult


@dataclass(frozen=True)
class ArcFatigueProfile:
    """Damage and life along the arc, with the critical location."""

    stations: tuple[StationResult, ...]
    governing: dict[str, StationResult]
    critical: StationResult

    @property
    def screening_status(self) -> str:
        """``"pass"`` when every station passes its DFF check, else ``"fail"``."""
        return "pass" if self.critical.result.pass_fail == "PASS" else "fail"

    def profile_frame(self) -> pd.DataFrame:
        """One row per station, sorted by arc position."""
        return pd.DataFrame([_row(s) for s in self.stations])

    def summary_frame(self) -> pd.DataFrame:
        """Governing station per location class, then the overall critical row."""
        rows = [
            {"governs": loc, **_row(s)} for loc, s in self.governing.items()
        ]
        rows.append({"governs": "overall", **_row(self.critical)})
        return pd.DataFrame(rows)


def _row(s: StationResult) -> dict:
    r = s.result
    return {
        "station_id": s.station_id,
        "arc_position_m": s.arc_position_m,
        "location": s.location,
        "annual_damage": r.annual_damage,
        "design_life_damage": r.design_life_damage,
        "fatigue_life_years": r.fatigue_life_years,
        "usage_factor": r.usage_factor,
        "pass_fail": r.pass_fail,
        "sn_class": r.sn_class,
        "environment": r.environment,
        "scf": r.scf,
        "dff": r.dff,
        "standard": r.standard,
    }


def _text(name: str, value: object) -> str:
    if not isinstance(value, str) or not value.strip():
        raise TypeError(f"{name} must be non-empty text, got {value!r}")
    return value.strip()


def assess_arc_profile(stations: list[ArcStation]) -> ArcFatigueProfile:
    """Assess every station and pick the governing and critical stations.

    Accepted input: a non-empty list or tuple of :class:`ArcStation`, with
    unique non-empty text ids, a finite non-negative real ``arc_position_m``
    (Python or NumPy int or float) and a ``location`` in
    :data:`LOCATION_CLASSES`. Booleans, NaN, inf, None, text, complex, dates
    and timedeltas as the arc position raise; each station's fatigue input
    is checked by :func:`assess_touchdown_fatigue`.
    """
    if not isinstance(stations, (list, tuple)) or not stations:
        raise ValueError("stations must be a non-empty list of ArcStation")
    seen: set[str] = set()
    results: list[StationResult] = []
    for item in stations:
        if not isinstance(item, ArcStation):
            raise TypeError(f"each station must be an ArcStation, got {item!r}")
        sid = _text("station_id", item.station_id)
        if sid in seen:
            raise ValueError(f"duplicate station_id {sid!r}")
        seen.add(sid)
        arc = validate.non_negative(f"{sid} arc_position_m", item.arc_position_m)
        loc = _text(f"{sid} location", item.location)
        if loc not in LOCATION_CLASSES:
            raise ValueError(f"{sid} location {loc!r} is not one of {LOCATION_CLASSES}")
        if not isinstance(item.fatigue_input, TouchdownFatigueInput):
            raise TypeError(f"{sid} fatigue_input must be a TouchdownFatigueInput")
        results.append(
            StationResult(sid, arc, loc, assess_touchdown_fatigue(item.fatigue_input))
        )
    results.sort(key=lambda s: s.arc_position_m)  # stable: equal arcs keep order

    def worst(group: list[StationResult]) -> StationResult:
        # max() keeps the first of equal values, i.e. the smaller arc position.
        return max(group, key=lambda s: s.result.usage_factor)

    governing = {
        loc: worst([s for s in results if s.location == loc])
        for loc in LOCATION_CLASSES
        if any(s.location == loc for s in results)
    }
    return ArcFatigueProfile(tuple(results), governing, worst(results))
