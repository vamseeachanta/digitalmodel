"""ASOG table helper and position-reference independence check (#3832).

An activity-specific operating guideline (ASOG) sets, for each monitored
parameter, the value at which the status moves from green to advisory, yellow
and red, and the action required at each status. The limits and actions are
the operator's, set for the vessel and the activity; none is assumed here.
This module evaluates readings against a table and reports the governing
status. It also flags position references that share a failure mode, since
references counted as redundant must not fail together.
"""

from __future__ import annotations

import math
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass
from itertools import combinations

__all__ = [
    "STATUSES",
    "AsogLimit",
    "AsogResult",
    "PositionReference",
    "evaluate_asog",
    "shared_failure_modes",
]

STATUSES = ("green", "advisory", "yellow", "red")


@dataclass(frozen=True)
class AsogLimit:
    """Thresholds for one parameter.

    With ``rising=True`` a reading at or above ``advisory`` is advisory, at or
    above ``yellow`` is yellow and at or above ``red`` is red (wind speed,
    position error, thruster use, power use). With ``rising=False`` the
    comparison is reversed (for example the number of position references
    or generators on line). ``actions`` maps a status to the required action.
    """

    parameter: str
    unit: str
    advisory: float
    yellow: float
    red: float
    actions: Mapping[str, str]
    rising: bool = True

    def __post_init__(self) -> None:
        if not isinstance(self.rising, bool):
            raise ValueError("rising must be boolean")
        values = (self.advisory, self.yellow, self.red)
        if any(isinstance(v, bool) or not math.isfinite(v) for v in values):
            raise ValueError(f"{self.parameter}: thresholds must be finite")
        ordered = values if self.rising else values[::-1]
        if not ordered[0] <= ordered[1] <= ordered[2]:
            raise ValueError(f"{self.parameter}: thresholds must be ordered advisory, yellow, red")
        unknown = set(self.actions) - set(STATUSES)
        if unknown:
            raise ValueError(f"{self.parameter}: unknown status in actions: {sorted(unknown)}")
        missing = set(STATUSES[1:]) - set(self.actions)
        if missing:
            raise ValueError(f"{self.parameter}: no action for {sorted(missing)}")

    def status(self, reading: float) -> str:
        if isinstance(reading, bool) or not math.isfinite(reading):
            raise ValueError(f"{self.parameter}: reading must be finite")
        sign = 1.0 if self.rising else -1.0
        level = "green"
        for name, threshold in zip(STATUSES[1:], (self.advisory, self.yellow, self.red)):
            if sign * reading >= sign * threshold:
                level = name
        return level


@dataclass(frozen=True)
class AsogResult:
    """Status per parameter and the governing (worst) status."""

    rows: tuple[tuple[str, float, str, str, str], ...]  # parameter, reading, unit, status, action
    status: str
    governing: tuple[str, ...]


def evaluate_asog(limits: Sequence[AsogLimit], readings: Mapping[str, float]) -> AsogResult:
    """Evaluate every limit; a limit without a reading is an error."""
    names = [lim.parameter for lim in limits]
    if not limits or len(set(names)) != len(names):
        raise ValueError("limits must be non-empty with unique parameters")
    missing = set(names) - set(readings)
    if missing:
        raise ValueError(f"no reading for {sorted(missing)}")
    rows = []
    for lim in limits:
        value = readings[lim.parameter]
        status = lim.status(value)
        rows.append((lim.parameter, float(value), lim.unit, status, lim.actions.get(status, "")))
    worst = max((STATUSES.index(r[3]) for r in rows))
    governing = tuple(r[0] for r in rows if STATUSES.index(r[3]) == worst and worst > 0)
    return AsogResult(tuple(rows), STATUSES[worst], governing)


@dataclass(frozen=True)
class PositionReference:
    """A position reference and the failure modes it depends on.

    Failure modes are caller labels, for example "GNSS constellation",
    "DGNSS correction link", "UPS 1", "hydroacoustic transceiver".
    """

    name: str
    kind: str
    failure_modes: frozenset[str]


def shared_failure_modes(
    references: Iterable[PositionReference],
) -> list[tuple[str, str, tuple[str, ...]]]:
    """Every pair of references that share a failure mode, with the shared modes."""
    refs = list(references)
    names = [r.name for r in refs]
    if len(set(names)) != len(names):
        raise ValueError("position reference names must be unique")
    pairs = []
    for a, b in combinations(refs, 2):
        common = a.failure_modes & b.failure_modes
        if common:
            pairs.append((a.name, b.name, tuple(sorted(common))))
    return pairs
