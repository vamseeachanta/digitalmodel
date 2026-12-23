"""Line lengths and angles at every tide and draft, straight from the chock.

Each body carries its own fittings in body-fixed coordinates. A floating body is placed by plan position,
heading, draft, trim and water level; a fixed body (jetty, dolphin) stays at its datum. The line from a chock
on one body to a hook or bitt on another is then a straight, weightless segment, and its length, plan angle
and vertical angle are read off for every combination of water level and draft.

Axes (as in ``berth_pretension``): x along the berth, y toward the berth, z up from the datum, SI units.
Body axes: x toward the bow, y to port, z up from the baseline (keel) for a floating body; for a fixed body
the body axes are the datum axes turned by its heading.

Placing a floating body:

* ``draft_m`` is the draft at the body origin, which is also the pivot of the trim.
* ``trim_deg`` is positive by the stern (bow up), a rotation about the body y axis.
* The body origin sits at ``water_level_m - draft_m`` before trim and heading are applied.
* ``heading_deg`` turns the bow counter-clockwise in plan from the +x axis.

Angles, matching ``BerthLine``:

* vertical angle: below horizontal at the chock, positive when the line runs down from it;
* plan angle: from the ship's bow direction to the horizontal line direction (chock to hook), 0 to 180 degrees;
* axis angle: the acute angle to the ship's axis, 0 (a head or stern line) to 90 (a breast line).

Lines between two floating bodies do not change with tide, because both bodies rise together. Lines to a
fixed body do. OCIMF MEG4 (2018), 3.4.2 asks for the vertical angle at the lightest ballasted condition:
``governing`` returns the steepest case per line (largest absolute vertical angle), which is that condition
when the sweep includes it.
"""

from __future__ import annotations

import itertools
import math
from dataclasses import dataclass, field
from typing import Mapping, Sequence

import numpy as np

from .berth_pretension import BerthLine, Point


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    return float(value)


def _point(name: str, p: Sequence[float]) -> Point:
    if len(p) != 3:
        raise ValueError(f"{name}: a fitting needs three coordinates")
    return tuple(_finite(name, v) for v in p)  # type: ignore[return-value]


def _rz(deg: float) -> np.ndarray:
    c, s = math.cos(math.radians(deg)), math.sin(math.radians(deg))
    return np.array([[c, -s, 0.0], [s, c, 0.0], [0.0, 0.0, 1.0]])


def _bow_up(deg: float) -> np.ndarray:
    """Rotation about y that lifts the bow (+x) by ``deg``."""
    c, s = math.cos(math.radians(deg)), math.sin(math.radians(deg))
    return np.array([[c, 0.0, -s], [0.0, 1.0, 0.0], [s, 0.0, c]])


@dataclass(frozen=True)
class Condition:
    """Draft at the body origin and trim by the stern, for one floating body."""

    draft_m: float
    trim_deg: float = 0.0

    def __post_init__(self) -> None:
        _finite("draft_m", self.draft_m)
        _finite("trim_deg", self.trim_deg)


@dataclass(frozen=True)
class Body:
    """A ship, barge or fixed structure with named fittings in body-fixed coordinates."""

    name: str
    x: float
    y: float
    heading_deg: float
    fittings: Mapping[str, Point]
    floating: bool = True

    def __post_init__(self) -> None:
        for v in (self.x, self.y, self.heading_deg):
            _finite(f"{self.name}: pose", v)
        if not self.fittings:
            raise ValueError(f"{self.name}: give at least one fitting")
        object.__setattr__(
            self, "fittings", {k: _point(f"{self.name}.{k}", p) for k, p in self.fittings.items()}
        )

    def place(self, fitting: str, water_level_m: float, condition: Condition | None) -> np.ndarray:
        """World coordinates of one fitting."""
        try:
            local = np.array(self.fittings[fitting], dtype=float)
        except KeyError:
            raise ValueError(f"{self.name} has no fitting {fitting!r}") from None
        if self.floating:
            if condition is None:
                raise ValueError(f"{self.name} floats: give a draft")
            q = local - np.array([0.0, 0.0, condition.draft_m])
            q = _rz(self.heading_deg) @ _bow_up(condition.trim_deg) @ q
            return q + np.array([self.x, self.y, water_level_m])
        return _rz(self.heading_deg) @ local + np.array([self.x, self.y, 0.0])

    @property
    def bow_direction(self) -> np.ndarray:
        """Unit plan vector toward the bow."""
        return _rz(self.heading_deg) @ np.array([1.0, 0.0, 0.0])


@dataclass(frozen=True)
class LineSpec:
    """A line from a chock (``from_fitting`` on ``from_body``) to a hook or bitt on ``to_body``."""

    name: str
    from_body: str
    from_fitting: str
    to_body: str
    to_fitting: str
    mbl_kn: float
    count: int = 1


@dataclass(frozen=True)
class LineGeometry:
    """One line in one case."""

    name: str
    water_level_m: float
    conditions: Mapping[str, Condition]
    chock: Point
    hook: Point
    length_m: float
    vertical_angle_deg: float
    plan_angle_deg: float
    axis_angle_deg: float


@dataclass(frozen=True)
class Sweep:
    """Every case, and the steepest case per line."""

    cases: tuple[LineGeometry, ...]
    governing: Mapping[str, LineGeometry]
    length_range_m: Mapping[str, tuple[float, float]] = field(default_factory=dict)

    def berth_lines(self, specs: Sequence[LineSpec]) -> list[BerthLine]:
        """``BerthLine`` objects at the governing case of each line."""
        out = []
        for s in specs:
            g = self.governing[s.name]
            out.append(BerthLine(s.name, g.chock, g.hook, s.mbl_kn, s.count))
        return out


def _as_condition(value: Condition | float) -> Condition:
    return value if isinstance(value, Condition) else Condition(float(value))


def line_geometry(
    bodies: Sequence[Body],
    lines: Sequence[LineSpec],
    water_level_m: float,
    conditions: Mapping[str, Condition | float],
) -> list[LineGeometry]:
    """Length and angles of every line for one water level and one condition per floating body."""
    _finite("water_level_m", water_level_m)
    by_name = {b.name: b for b in bodies}
    if len(by_name) != len(bodies):
        raise ValueError("body names must be unique")
    cond = {k: _as_condition(v) for k, v in conditions.items()}
    out = []
    for ln in lines:
        for ref in (ln.from_body, ln.to_body):
            if ref not in by_name:
                raise ValueError(f"{ln.name}: unknown body {ref!r}")
        a, b = by_name[ln.from_body], by_name[ln.to_body]
        chock = a.place(ln.from_fitting, water_level_m, cond.get(a.name))
        hook = b.place(ln.to_fitting, water_level_m, cond.get(b.name))
        v = hook - chock
        length = float(np.linalg.norm(v))
        if length == 0:
            raise ValueError(f"{ln.name}: chock and hook coincide")
        horizontal = float(np.hypot(v[0], v[1]))
        vertical = -math.degrees(math.asin(max(-1.0, min(1.0, v[2] / length))))
        if horizontal == 0:
            plan = axis = float("nan")
        else:
            bow = a.bow_direction
            cosang = (v[0] * bow[0] + v[1] * bow[1]) / horizontal
            plan = math.degrees(math.acos(max(-1.0, min(1.0, cosang))))
            axis = min(plan, 180.0 - plan)
        out.append(
            LineGeometry(
                ln.name,
                float(water_level_m),
                dict(cond),
                tuple(float(c) for c in chock),
                tuple(float(c) for c in hook),
                length,
                vertical,
                plan,
                axis,
            )
        )
    return out


def sweep(
    bodies: Sequence[Body],
    lines: Sequence[LineSpec],
    water_levels_m: Sequence[float],
    conditions: Mapping[str, Sequence[Condition | float]],
) -> Sweep:
    """Every water level combined with every condition of every floating body.

    ``conditions`` maps the name of each floating body to the drafts (or ``Condition`` objects) to try.
    Governing case per line: the largest absolute vertical angle; ties go to the first case.
    """
    if not len(water_levels_m):
        raise ValueError("give at least one water level")
    floating = [b.name for b in bodies if b.floating]
    missing = [n for n in floating if not conditions.get(n)]
    if missing:
        raise ValueError(f"give at least one draft for {', '.join(missing)}")
    unknown = [n for n in conditions if n not in {b.name for b in bodies}]
    if unknown:
        raise ValueError(f"conditions given for unknown body {unknown[0]!r}")
    cases: list[LineGeometry] = []
    for level in water_levels_m:
        for combo in itertools.product(*(conditions[n] for n in floating)):
            cases += line_geometry(bodies, lines, level, dict(zip(floating, combo)))
    governing: dict[str, LineGeometry] = {}
    lengths: dict[str, tuple[float, float]] = {}
    for c in cases:
        g = governing.get(c.name)
        if g is None or abs(c.vertical_angle_deg) > abs(g.vertical_angle_deg) + 1e-12:
            governing[c.name] = c
        lo, hi = lengths.get(c.name, (c.length_m, c.length_m))
        lengths[c.name] = (min(lo, c.length_m), max(hi, c.length_m))
    return Sweep(tuple(cases), governing, lengths)
