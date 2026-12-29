"""Elastic beam and pinned portal cases, in any consistent force/length units.

AISC (1989), Manual of Steel Construction, ASD 9th ed., Beam Diagrams
and Formulas, case 1. O. W. Blodgett (1966), Design of Welded Structures,
§§2.4-2.5. W. Griffel (1970), Beam Formulas, cases 1-14 and 71-73.

Use small rotations, Euler-Bernoulli bending, level supports and constant
EI per span. Loads and deflections are positive down, reactions positive
up, couples clockwise, moments sagging. Coordinates start at the left.

    >>> beam_case("simple.uniform", 12, 36000, 6).at(5).moment
    105.0
    >>> solve_beam(Span(8, 20000, (PointLoad(3, 16),)), "simple").reactions
    (10.0, 6.0)
"""

from __future__ import annotations

from dataclasses import astuple, dataclass
from math import isfinite
from typing import Literal, Sequence

import numpy as np
from scipy.linalg import solve_banded


@dataclass(frozen=True)
class PointLoad:
    x: float
    force: float


@dataclass(frozen=True)
class Couple:
    x: float
    moment: float


@dataclass(frozen=True)
class LineLoad:
    """Linear intensity from w_start to w_end over [start, end]."""

    start: float
    end: float
    w_start: float
    w_end: float


Load = PointLoad | Couple | LineLoad


def _refuse_bool(*values: object) -> None:
    """Booleans are not numbers here (True would act as 1.0)."""
    if any(isinstance(v, (bool, np.bool_)) for v in values):
        raise TypeError("Booleans are not accepted as lengths, rigidities or loads")


def _positive(*values: float) -> None:
    _refuse_bool(*values)
    if not all(isfinite(v) and v > 0 for v in values):
        raise ValueError("Lengths and flexural rigidities must be finite and positive")


@dataclass(frozen=True)
class Span:
    """One prismatic span. Load positions are local to this span."""

    length: float
    ei: float
    loads: tuple[Load, ...] = ()

    def __post_init__(self):
        _positive(self.length, self.ei)
        # Materialize once: a generator would be exhausted by the checks below.
        object.__setattr__(self, "loads", tuple(self.loads))
        for load in self.loads:
            if isinstance(load, (PointLoad, Couple, LineLoad)):
                _refuse_bool(*astuple(load))
        # Powers of NumPy integers overflow silently, so work in floats.
        object.__setattr__(self, "length", float(self.length))
        object.__setattr__(self, "ei", float(self.ei))
        object.__setattr__(
            self,
            "loads",
            tuple(
                type(v)(*map(float, astuple(v)))
                if isinstance(v, (PointLoad, Couple, LineLoad))
                else v
                for v in self.loads
            ),
        )
        for load in self.loads:
            if isinstance(load, LineLoad):
                if not 0 <= load.start < load.end <= self.length:
                    raise ValueError("Line load requires 0 <= start < end <= length")
                if not (isfinite(load.w_start) and isfinite(load.w_end)):
                    raise ValueError("Non-finite line load")
            elif isinstance(load, (PointLoad, Couple)):
                value = load.force if isinstance(load, PointLoad) else load.moment
                if not (0 <= load.x <= self.length and isfinite(value)):
                    raise ValueError("Invalid concentrated load or position")
            else:
                raise TypeError("Expected PointLoad, Couple or LineLoad")

    def _effects(
        self, x: float, left: bool = False
    ) -> tuple[float, float, float, float]:
        """Applied force, its moment about x and the next two integrals.

        Integrate each trapezoid up to the cut, then translate the result
        over any unloaded distance. This avoids subtracting nearly equal
        powers for a narrow patch far from the cut.
        """
        force = moment = rotation = displacement = 0.0
        for load in self.loads:
            if isinstance(load, LineLoad):
                if x <= load.start:
                    continue
                stop = min(x, load.end)
                d = stop - load.start
                z = x - stop
                a = load.w_start
                b = a + (load.w_end - a) * (d / (load.end - load.start))
                f = d * (a + b) / 2
                m = d**2 * (2 * a + b) / 6
                r = d**3 * (3 * a + b) / 24
                y = d**4 * (4 * a + b) / 120
            else:
                z = x - load.x
                if z < 0 or (left and z == 0):
                    continue
                f = load.force if isinstance(load, PointLoad) else 0.0
                m = -load.moment if isinstance(load, Couple) else 0.0
                r = y = 0.0
            force += f
            moment += m + f * z
            rotation += r + m * z + f * z**2 / 2
            displacement += y + r * z + m * z**2 / 2 + f * z**3 / 6
        return force, moment, rotation, displacement


@dataclass(frozen=True)
class Station:
    shear: float
    moment: float
    slope: float
    deflection: float


@dataclass(frozen=True)
class Beam:
    """End moments are sagging-positive before any applied end couples.

    External reaction couples (counterclockwise positive) are -M_left
    and +M_right. Use at() for the internal moment on either side of a load.
    """

    span: Span
    reactions: tuple[float, float]
    end_moments: tuple[float, float]
    _slope: float

    def at(self, x: float, *, side: Literal["left", "right"] = "right") -> Station:
        """Include coincident applied loads on the right side of a cut.

        Support reactions always belong to the span boundary conditions.
        For the internal shear just before a tip force use side="left".
        """
        _refuse_bool(x)
        if not 0 <= x <= self.span.length or side not in ("left", "right"):
            raise ValueError("Invalid station or side")
        x = float(x)
        f, m, r, y = self.span._effects(x, side == "left")
        reaction, initial = self.reactions[0], self.end_moments[0]
        return Station(
            reaction - f,
            initial + reaction * x - m,
            self._slope + (r - initial * x - reaction * x**2 / 2) / self.span.ei,
            self._slope * x
            + (y - initial * x**2 / 2 - reaction * x**3 / 6) / self.span.ei,
        )


def _supported(span: Span, left: float = 0.0, right: float = 0.0) -> Beam:
    """Equilibrium and zero displacement at both ends for known end moments."""
    length = span.length
    force, moment, _, y = span._effects(length)
    reaction = (moment + right - left) / length
    slope = (left * length**2 / 2 + reaction * length**3 / 6 - y) / (span.ei * length)
    return Beam(span, (reaction, force - reaction), (left, right), slope)


def solve_beam(span: Span, support: str) -> Beam:
    """Simple, fixed-fixed, left-fixed propped or left-fixed cantilever."""
    if support == "cantilever":
        force, moment, _, _ = span._effects(span.length)
        return Beam(span, (force, 0.0), (moment - force * span.length, 0.0), 0.0)
    beam = _supported(span)
    if support == "simple":
        return beam
    # Eliminate the free end rotations with the linear end-moment diagram.
    scale = span.ei / span.length
    a = beam.at(0).slope * scale
    if support == "propped":
        return _supported(span, -3 * a)
    if support == "fixed":
        b = beam.at(span.length).slope * scale
        return _supported(span, -4 * a - 2 * b, 2 * a + 4 * b)
    raise ValueError(f"Unknown support condition {support!r}")


# Case builders take span length and one force, peak intensity or couple.
_PATTERNS = {
    "quarter": lambda length, p: (PointLoad(length / 4, p),),
    "third": lambda length, p: (PointLoad(length / 3, p),),
    "center": lambda length, p: (PointLoad(length / 2, p),),
    "uniform": lambda length, w: (LineLoad(0, length, w, w),),
    "rising": lambda length, w: (LineLoad(0, length, 0, w),),
    "falling": lambda length, w: (LineLoad(0, length, w, 0),),
    "patch": lambda length, w: (LineLoad(length / 4, 3 * length / 4, w, w),),
    "pair": lambda length, p: (PointLoad(length / 4, p), PointLoad(3 * length / 4, p)),
    "tent": lambda length, w: (
        LineLoad(0, length / 2, 0, w),
        LineLoad(length / 2, length, w, 0),
    ),
    "couple": lambda length, m: (Couple(length / 2, m),),
    "end_couple": lambda length, m: (Couple(length, m),),
    "tip": lambda length, p: (PointLoad(length, p),),
}

BEAM_CASES = {
    f"{support}.{pattern}": (support, builder)
    for support in ("simple", "fixed", "propped", "cantilever")
    for pattern, builder in _PATTERNS.items()
    if (pattern != "tip" or support == "cantilever")
    and (pattern != "end_couple" or support != "fixed")
}


def beam_case(name: str, length: float, ei: float, magnitude: float) -> Beam:
    """Solve a named entry of BEAM_CASES, e.g. 'fixed.third'.

    Point fractions are measured from the left. A pair applies the force
    at each quarter point. A patch covers the middle half at full intensity.
    A tent peaks at midspan. Couples act at midspan or the right end.
    """
    if name not in BEAM_CASES:
        raise ValueError(f"Unknown beam case {name!r}")
    support, builder = BEAM_CASES[name]
    return solve_beam(Span(length, ei, builder(length, magnitude)), support)


@dataclass(frozen=True)
class ContinuousBeam:
    spans: tuple[Beam, ...]
    reactions: tuple[float, ...]


def continuous_beam(spans: Sequence[Span]) -> ContinuousBeam:
    """Clapeyron (1857), Comptes rendus 45, pp. 1076-1080, three moments.

    Simple outer supports, unbroken rotation over intermediate supports.
    Each right-hand side is the difference of adjacent simple-span slopes,
    equivalent to the two signed first moments of the M/EI diagrams.
    """
    if not spans:
        raise ValueError("At least one span is required")
    simple = [_supported(s) for s in spans]
    count = len(spans) - 1
    if not count:
        return ContinuousBeam(tuple(simple), simple[0].reactions)
    flex = np.array([s.length / s.ei for s in spans])
    bands = np.zeros((3, count))
    bands[1] = 2 * (flex[:-1] + flex[1:])
    bands[0, 1:] = bands[2, :-1] = flex[1:-1]
    rhs = [
        6 * (a.at(a.span.length).slope - b.at(0).slope)
        for a, b in zip(simple, simple[1:])
    ]
    moments = [0.0, *solve_banded((1, 1), bands, rhs).tolist(), 0.0]
    beams = tuple(
        _supported(s, moments[i], moments[i + 1]) for i, s in enumerate(spans)
    )
    interior = [a.reactions[1] + b.reactions[0] for a, b in zip(beams, beams[1:])]
    return ContinuousBeam(
        beams, (beams[0].reactions[0], *interior, beams[-1].reactions[1])
    )


@dataclass(frozen=True)
class Portal:
    beam: Beam
    height: float
    column_ei: float
    horizontal: float

    def column(self, z: float, *, right: bool = False) -> Station:
        """Measure z from the pin, displacement globally rightward.

        Local shear is positive inward and moment negative at a hogging
        knee on either column. Slope is the derivative of displacement.
        """
        _refuse_bool(z)
        if not 0 <= z <= self.height:
            raise ValueError("Station outside column")
        z = float(z)
        theta = self.beam.at(self.beam.span.length if right else 0).slope
        factor = (-1 if right else 1) * self.horizontal / self.column_ei
        return Station(
            self.horizontal,
            -self.horizontal * z,
            theta + factor * (z**2 - self.height**2) / 2,
            theta * z + factor * z * (z**2 - 3 * self.height**2) / 6,
        )


def portal_frame(span: Span, height: float, column_ei: float) -> Portal:
    """Griffel (1970), Beam Formulas, cases 72-73, pinned symmetric portal.

    Identical columns, rigid knees, no axial shortening, vertical beam
    loading. Equal horizontal movement at the knees determines thrust.
    Use the general point-load solution at midspan as well.
    """
    _positive(height, column_ei)
    height, column_ei = float(height), float(column_ei)
    beam = _supported(span)
    rotation = beam.at(0).slope - beam.at(span.length).slope
    knee = -rotation / (span.length / span.ei + 2 * height / (3 * column_ei))
    return Portal(_supported(span, knee, knee), height, column_ei, -knee / height)
