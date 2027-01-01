"""DP capability polar by linear programming (first slice of #3929).

For each environment heading the routine finds the largest environment level
``q`` that the thrusters can hold in steady state:

    sum_i (Fx_i, Fy_i, Mz_i) + tau_fixed(heading) + q * tau_scaled(heading) = 0

with each thruster inside its thrust limit. ``tau_scaled`` is the load per unit
level: give wind load per (m/s)^2 and ``q`` is the squared wind speed, so the
capability wind speed is ``sqrt(q)``. ``tau_fixed`` holds the loads kept constant
on the polar (current and wave drift at a stated sea state). Both are supplied
by the caller as body-frame forces (kN) and yaw moment (kN m); no load
coefficient is assumed here.

Body frame: x forward, y to port, angles counter-clockwise from x. A thruster at
(x, y) with thrust (Fx, Fy) gives yaw moment Mz = x Fy - y Fx.

Thruster models:

- azimuth: the thrust vector lies in a disc of radius ``max_thrust_kN``. The disc
  is replaced by the inscribed regular polygon with ``n_sides`` sides and a
  vertex at 0 deg. The polygon contains the disc of radius
  c * ``max_thrust_kN``, c = cos(pi / n_sides) (0.99905 for 72 sides), so the
  level lies between the disc result with every azimuth limit scaled by c and
  the disc result with the full limits. With no fixed load this is
  c * q_disc <= q <= q_disc. With a fixed load the lower bound is not
  c * q_disc: the level can fall by more, and a fixed load the disc holds
  can be infeasible on the polygon (one azimuth, fixed load off a vertex
  between c and 1 times its limit). Forbidden azimuth sectors are
  handled by sector splitting: the allowed arc is cut into convex wedges of at
  most 180 deg, and one linear program is solved per wedge combination.
- fixed (tunnel or fixed-pitch): thrust along ``direction_deg`` between
  ``-reverse_fraction * max_thrust_kN`` and ``max_thrust_kN``.

The polar is the force and moment balance with thrust limits only. Thruster
interaction losses, power limits, rate limits, dynamic allowances and the
DNV-ST-0111 level definitions are not modelled in this slice; worst-case
failure is the minimum over caller-named groups of failed thrusters.
"""

from __future__ import annotations

import math
from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import dataclass
from itertools import product

import numpy as np
from scipy.optimize import linprog

from digitalmodel.common import validate

__all__ = [
    "CapabilityPoint",
    "Thruster",
    "capability_polar",
    "failure_groups",
    "worst_case_failure_polar",
]

Load = Callable[[float], Sequence[float]]

_MAX_COMBINATIONS = 4096
# Balance residual allowed in the caller's units, relative to the largest
# force or moment in the problem (#3929 r4).
_BALANCE_RTOL = 1e-6


@dataclass(frozen=True)
class Thruster:
    """One thruster in the body frame (m, kN, deg)."""

    name: str
    x_m: float
    y_m: float
    max_thrust_kN: float
    azimuth: bool = True
    direction_deg: float = 0.0
    reverse_fraction: float = 1.0
    forbidden_zones_deg: tuple[tuple[float, float], ...] = ()
    redundancy_group: str | None = None

    def __post_init__(self) -> None:
        # Booleans, NumPy booleans, masked values, NaN, None, time values,
        # complex values and text are refused by ``validate`` (#7071 read).
        for name in ("x_m", "y_m", "direction_deg"):
            validate.finite(f"{self.name}: {name}", getattr(self, name))
        validate.positive(f"{self.name}: max_thrust_kN", self.max_thrust_kN)
        validate.in_range(f"{self.name}: reverse_fraction", self.reverse_fraction, 0.0, 1.0)
        if not isinstance(self.azimuth, (bool, np.bool_)):
            raise TypeError(f"{self.name}: azimuth must be a boolean, got {self.azimuth!r}")
        if self.forbidden_zones_deg and not self.azimuth:
            raise ValueError(f"{self.name}: forbidden zones apply to azimuth thrusters only")
        for zone in self.forbidden_zones_deg:
            start, end = zone
            start = validate.finite(f"{self.name}: forbidden zone start", start)
            end = validate.finite(f"{self.name}: forbidden zone end", end)
            if not 0.0 < (end - start) % 360.0 < 360.0:
                raise ValueError(f"{self.name}: forbidden zone {zone} has no width")

    def allowed_wedges(self) -> list[tuple[float, float] | None]:
        """Convex allowed sectors (start, end) in degrees, CCW, each <= 180 deg.

        ``[None]`` means the whole disc. An empty list means every direction is
        forbidden.
        """
        if not self.forbidden_zones_deg:
            return [None]
        # Forbidden arcs as intervals on [0, 360), split at 0 deg, then merged.
        intervals: list[tuple[float, float]] = []
        for s, e in self.forbidden_zones_deg:
            s, e = float(s), float(e)
            s, w = s % 360.0, (e - s) % 360.0
            if s + w <= 360.0:
                intervals.append((s, s + w))
            else:
                intervals += [(s, 360.0), (0.0, s + w - 360.0)]
        merged: list[list[float]] = []
        for s, e in sorted(intervals):
            if merged and s <= merged[-1][1]:
                merged[-1][1] = max(merged[-1][1], e)
            else:
                merged.append([s, e])
        # Allowed arcs are the gaps; a gap through 0 deg is joined across it.
        allowed: list[tuple[float, float]] = []
        cursor = 0.0
        for s, e in merged:
            if s > cursor:
                allowed.append((cursor, s))
            cursor = e
        if cursor < 360.0:
            allowed.append((cursor, 360.0))
        if len(allowed) > 1 and allowed[0][0] == 0.0 and allowed[-1][1] == 360.0:
            allowed = [(allowed[-1][0], allowed[0][1] + 360.0)] + allowed[1:-1]
        wedges: list[tuple[float, float] | None] = []
        for start, end in allowed:
            pieces = max(1, math.ceil((end - start) / 180.0 - 1e-12))
            step = (end - start) / pieces
            wedges.extend((start + k * step, start + (k + 1) * step) for k in range(pieces))
        return wedges


@dataclass(frozen=True)
class CapabilityPoint:
    """Result at one heading.

    ``level`` is the largest q held. When the fixed load alone cannot be
    held, ``feasible`` is False and ``level`` is 0. When the fixed load is
    held but no thrust can oppose the scaled load, ``feasible`` is True and
    ``level`` is 0. When the scaled load is zero and the fixed load is held,
    ``level`` is ``inf``. ``thrust_kN`` maps each thruster to its (Fx, Fy)
    at that level (at q = 0 for ``inf``), or is empty when no allocation
    exists.
    """

    heading_deg: float
    level: float
    feasible: bool
    thrust_kN: Mapping[str, tuple[float, float]]


def _load(fn: Load, heading: float) -> np.ndarray:
    if not callable(fn):
        raise ValueError("a load function is required")
    # Copied when received: np.asarray can keep a view of a caller buffer that
    # the next callback overwrites (101 kN fixed load erased, #3929/#3832 r6).
    value = validate.finite_values("load", fn(heading)).copy()
    if value.shape != (3,):
        raise ValueError("a load function must return finite (Fx_kN, Fy_kN, Mz_kNm)")
    return value


def _program(thrusters: Sequence[Thruster], wedges: Sequence[tuple[float, float] | None],
             fixed: np.ndarray, scaled: np.ndarray, n_sides: int, pin_level: bool = False):
    """Constraints (a_ub, b_ub, a_eq, b_eq, bounds) over (fx_i, fy_i) per thruster, then q.

    ``pin_level`` fixes q = 0: the fixed load alone.
    """
    n = len(thrusters)
    nv = 2 * n + 1
    a_eq = np.zeros((3, nv))
    a_ub: list[np.ndarray] = []
    b_ub: list[float] = []
    bounds: list[tuple[float | None, float | None]] = []
    normals = [(k + 0.5) * 2.0 * math.pi / n_sides for k in range(n_sides)]
    apothem = math.cos(math.pi / n_sides)
    for i, (t, wedge) in enumerate(zip(thrusters, wedges)):
        ix, iy = 2 * i, 2 * i + 1
        a_eq[0, ix] = 1.0
        a_eq[1, iy] = 1.0
        a_eq[2, ix] = -t.y_m
        a_eq[2, iy] = t.x_m
        if t.azimuth:
            bounds += [(None, None), (None, None)]
            for phi in normals:
                row = np.zeros(nv)
                row[ix], row[iy] = math.cos(phi), math.sin(phi)
                a_ub.append(row)
                b_ub.append(t.max_thrust_kN * apothem)
            if wedge is not None:
                a, b = (math.radians(v) for v in wedge)
                row = np.zeros(nv)  # CCW of ray a: sin(a) fx - cos(a) fy <= 0
                row[ix], row[iy] = math.sin(a), -math.cos(a)
                a_ub.append(row)
                b_ub.append(0.0)
                row = np.zeros(nv)  # CW of ray b: -sin(b) fx + cos(b) fy <= 0
                row[ix], row[iy] = -math.sin(b), math.cos(b)
                a_ub.append(row)
                b_ub.append(0.0)
        else:
            # Thrust along a fixed line: (fx, fy) = s (cos d, sin d).
            d = math.radians(t.direction_deg)
            c, s = math.cos(d), math.sin(d)
            row = np.zeros(nv)  # perpendicular component zero
            row[ix], row[iy] = -s, c
            a_eq = np.vstack([a_eq, row])
            bounds += [(None, None), (None, None)]
            row = np.zeros(nv)
            row[ix], row[iy] = c, s
            a_ub.append(row)
            b_ub.append(t.max_thrust_kN)
            a_ub.append(-row)
            b_ub.append(t.reverse_fraction * t.max_thrust_kN)
    a_eq[:3, -1] = scaled
    b_eq = np.zeros(a_eq.shape[0])
    b_eq[:3] = -fixed
    bounds.append((0.0, 0.0) if pin_level else (0.0, None))
    return np.array(a_ub).reshape(-1, nv), np.array(b_ub), a_eq, b_eq, bounds


def _solve(thrusters: Sequence[Thruster], wedges: Sequence[tuple[float, float] | None],
           fixed: np.ndarray, scaled: np.ndarray, n_sides: int, pin_level: bool = False):
    """One LP over ``_program``: maximise q."""
    a_ub, b_ub, a_eq, b_eq, bounds = _program(thrusters, wedges, fixed, scaled, n_sides, pin_level)
    cost = np.zeros(a_eq.shape[1])
    cost[-1] = -1.0
    return linprog(cost, A_ub=a_ub if len(b_ub) else None, b_ub=b_ub if len(b_ub) else None,
                   A_eq=a_eq, b_eq=b_eq, bounds=bounds, method="highs")


def _check_balance(thrusters: Sequence[Thruster], thrust: Mapping[str, tuple[float, float]],
                   fixed: np.ndarray, scaled: np.ndarray, level: float) -> None:
    """Force and moment balance in the caller's units; raise if the LP result misses it."""
    with np.errstate(invalid="ignore", over="ignore"):  # nonfinite results are checked below
        total = np.array(fixed, dtype=float) + level * scaled
        size = max(np.max(np.abs(fixed)), level * np.max(np.abs(scaled)))
    for t in thrusters:
        fx, fy = thrust[t.name]
        total += (fx, fy, t.x_m * fy - t.y_m * fx)
        size = max(size, t.max_thrust_kN, abs(t.x_m * fy - t.y_m * fx))
    # A nonfinite residual (inf * 0 = nan) fails every comparison, so it is
    # rejected before the magnitude test (#3929 r6).
    if not (np.all(np.isfinite(total)) and math.isfinite(size)):
        raise RuntimeError(f"thrust allocation gives a nonfinite load balance {total.tolist()}")
    if np.max(np.abs(total)) > _BALANCE_RTOL * size:
        raise RuntimeError(f"thrust allocation misses the load balance by {total.tolist()}")


def capability_polar(
    thrusters: Sequence[Thruster],
    headings_deg: Iterable[float],
    scaled_load: Load,
    fixed_load: Load | None = None,
    *,
    n_sides: int = 72,
) -> list[CapabilityPoint]:
    """Largest held environment level at each heading.

    ``scaled_load(heading)`` and ``fixed_load(heading)`` return body-frame
    (Fx kN, Fy kN, Mz kN m) for that environment heading; the scaled load is
    per unit level. ``n_sides`` must be a multiple of 4 and at least 8.
    Raises ``OverflowError`` when a nonzero scaled load is so small that the
    held level exceeds the float range.
    """
    if not thrusters:
        raise ValueError("at least one thruster is required")
    names = [t.name for t in thrusters]
    if len(set(names)) != len(names):
        raise ValueError("thruster names must be unique")
    if isinstance(n_sides, bool) or n_sides < 8 or n_sides % 4:
        raise ValueError("n_sides must be a multiple of 4 and >= 8")
    options = [t.allowed_wedges() for t in thrusters]
    if any(not o for o in options):
        raise ValueError("a thruster has every azimuth forbidden")
    if math.prod(len(o) for o in options) > _MAX_COMBINATIONS:
        raise ValueError("too many forbidden-zone sector combinations")
    points: list[CapabilityPoint] = []
    for heading in headings_deg:
        heading = float(heading)
        if not math.isfinite(heading):
            raise ValueError("headings must be finite")
        fixed = np.zeros(3) if fixed_load is None else _load(fixed_load, heading)
        raw_scaled = _load(scaled_load, heading)
        # The program is solved for the scaled load divided by its largest
        # absolute component and q rescaled on return, so the level does not
        # depend on the load's unit: HiGHS drops matrix entries below 1e-9,
        # which removed a small sway component and returned q = 1e10 for a
        # load it cannot oppose (#3929 r4). The largest component is used, not
        # the Euclidean norm, because squaring overflows or underflows for
        # extreme units (1e155 gave inf, 1e-165 gave 0; #3929 r5).
        load_scale = float(np.max(np.abs(raw_scaled)))
        # With no scaled load q is free, so only the fixed load decides: it
        # is held (level inf) or not (level 0, infeasible). q is pinned to 0
        # for that check so the program stays bounded (#3929 review). Zero is
        # judged on the caller's vector, not the rescaled one.
        unlimited = load_scale == 0.0
        scaled = raw_scaled if unlimited else raw_scaled / load_scale
        # The fixed load alone must be held (q = 0) in some allowed sector
        # combination; an opposing scaled load could otherwise lift the
        # maximum above zero while the fixed load is not held (#3929 review).
        held = unlimited or any(
            _solve(thrusters, wedges, fixed, scaled, n_sides, pin_level=True).status == 0
            for wedges in product(*options))
        best = None
        for wedges in product(*options) if held else ():
            res = _solve(thrusters, wedges, fixed, scaled, n_sides, pin_level=unlimited)
            if res.status == 0 and (best is None or res.x[-1] > best.x[-1]):
                best = res
            if unlimited and best is not None:
                break
        if best is None:
            points.append(CapabilityPoint(heading, 0.0, False, {}))
            continue
        thrust = {t.name: (float(best.x[2 * i]), float(best.x[2 * i + 1]))
                  for i, t in enumerate(thrusters)}
        level = math.inf if unlimited else max(0.0, float(best.x[-1])) / load_scale
        # inf is reserved for a zero scaled load. A nonzero load so small that
        # the finite optimum exceeds the float range (100 / 1e-307 = 1e309)
        # is a range error, not an unlimited level (#3929 r6).
        if not unlimited and not math.isfinite(level):
            raise OverflowError("capability level exceeds the float range; "
                                "express the scaled load in a larger unit")
        _check_balance(thrusters, thrust, fixed, raw_scaled, 0.0 if unlimited else level)
        points.append(CapabilityPoint(heading, level, True, thrust))
    return points


def _no_thrust_point(heading: float, fixed_load: Load | None,
                     scaled_load: Load) -> CapabilityPoint:
    """Result when every thruster is lost: the loads must balance on their own.

    Same rules as ``capability_polar`` with an empty allocation (#3832/#3929
    review): a nonzero fixed load is not held (infeasible, level 0); with no
    fixed load a zero scaled load is held at every level (``inf``) and a
    nonzero one at level 0 only.
    """
    fixed = np.zeros(3) if fixed_load is None else _load(fixed_load, heading)
    scaled = _load(scaled_load, heading)
    if np.any(fixed):
        return CapabilityPoint(heading, 0.0, False, {})
    return CapabilityPoint(heading, 0.0 if np.any(scaled) else math.inf, True, {})


def failure_groups(thrusters: Sequence[Thruster]) -> dict[str, list[str]]:
    """Thrusters lost together, keyed by their ``redundancy_group`` (#3832).

    Thrusters without a group are not placed in any group; each group is
    one failure case for ``worst_case_failure_polar``.
    """
    groups: dict[str, list[str]] = {}
    for t in thrusters:
        if t.redundancy_group is not None:
            groups.setdefault(t.redundancy_group, []).append(t.name)
    if not groups:
        raise ValueError("no thruster has a redundancy_group")
    return groups


def worst_case_failure_polar(
    thrusters: Sequence[Thruster],
    failure_groups: Mapping[str, Iterable[str]],
    headings_deg: Iterable[float],
    scaled_load: Load,
    fixed_load: Load | None = None,
    *,
    n_sides: int = 72,
) -> list[tuple[CapabilityPoint, str]]:
    """Minimum capability over the named failure groups, with the governing group.

    Each group lists the thrusters lost together (for example one switchboard
    or engine room). The lowest level governs; at equal levels an infeasible
    case (fixed load not held) governs a feasible one. The group definitions are the caller's redundancy
    analysis; none is assumed.

    The result is the minimum of each case's largest held level. With forbidden
    sectors a case can hold disjoint level ranges, so a level below that
    minimum is not necessarily held after every failure (two cases holding
    [0, 20] U [60, 138] and [0, 40] give 40 here, while 20 is the largest level
    held after either). Check the held ranges before using the result as an
    operating limit.
    """
    if not failure_groups:
        raise ValueError("at least one failure group is required")
    known = {t.name for t in thrusters}
    headings = [float(h) for h in headings_deg]
    worst: list[tuple[CapabilityPoint, str]] | None = None
    for group, lost in failure_groups.items():
        lost = set(lost)
        if not lost <= known:
            raise ValueError(f"failure group {group!r} names unknown thrusters {sorted(lost - known)}")
        remaining = [t for t in thrusters if t.name not in lost]
        if remaining:
            polar = capability_polar(remaining, headings, scaled_load, fixed_load, n_sides=n_sides)
        else:
            polar = [_no_thrust_point(h, fixed_load, scaled_load) for h in headings]
        if worst is None:
            worst = [(p, group) for p in polar]
        else:
            # Lower level governs; on a tie an infeasible case governs a
            # feasible one, so group order cannot hide it (#3832/#3929).
            worst = [(p, group) if (p.level, p.feasible) < (w.level, w.feasible) else (w, g)
                     for p, (w, g) in zip(polar, worst)]
    return worst
