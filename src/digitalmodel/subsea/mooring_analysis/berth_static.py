"""Static equilibrium of a ship moored at a berth, in surge, sway and yaw.

A screening step before a dynamic mooring model: steady wind and current load the ship, the lines are
tension-only springs with a non-linear load-strain law and a pretension, the fenders are compression-only
springs with a reaction curve. The solver finds the offset (surge, sway, yaw) at which the loads balance and
returns line tensions, fender reactions and the loads handed to the berth.

Method references: OCIMF MEG4 (2018), 9.3.4.1 (static mooring analysis with the 30 s mean wind) and PIANC
MarCom WG 153B (2022), chapter 7. Neither is reproduced; the wind and current loads are inputs.

Model:

* Axes as in ``berth_pretension``: x along the berth, y toward the berth, z up. Units m, kN, kN m, rad.
* The ship moves in plan only: surge ``u``, sway ``v``, yaw ``psi`` (counter-clockwise), about
  ``reference``. Heave, roll and pitch are not modelled, so fairlead heights stay as given.
* Line: straight and weightless, from fairlead to bitt. Tension = load-strain law at strain
  (L - L0) / L0, where the unstressed length L0 is set so that the tension at the design position equals the
  pretension. Slack (strain at or below zero) gives zero tension. Beyond the last point of the law the last
  slope continues; ``line_over_mbl`` reports any line above its MBL.
* Fender: acts at its position along the berth on the ship's straight side. Its deflection is the initial
  deflection plus the outward movement of the side line there (surge, sway and yaw included); no reaction
  below zero deflection. No friction, so the force on the ship is normal to its side: R along -y and
  R tan(yaw) along x, where R is the curve reaction at the deflection. This is the force that does work on
  the fender's deflection, so lines and fenders together store energy and the stiffness about any balance is
  symmetric (the surge from a unit yaw moment equals the yaw from a unit surge force).
* External load: fixed in the world frame (it does not turn with yaw) and applied at ``reference``.
* Equilibrium is found by stepping the external load up from zero in ``load_steps`` steps and solving each
  with a trust-region least-squares solver. A solution that leaves a residual above the tolerance raises
  ``StaticSolveError``: for example a ship with nothing to hold it in a direction.

At zero external load the design position is returned only if the pretension and fender deflections already
balance there (see ``balance_pretension``); otherwise the ship creeps to the balance and
``initial_imbalance`` gives the unbalanced load at the design position.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Mapping, Sequence

import numpy as np
from scipy.optimize import least_squares

Point = tuple[float, float, float]


class StaticSolveError(RuntimeError):
    """The static balance did not converge: the ship is not held, or the loads are beyond the model."""


def _curve(points: Sequence[tuple[float, float]], what: str) -> tuple[tuple[float, float], ...]:
    pts = tuple((float(a), float(b)) for a, b in points)
    if len(pts) < 2 or pts[0] != (0.0, 0.0):
        raise ValueError(f"{what}: start at (0, 0) and give at least two points")
    if not all(math.isfinite(v) for p in pts for v in p):
        raise ValueError(f"{what}: values must be finite")
    if any(b[0] <= a[0] or b[1] <= a[1] for a, b in zip(pts, pts[1:])):
        raise ValueError(f"{what}: both columns must increase strictly")
    return pts


def _interp(pts: tuple[tuple[float, float], ...], x: float) -> float:
    """Piecewise linear, zero below the first point, last slope beyond the last."""
    if x <= 0.0:
        return 0.0
    for (x0, y0), (x1, y1) in zip(pts, pts[1:]):
        if x <= x1:
            return y0 + (y1 - y0) * (x - x0) / (x1 - x0)
    (x0, y0), (x1, y1) = pts[-2], pts[-1]
    return y1 + (y1 - y0) / (x1 - x0) * (x - x1)


def _inverse(pts: tuple[tuple[float, float], ...], y: float) -> float:
    if y <= 0.0:
        return 0.0
    for (x0, y0), (x1, y1) in zip(pts, pts[1:]):
        if y <= y1:
            return x0 + (x1 - x0) * (y - y0) / (y1 - y0)
    (x0, y0), (x1, y1) = pts[-2], pts[-1]
    return x1 + (x1 - x0) / (y1 - y0) * (y - y1)


@dataclass(frozen=True)
class LoadStrain:
    """Line tension (kN) against strain (-), as points from (0, 0). Build a linear one with ``linear``."""

    points: tuple[tuple[float, float], ...]

    def __post_init__(self) -> None:
        object.__setattr__(self, "points", _curve(self.points, "load-strain law"))

    @classmethod
    def linear(cls, ea_kn: float) -> "LoadStrain":
        if not math.isfinite(ea_kn) or ea_kn <= 0:
            raise ValueError("EA must be a finite positive number")
        return cls(((0.0, 0.0), (1.0, float(ea_kn))))

    def tension(self, strain: float) -> float:
        return _interp(self.points, strain)

    def strain(self, tension_kn: float) -> float:
        return _inverse(self.points, tension_kn)


@dataclass(frozen=True)
class SolverLine:
    """A line from a fairlead on the ship to a bitt on the berth, at the design position."""

    name: str
    fairlead: Point
    bitt: Point
    law: LoadStrain
    pretension_kn: float
    mbl_kn: float | None = None
    count: int = 1

    def __post_init__(self) -> None:
        if len(self.fairlead) != 3 or len(self.bitt) != 3 or not all(map(math.isfinite, (*self.fairlead, *self.bitt))):
            raise ValueError(f"{self.name}: ends need three finite coordinates")
        if not math.isfinite(self.pretension_kn) or self.pretension_kn < 0:
            raise ValueError(f"{self.name}: pretension must be finite and not negative")
        if self.mbl_kn is not None and (not math.isfinite(self.mbl_kn) or self.mbl_kn <= 0):
            raise ValueError(f"{self.name}: MBL must be positive")
        if isinstance(self.count, bool) or not isinstance(self.count, int) or self.count < 1:
            raise ValueError(f"{self.name}: count must be a whole number of at least 1")
        if math.dist(self.fairlead, self.bitt) == 0:
            raise ValueError(f"{self.name}: fairlead and bitt are the same point")


@dataclass(frozen=True)
class SolverFender:
    """A fender at ``x_m`` along the berth with a reaction curve: points (deflection m, reaction kN)."""

    name: str
    x_m: float
    curve: tuple[tuple[float, float], ...]
    initial_deflection_m: float = 0.0

    def __post_init__(self) -> None:
        if not math.isfinite(self.x_m) or not math.isfinite(self.initial_deflection_m) or self.initial_deflection_m < 0:
            raise ValueError(f"{self.name}: position and initial deflection must be finite, deflection not negative")
        object.__setattr__(self, "curve", _curve(self.curve, f"{self.name} reaction curve"))


@dataclass(frozen=True)
class ExternalLoad:
    """Steady wind plus current on the ship: kN along x, kN along y, kN m about the reference point."""

    fx_kn: float = 0.0
    fy_kn: float = 0.0
    mz_knm: float = 0.0


@dataclass(frozen=True)
class StaticResult:
    surge_m: float
    sway_m: float
    yaw_deg: float
    line_tension_kn: Mapping[str, float]
    line_utilisation: Mapping[str, float | None]
    line_over_mbl: tuple[str, ...]
    fender_deflection_m: Mapping[str, float]
    fender_reaction_kn: Mapping[str, float]
    berth_load_on_bitts_kn: Mapping[str, tuple[float, float, float]]
    berth_load_total_kn: tuple[float, float]
    residual: tuple[float, float, float]
    initial_imbalance: tuple[float, float, float]


def _rot(psi: float) -> np.ndarray:
    c, s = math.cos(psi), math.sin(psi)
    return np.array([[c, -s], [s, c]])


class _Model:
    def __init__(self, lines, fenders, side_y, reference):
        self.lines, self.fenders, self.side_y = list(lines), list(fenders), side_y
        self.ref = np.array(reference, dtype=float)
        self.rest = []  # unstressed length of each line
        for ln in self.lines:
            length = math.dist(ln.fairlead, ln.bitt)
            self.rest.append(length / (1.0 + ln.law.strain(ln.pretension_kn)))

    def line_state(self, i: int, q: np.ndarray):
        ln = self.lines[i]
        u, v, psi = q
        fl = np.array(ln.fairlead)
        pos = self.ref + np.array([u, v]) + _rot(psi) @ (fl[:2] - self.ref)
        vec = np.array([ln.bitt[0] - pos[0], ln.bitt[1] - pos[1], ln.bitt[2] - fl[2]])
        length = float(np.linalg.norm(vec))
        t = ln.law.tension((length - self.rest[i]) / self.rest[i])
        return t, vec / length, pos

    def fender_state(self, f: SolverFender, q: np.ndarray):
        u, v, psi = q
        c, s = math.cos(psi), math.sin(psi)
        if c <= 1e-6:
            raise StaticSolveError("yaw reached 90 degrees: the side line no longer meets the fender")
        ysd = self.side_y - self.ref[1]
        xs = (f.x_m - self.ref[0] - u + s * ysd) / c
        y_side = self.ref[1] + v + s * xs + c * ysd
        deflection = f.initial_deflection_m + (y_side - self.side_y)
        return _interp(f.curve, deflection), deflection, y_side

    def force(self, q: np.ndarray) -> np.ndarray:
        total = np.zeros(3)
        centre = self.ref + q[:2]
        for i, ln in enumerate(self.lines):
            t, d, pos = self.line_state(i, q)
            f = ln.count * t * d[:2]
            arm = pos - centre
            total += (f[0], f[1], arm[0] * f[1] - arm[1] * f[0])
        tan = math.tan(q[2])
        for f in self.fenders:
            r, _, y_side = self.fender_state(f, q)
            arm = np.array([f.x_m, y_side]) - centre
            fx, fy = r * tan, -r  # normal to the yawed side
            total += (fx, fy, arm[0] * fy - arm[1] * fx)
        return total


def solve_berth(
    lines: Sequence[SolverLine],
    fenders: Sequence[SolverFender],
    load: ExternalLoad,
    *,
    ship_side_y_m: float,
    reference: tuple[float, float] = (0.0, 0.0),
    load_steps: int = 10,
    tolerance_kn: float = 1e-6,
) -> StaticResult:
    """Offset, line tensions, fender reactions and berth loads at static equilibrium.

    ``ship_side_y_m`` is the y of the ship's straight side at the design position. ``tolerance_kn`` is the
    largest residual force (or moment in kN m) accepted.
    """
    if isinstance(tolerance_kn, bool) or not math.isfinite(tolerance_kn) or tolerance_kn <= 0:
        raise ValueError("tolerance_kn must be finite and positive")
    lines, fenders = list(lines), list(fenders)
    names = [x.name for x in lines] + [f.name for f in fenders]
    if len(set(names)) != len(names):
        raise ValueError("line and fender names must be unique")
    if not math.isfinite(ship_side_y_m) or len(reference) != 2 or not all(map(math.isfinite, reference)):
        raise ValueError("ship_side_y_m and reference must be finite")
    ext = np.array([load.fx_kn, load.fy_kn, load.mz_knm], dtype=float)
    if not np.all(np.isfinite(ext)):
        raise ValueError("the external load must be finite")
    if isinstance(load_steps, bool) or not isinstance(load_steps, int) or load_steps < 1:
        raise ValueError("load_steps must be a whole number of at least 1")
    model = _Model(lines, fenders, ship_side_y_m, reference)
    zero = np.zeros(3)
    initial = model.force(zero)
    q = zero.copy()
    for k in range(load_steps + 1):
        target = ext * (k / load_steps)
        # Solve for the increment from the last step, starting at zero: the trust region of the solver starts at
        # the size of its start point, so a start a round-off away from zero would never move.
        start = q.copy()
        fit = least_squares(
            lambda d: model.force(start + d) + target,
            np.zeros(3),
            method="trf",
            jac="3-point",  # Sample the taut side at a slack-to-taut transition.
            xtol=1e-14,
            ftol=1e-14,
            gtol=1e-14,
            max_nfev=2000,
        )
        q = start + fit.x
    residual = model.force(q) + ext
    scale = max(1.0, float(np.abs(ext).max()), float(np.abs(initial).max()))
    if (not np.all(np.isfinite(q)) or not np.all(np.isfinite(residual))
            or float(np.abs(residual).max()) > max(tolerance_kn, 1e-9 * scale)):
        raise StaticSolveError(
            f"no static balance found (residual {np.abs(residual).max():.3g}): "
            "check that lines and fenders hold the ship in surge, sway and yaw"
        )
    tension, util, over, on_bitts = {}, {}, [], {}
    total = np.zeros(2)
    for i, ln in enumerate(lines):
        t, d, _ = model.line_state(i, q)
        tension[ln.name] = float(t)
        util[ln.name] = None if ln.mbl_kn is None else float(t / ln.mbl_kn)
        if ln.mbl_kn is not None and t > ln.mbl_kn:
            over.append(ln.name)
        pull = -t * d  # force of one line on its bitt
        on_bitts[ln.name] = (float(pull[0]), float(pull[1]), float(pull[2]))
        total += ln.count * pull[:2]
    deflection, reaction = {}, {}
    for f in fenders:
        r, dflt, _ = model.fender_state(f, q)
        deflection[f.name], reaction[f.name] = float(dflt), float(r)
        total += (-r * math.tan(q[2]), r)
    return StaticResult(
        surge_m=float(q[0]),
        sway_m=float(q[1]),
        yaw_deg=math.degrees(float(q[2])),
        line_tension_kn=tension,
        line_utilisation=util,
        line_over_mbl=tuple(over),
        fender_deflection_m=deflection,
        fender_reaction_kn=reaction,
        berth_load_on_bitts_kn=on_bitts,
        berth_load_total_kn=(float(total[0]), float(total[1])),
        residual=tuple(float(v) for v in residual),
        initial_imbalance=tuple(float(v) for v in initial),
    )
