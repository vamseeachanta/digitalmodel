# ABOUTME: Hull-girder longitudinal strength SCREENING — still-water SF/BM from a
# ABOUTME: loading condition, utilisation vs allowables, S11 wave loads, SM check.
"""Hull-girder longitudinal strength screening (still-water SF/BM vs allowables).

Given a loading condition (lightship distribution + tank/point weights) and a
hull buoyancy description, this module builds the weight and buoyancy
distributions along the hull, integrates the still-water shear force and
bending moment, and reports utilisation against user-supplied allowable SF/BM
curves interpolated at frame positions. The IACS UR S11 closed-form wave
BM/SF envelopes (:func:`rule_wave_loads`) support a second utilisation mode:
total ``|still-water + wave|`` against the *seagoing* (total) allowable
curves (:func:`total_utilization_at_frames`). An optional hull-girder
section-modulus check accepts either simple midship scantlings or a
class-approved section modulus.

SCREENING TIER ONLY. This ranks and gates loading conditions; any
class-compliance conclusion still requires the approved loading instrument
(loadicator) or a class-endorsed calculation. Allowable SF/BM curves and
approved section-modulus values are user inputs (supplied per project from the
approved loading manual) — nothing here substitutes for them.

Conventions and units (SI, marine practice):

* ``x`` runs from the aft perpendicular / aft end (``x = 0``) forward.
* Weights in tonnes (t), distributed weights in t/m; shear force in
  tonnes-force (t), bending moment in tonne-metres (t·m); kN / kN·m
  equivalents are reported with ``g = 9.81``.
* Load curve ``q(x) = w(x) - b(x)`` (weight minus buoyancy);
  ``SF(x) = ∫ q dx``; ``BM(x) = ∫ SF dx``. With this convention
  **positive BM = hogging**, negative = sagging (weight excess at the ends
  and buoyancy excess amidships integrates to a positive midship moment).
* In equilibrium the total weight equals the total buoyancy and their
  longitudinal first moments match, so SF and BM vanish at both free ends
  (the classical closure check).

Buoyancy input modes:

* ``box`` — rectangular barge: a linear (trimmed-waterplane) buoyancy
  distribution pinned so the *discrete* force and moment exactly balance the
  discretised weight curve (same closure device as
  :mod:`digitalmodel.naval_architecture.loading_computer`).
* ``hydrostatics_table`` — Bonjean-style table of immersed sectional area vs
  draft at stations along the hull; the even-keel/trimmed waterline is solved
  so buoyancy balances weight and LCB aligns with LCG, then an optional linear
  closure correction absorbs the residual discretisation error.
* ``direct`` — a user-supplied buoyancy-per-metre curve (e.g. exported from a
  hydrostatics program), with the same optional closure correction.

References (public):

- E. V. Lewis (ed.), *Principles of Naval Architecture*, Vol. I, SNAME —
  longitudinal strength: weight/buoyancy load curve and double integration.
- O. F. Hughes & J. K. Paik, *Ship Structural Analysis and Design*, SNAME —
  hull-girder still-water shear/bending and section-modulus fundamentals.
- C. B. Barrass & D. R. Derrett, *Ship Stability for Masters and Mates* —
  box-barge shear/bending worked-example form used by the test fixture.
- IACS UR S11 permissible-stress framework via
  :mod:`digitalmodel.naval_architecture.hull_girder_strength` (reused).
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass, field
from bisect import bisect_right
from math import copysign, isfinite, sqrt

import numpy as np

# REUSE: IACS UR S11 permissible stress / section-modulus yield check and the
# S11 wave bending moment / shear force already validated in this package.
from digitalmodel.naval_architecture.hull_girder_strength import (
    SectionModulusCheck,
    _s11_scalar,
    bending_distribution_factor,
    rule_block_coefficient,
    section_modulus_check,
    shear_distribution_factor_f1,
    shear_distribution_factor_f2,
    wave_bending_moment,
    wave_coefficient,
    wave_length_applicable,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite_values, non_negative_values

G_M_S2 = 9.81  # m/s^2 (tonnes-force -> kN)
RHO_SEAWATER_T_M3 = 1.025

#: fraction of displacement (SF) / displacement*length (BM) tolerated as a raw
#: end-closure residual before the condition is flagged.
DEFAULT_CLOSURE_TOLERANCE = 0.005


def _require_finite(owner: str, **values: float | None) -> None:
    """Reject NaN and infinity; an omitted (``None``) value is left alone."""
    for name, value in values.items():
        if value is not None and not isfinite(value):
            raise ValueError(f"{name} must be finite for {owner}")


def _require_utilization_limit(limit: float) -> None:
    if not isfinite(limit) or limit <= 0.0:
        raise ValueError("utilization_limit must be finite and positive")


# --------------------------------------------------------------------------- #
# Inputs
# --------------------------------------------------------------------------- #
@dataclass(frozen=True)
class DistributedWeight:
    """A weight spread over a longitudinal extent (lightship block, tank, ...).

    The density is linear over ``[x_start_m, x_end_m]`` with total
    ``weight_t`` and centroid ``lcg_m`` (default: mid-extent). A linear
    non-negative density can only place the centroid within the middle third
    of the extent (``|lcg - mid| <= span/6``); outside that the block must be
    subdivided, and a ``ValueError`` is raised.
    """

    name: str
    weight_t: float
    x_start_m: float
    x_end_m: float
    lcg_m: float | None = None

    def __post_init__(self) -> None:
        _require_finite(
            repr(self.name), weight_t=self.weight_t, x_start_m=self.x_start_m,
            x_end_m=self.x_end_m, lcg_m=self.lcg_m,
        )
        if self.weight_t < 0.0:
            raise ValueError(f"weight_t must be non-negative for {self.name!r}")
        if self.x_end_m <= self.x_start_m:
            raise ValueError(f"x_end_m must exceed x_start_m for {self.name!r}")
        lcg = self.mid_m if self.lcg_m is None else self.lcg_m
        span = self.x_end_m - self.x_start_m
        if abs(lcg - self.mid_m) > span / 6.0 + 1e-12:
            raise ValueError(
                f"lcg_m of {self.name!r} is outside the middle third of its "
                "extent; a non-negative linear density cannot represent it — "
                "subdivide the block"
            )

    @property
    def mid_m(self) -> float:
        return 0.5 * (self.x_start_m + self.x_end_m)

    def density_at(self, x: float) -> float:
        """Linear density (t/m) at ``x`` (0 outside the extent)."""
        if not (self.x_start_m <= x <= self.x_end_m):
            return 0.0
        span = self.x_end_m - self.x_start_m
        lcg = self.mid_m if self.lcg_m is None else self.lcg_m
        c0 = self.weight_t / span
        c1 = 12.0 * self.weight_t * (lcg - self.mid_m) / span**3
        return c0 + c1 * (x - self.mid_m)


@dataclass(frozen=True)
class PointWeight:
    """A concentrated weight, smeared over a short extent for the load curve."""

    name: str
    weight_t: float
    x_m: float
    extent_m: float | None = None  # default: one grid interval

    def __post_init__(self) -> None:
        _require_finite(
            repr(self.name), weight_t=self.weight_t, x_m=self.x_m,
            extent_m=self.extent_m,
        )
        if self.weight_t < 0.0:
            raise ValueError(f"weight_t must be non-negative for {self.name!r}")
        if self.extent_m is not None and self.extent_m <= 0.0:
            raise ValueError(f"extent_m must be positive for {self.name!r}")


@dataclass(frozen=True)
class HydroStation:
    """Bonjean-style immersed sectional area vs draft at one station.

    ``drafts_m`` must be ascending and should start at ``(0.0, 0.0)``;
    areas are interpolated linearly and clamped at the table ends.
    """

    x_m: float
    drafts_m: tuple[float, ...]
    areas_m2: tuple[float, ...]

    def __post_init__(self) -> None:
        if len(self.drafts_m) != len(self.areas_m2) or len(self.drafts_m) < 2:
            raise ValueError(
                f"station at x={self.x_m}: drafts_m/areas_m2 must be equal-"
                "length lists with at least 2 points"
            )
        if not np.all(np.isfinite((self.x_m, *self.drafts_m, *self.areas_m2))):
            raise ValueError(f"station at x={self.x_m}: values must be finite")
        if any(b <= a for a, b in zip(self.drafts_m, self.drafts_m[1:])):
            raise ValueError(f"station at x={self.x_m}: drafts_m must ascend")

    def area_at(self, draft_m: float) -> float:
        if draft_m > self.drafts_m[-1] + 1e-9:
            raise ValueError(
                f"station at x={self.x_m}: draft {draft_m:.3f} m exceeds the "
                f"hydrostatics table maximum {self.drafts_m[-1]:.3f} m"
            )
        return float(np.interp(draft_m, self.drafts_m, self.areas_m2))


@dataclass(frozen=True)
class AllowableCurve:
    """Two-sided allowable magnitudes vs position (linear interpolation).

    ``positive`` limits positive values (hogging BM / positive SF),
    ``negative`` limits the magnitude of negative values. Positions outside
    the knot range clamp to the end values.
    """

    x_m: tuple[float, ...]
    positive: tuple[float, ...]
    negative: tuple[float, ...]

    def __post_init__(self) -> None:
        n = len(self.x_m)
        if n < 2 or len(self.positive) != n or len(self.negative) != n:
            raise ValueError(
                "allowable curve needs >= 2 knots with matching x/positive/"
                "negative lengths"
            )
        for field_name in ("x_m", "positive", "negative"):
            if not np.all(np.isfinite(getattr(self, field_name))):
                raise ValueError(
                    f"allowable curve {field_name} must contain only finite values"
                )
        for field_name in ("positive", "negative"):
            if any(value <= 0.0 for value in getattr(self, field_name)):
                raise ValueError(
                    f"allowable curve {field_name} values must be positive magnitudes"
                )
        if any(b <= a for a, b in zip(self.x_m, self.x_m[1:])):
            raise ValueError("allowable curve x_m must ascend")

    def limit_for(self, x: float, value: float) -> float:
        table = self.positive if value >= 0.0 else self.negative
        return float(np.interp(x, self.x_m, table))


@dataclass(frozen=True)
class SectionElement:
    """One lumped element of a midship section (area about the keel axis).

    Provide ``area_m2`` directly (with optional own inertia ``i_self_m4``), or
    a horizontal strake ``breadth_m x thickness_m`` (own inertia b*t^3/12), or
    a vertical strake ``height_m x thickness_m`` (own inertia t*h^3/12).
    ``z_m`` is the element-centroid height above the keel.
    """

    name: str
    z_m: float
    area_m2: float
    i_self_m4: float = 0.0

    def __post_init__(self) -> None:
        _require_finite(
            repr(self.name), z_m=self.z_m, area_m2=self.area_m2,
            i_self_m4=self.i_self_m4,
        )
        if self.area_m2 <= 0.0:
            raise ValueError(f"area_m2 must be positive for {self.name!r}")
        if self.i_self_m4 < 0.0:
            raise ValueError(f"i_self_m4 must be non-negative for {self.name!r}")

    @staticmethod
    def _require_dimensions(name: str, *dimensions: float) -> None:
        if not all(isfinite(value) and value > 0.0 for value in dimensions):
            raise ValueError(
                f"strake dimensions must be finite and positive for {name!r}"
            )

    @staticmethod
    def horizontal(name: str, breadth_m: float, thickness_m: float, z_m: float) -> "SectionElement":
        SectionElement._require_dimensions(name, breadth_m, thickness_m)
        return SectionElement(
            name=name, z_m=z_m, area_m2=breadth_m * thickness_m,
            i_self_m4=breadth_m * thickness_m**3 / 12.0,
        )

    @staticmethod
    def vertical(name: str, height_m: float, thickness_m: float, z_m: float) -> "SectionElement":
        SectionElement._require_dimensions(name, height_m, thickness_m)
        return SectionElement(
            name=name, z_m=z_m, area_m2=height_m * thickness_m,
            i_self_m4=thickness_m * height_m**3 / 12.0,
        )


# --------------------------------------------------------------------------- #
# Results
# --------------------------------------------------------------------------- #
@dataclass(frozen=True)
class StillWaterResult:
    """Still-water SF/BM distribution and closure diagnostics."""

    x_m: tuple[float, ...]
    weight_per_m_t: tuple[float, ...]
    buoyancy_per_m_t: tuple[float, ...]
    shear_force_t: tuple[float, ...]
    bending_moment_t_m: tuple[float, ...]
    displacement_t: float
    lcg_m: float
    max_shear_t: float
    x_max_shear_m: float
    max_hogging_t_m: float  # >= 0 (0 if the hull never hogs)
    x_max_hogging_m: float
    max_sagging_t_m: float  # <= 0 (0 if the hull never sags)
    x_max_sagging_m: float
    # Raw end residuals of the *uncorrected* buoyancy balance, normalised by
    # displacement (SF) and displacement*length (BM).
    closure_shear_fraction: float
    closure_moment_fraction: float
    closure_correction_applied: bool
    closure_ok: bool
    equilibrium: dict = field(default_factory=dict)  # mode-specific extras
    interior_extrema_m: tuple[float, ...] = ()


@dataclass(frozen=True)
class FrameUtilization:
    """SF/BM utilisation at one reporting frame."""

    frame: str
    x_m: float
    shear_force_t: float
    shear_allowable_t: float | None
    shear_utilization: float | None
    bending_moment_t_m: float
    bending_allowable_t_m: float | None
    bending_utilization: float | None
    status: str  # pass / fail / no-allowable (shear or bending has no limit)


@dataclass(frozen=True)
class WaveLoads:
    """IACS UR S11 rule wave SF/BM envelopes along the hull (t / t·m units).

    Closed-form rule values (kN / kN·m per UR S11 Rev.10 Dec 2020, S11.2.2.1-S11.2.2.2)
    converted to tonnes-force / tonne-metres (``/ g``) so they combine
    directly with the still-water curves. ``x`` runs from the aft end of the
    rule length, matching the screening convention. Hogging / positive shear
    are positive; sagging / negative shear are negative.
    """

    x_m: tuple[float, ...]
    length_m: float
    beam_m: float
    block_coefficient: float        # as supplied
    rule_block_coefficient: float   # floored at 0.6 per S11.2.2.1
    wave_coefficient: float
    hogging_t_m: tuple[float, ...]      # +Mwv(x), >= 0
    sagging_t_m: tuple[float, ...]      # -Mwv(x), <= 0
    shear_positive_t: tuple[float, ...]  # +Fwv(x), >= 0
    shear_negative_t: tuple[float, ...]  # -Fwv(x), <= 0
    applicability_note: str
    length_applicable: bool  # False outside the UR S11 range (90-500 m)


@dataclass(frozen=True)
class TotalFrameUtilization:
    """Total (still-water + S11 wave) SF/BM utilisation at one frame.

    Combinations screened per sign: ``SF_sw + Fwv(+)`` / ``SF_sw + Fwv(-)``
    and ``BM_sw + Mwv,hog`` / ``BM_sw + Mwv,sag``; each combined value is
    checked against the *total* (seagoing) allowable curve for its sign and
    the governing utilisation is reported.
    """

    frame: str
    x_m: float
    # shear (t)
    sw_shear_t: float
    wave_shear_positive_t: float
    wave_shear_negative_t: float
    total_shear_positive_t: float
    total_shear_negative_t: float
    shear_allowable_positive_t: float | None
    shear_allowable_negative_t: float | None
    shear_utilization: float | None
    governing_shear: str            # positive / negative
    # bending (t·m)
    sw_bending_t_m: float
    wave_hogging_t_m: float
    wave_sagging_t_m: float
    total_hogging_t_m: float
    total_sagging_t_m: float
    bending_allowable_hogging_t_m: float | None
    bending_allowable_sagging_t_m: float | None
    bending_utilization: float | None
    governing_bending: str          # hogging / sagging
    status: str                     # pass / fail / no-allowable (as above)


@dataclass(frozen=True)
class SectionModulusScreen:
    """Hull-girder section-modulus screening result (one flange, one sign)."""

    location: str  # deck / keel
    condition: str  # hogging / sagging
    moment_kn_m: float
    still_water_kn_m: float
    wave_kn_m: float
    section_modulus_m3: float
    sm_source: str  # approved / scantlings
    check: SectionModulusCheck


# --------------------------------------------------------------------------- #
# Discrete helpers
# --------------------------------------------------------------------------- #
def _check_stations(x, **distributions) -> None:
    """Refuse stations that are not finite or descend, or a negative load.

    Station positions are signed coordinates and may repeat at a step in the
    load; weight and buoyancy per metre are finite and >= 0 (#5364).
    """
    xs = finite_values("stations x", x)
    if xs.ndim != 1 or xs.size < 2:
        raise ValueError("stations x must be at least two finite positions")
    if np.any(xs[1:] < xs[:-1]):
        raise ValueError("stations x must not descend")
    for name, values in distributions.items():
        arr = non_negative_values(name, values)
        if arr.shape != xs.shape:
            raise ValueError(f"{name} must have one value per station")


def _cumtrapz(y: np.ndarray, x: np.ndarray) -> np.ndarray:
    """Cumulative trapezoidal integral, same length, starting at 0."""
    out = np.zeros_like(y, dtype=float)
    out[1:] = np.cumsum(0.5 * (y[1:] + y[:-1]) * np.diff(x))
    return out


def _moment(q, x, shear=None):
    """Exact second integral of piecewise linear load, including load jumps."""
    if shear is None:
        shear = _cumtrapz(q, x)
    dx = np.diff(x)
    increments = shear[:-1] * dx + dx**2 * (2*q[:-1] + q[1:]) / 6
    return np.r_[0., np.cumsum(increments)]


def _segment(sf, bm, q, slope, d):
    """Shear and moment at distance d along a linear-load segment."""
    return (sf + d * (q + slope*d/2),
            bm + d * (sf + d * (q/2 + slope*d/6)))


def _at(result, position):
    x = result.x_m
    i = max(0, bisect_right(x, position) - 1)
    sf, bm = result.shear_force_t[i], result.bending_moment_t_m[i]
    if position <= x[i] or i == len(x) - 1:
        return sf, bm
    q = result.weight_per_m_t[i] - result.buoyancy_per_m_t[i]
    q1 = result.weight_per_m_t[i+1] - result.buoyancy_per_m_t[i+1]
    return _segment(sf, bm, q, (q1 - q)/(x[i+1] - x[i]), position - x[i])


def _extrema(x, load, sf, bm):
    """Yield interior extrema at zero load or zero shear.

    At least two finite, nondecreasing stations (m) are required. Net load
    (t/m), shear (t) and moment (t·m) are signed finite reals, one per
    station. Repeated stations mark load jumps.
    """
    _check_stations(x)
    x = np.asarray(x, dtype=float)
    load = finite_values("load", load)
    sf = finite_values("sf", sf)
    bm = finite_values("bm", bm)
    for name, values in (("load", load), ("sf", sf), ("bm", bm)):
        if values.shape != x.shape:
            raise ValueError(f"{name} must have one value per station")

    for i, dx in enumerate(np.diff(x)):
        if dx <= 0:
            continue
        q = load[i]
        slope = (load[i+1] - q) / dx
        roots = []
        if slope:
            roots.append(-q/slope)
            disc = q*q - 2*slope*sf[i]
            # A double shear root is already the zero-load point above.
            if disc > 0:
                # Form the larger root without cancellation, then use the
                # product of roots to retain the small root as slope tends to 0.
                numerator = -q - copysign(sqrt(disc), q)
                roots.extend((numerator / slope, 2 * sf[i] / numerator))
        elif q:
            roots.append(-sf[i]/q)
        for d in roots:
            if 0 < d < dx:
                yield (float(x[i] + d), *_segment(sf[i], bm[i], q, slope, d))


def _linear_closure(
    x: np.ndarray, force_target: float, moment_target: float
) -> np.ndarray:
    """Linear curve ``a + c*(x - L/2)`` whose integral
    and double integral equal the targets (loading_computer closure device)."""
    phi = x - 0.5 * (x[0] + x[-1])
    ones = np.ones_like(x)
    a1 = _cumtrapz(ones, x)[-1]
    p1 = _cumtrapz(phi, x)[-1]
    a2 = _moment(ones, x)[-1]
    p2 = _moment(phi, x)[-1]
    det = a1 * p2 - p1 * a2
    if abs(det) < 1e-12:
        raise ValueError("degenerate station grid for closure correction")
    a = (force_target * p2 - p1 * moment_target) / det
    c = (a1 * moment_target - force_target * a2) / det
    return a + c * phi


# --------------------------------------------------------------------------- #
# Weight distribution builder
# --------------------------------------------------------------------------- #
def build_weight_curve(
    x: np.ndarray,
    distributed: list[DistributedWeight],
    points: list[PointWeight] | None = None,
) -> np.ndarray:
    """Weight per unit length (t/m) sampled at the stations ``x``.

    Each station carries the *cell-averaged* density over its tributary cell
    (``x_k ± dx/2``, clipped to the hull), so uniform blocks whose edges fall
    on the grid integrate exactly under the trapezoidal rule and density
    jumps are smeared over at most one grid interval. Point weights are
    smeared uniformly over ``extent_m`` (default one grid interval) centred
    on ``x_m`` and clipped to the hull.
    """
    length = float(x[-1] - x[0])
    dx = float(x[1] - x[0])
    if dx <= 0 or not np.allclose(np.diff(x), dx, rtol=1e-9, atol=0):
        raise ValueError("weight cells require a uniform increasing station grid")
    w = np.zeros_like(x, dtype=float)

    def add(density_at, x_start: float, x_end: float) -> None:
        for k in range(len(x)):
            cell_lo = max(float(x[0]), float(x[k]) - dx / 2.0)
            cell_hi = min(float(x[-1]), float(x[k]) + dx / 2.0)
            ov_lo = max(cell_lo, x_start)
            ov_hi = min(cell_hi, x_end)
            if ov_hi <= ov_lo:
                continue
            mid = 0.5 * (ov_lo + ov_hi)
            w[k] += density_at(mid) * (ov_hi - ov_lo) / (cell_hi - cell_lo)

    for item in distributed:
        if item.x_start_m < x[0] - 1e-9 or item.x_end_m > x[-1] + 1e-9:
            raise ValueError(f"{item.name!r} extends beyond the hull [0, {length}]")
        add(item.density_at, item.x_start_m, item.x_end_m)
    for item in points or []:
        extent = item.extent_m if item.extent_m else dx
        x0 = max(float(x[0]), item.x_m - extent / 2.0)
        x1 = min(float(x[-1]), item.x_m + extent / 2.0)
        if x1 <= x0:
            raise ValueError(f"point weight {item.name!r} lies outside the hull")
        density = item.weight_t / (x1 - x0)
        add(lambda _xi, _d=density: _d, x0, x1)
    return w


def condition_totals(
    distributed: list[DistributedWeight], points: list[PointWeight] | None = None
) -> tuple[float, float]:
    """Exact (continuous) total weight and LCG of the loading condition."""
    total = sum(it.weight_t for it in distributed)
    moment = sum(
        it.weight_t * (it.mid_m if it.lcg_m is None else it.lcg_m)
        for it in distributed
    )
    for it in points or []:
        total += it.weight_t
        moment += it.weight_t * it.x_m
    if total <= 0.0:
        raise ValueError("total condition weight must be positive")
    return total, moment / total


# --------------------------------------------------------------------------- #
# Buoyancy builders
# --------------------------------------------------------------------------- #
def buoyancy_box(x: np.ndarray, w_per_m: np.ndarray) -> tuple[np.ndarray, dict]:
    """Linear (trimmed box waterplane) buoyancy pinned to discrete closure."""
    _check_stations(x, w_per_m=w_per_m)
    force = _cumtrapz(w_per_m, x)[-1]
    moment = _moment(w_per_m, x)[-1]
    b = _linear_closure(x, force, moment)
    if float(np.min(b)) < 0.0:
        raise ValueError(
            "box-mode buoyancy goes negative — trim too extreme for a linear "
            "waterplane; use a hydrostatics_table"
        )
    return b, {"method": "box"}


def solve_waterline(
    stations: list[HydroStation],
    displacement_t: float,
    lcg_m: float,
    x: np.ndarray,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
    max_iter: int = 60,
    tolerance: float = 1e-10,
) -> tuple[np.ndarray, float, float]:
    """Solve the trimmed waterline against a Bonjean hydrostatics table.

    Finds end drafts ``(T_aft, T_fwd)`` (linear waterline) such that the
    integrated buoyancy equals the displacement and the LCB aligns with the
    LCG. Returns ``(buoyancy_per_m_t, t_aft, t_fwd)``.
    """
    stations = sorted(stations, key=lambda s: s.x_m)
    xs = np.array([s.x_m for s in stations])
    if xs[0] > x[0] + 1e-9 or xs[-1] < x[-1] - 1e-9:
        raise ValueError("hydrostatics stations must cover the full hull length")
    length = float(x[-1] - x[0])

    def buoyancy(t_aft: float, t_fwd: float) -> np.ndarray:
        drafts = t_aft + (t_fwd - t_aft) * (x - x[0]) / length
        areas_lo = np.empty_like(x)
        for k, xi in enumerate(x):
            j = int(np.searchsorted(xs, xi, side="right")) - 1
            j = min(max(j, 0), len(stations) - 2)
            s0, s1 = stations[j], stations[j + 1]
            t = max(float(drafts[k]), 0.0)
            frac = (float(xi) - s0.x_m) / (s1.x_m - s0.x_m)
            areas_lo[k] = (1.0 - frac) * s0.area_at(t) + frac * s1.area_at(t)
        return rho_t_m3 * areas_lo

    def residuals(t_aft: float, t_fwd: float) -> tuple[float, float]:
        b = buoyancy(t_aft, t_fwd)
        total = _cumtrapz(b, x)[-1]
        lcb = x[-1] - _moment(b, x)[-1] / total if total > 0 else 0.0
        return total - displacement_t, total * lcb - displacement_t * lcg_m

    # Initial guess: even-keel draft by bisection on the mean immersed area.
    t_max = min(s.drafts_m[-1] for s in stations)
    lo, hi = 0.0, t_max
    if _cumtrapz(buoyancy(hi, hi), x)[-1] < displacement_t:
        raise ValueError(
            "displacement exceeds the buoyancy available in the hydrostatics "
            "table — vessel floats deeper than the table covers"
        )
    for _ in range(80):
        mid = 0.5 * (lo + hi)
        if _cumtrapz(buoyancy(mid, mid), x)[-1] < displacement_t:
            lo = mid
        else:
            hi = mid
    t_aft = t_fwd = 0.5 * (lo + hi)

    scale_f = displacement_t
    scale_m = displacement_t * length
    for _ in range(max_iter):
        r1, r2 = residuals(t_aft, t_fwd)
        if abs(r1) <= tolerance * scale_f and abs(r2) <= tolerance * scale_m:
            return buoyancy(t_aft, t_fwd), t_aft, t_fwd
        step = max(1e-6, 1e-6 * max(t_aft, t_fwd, 1.0))
        r1a, r2a = residuals(t_aft + step, t_fwd)
        r1f, r2f = residuals(t_aft, t_fwd + step)
        j11, j12 = (r1a - r1) / step, (r1f - r1) / step
        j21, j22 = (r2a - r2) / step, (r2f - r2) / step
        det = j11 * j22 - j12 * j21
        if abs(det) < 1e-14:
            raise ValueError("waterline solve Jacobian is singular")
        d_aft = (-r1 * j22 + r2 * j12) / det
        d_fwd = (-r2 * j11 + r1 * j21) / det
        # Damp to keep drafts inside the table.
        damp = 1.0
        while damp > 1e-4:
            na, nf = t_aft + damp * d_aft, t_fwd + damp * d_fwd
            if max(na, nf) <= t_max and min(na, nf) > -t_max:
                break
            damp *= 0.5
        t_aft += damp * d_aft
        t_fwd += damp * d_fwd
    raise ValueError("waterline solve did not converge — check the hydrostatics table")


def buoyancy_hydrostatics_table(
    x: np.ndarray,
    w_per_m: np.ndarray,
    stations: list[HydroStation],
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> tuple[np.ndarray, dict]:
    displacement = _cumtrapz(w_per_m, x)[-1]
    lcg = x[-1] - _moment(w_per_m, x)[-1] / displacement
    b, t_aft, t_fwd = solve_waterline(stations, displacement, lcg, x, rho_t_m3)
    return b, {
        "method": "hydrostatics_table",
        "draft_aft_m": float(t_aft),
        "draft_fwd_m": float(t_fwd),
        "draft_mean_m": float(0.5 * (t_aft + t_fwd)),
        "trim_m": float(t_fwd - t_aft),  # positive = by the bow
    }


def buoyancy_direct(
    x: np.ndarray, x_b: np.ndarray, b_per_m: np.ndarray
) -> tuple[np.ndarray, dict]:
    if len(x_b) != len(b_per_m) or len(x_b) < 2:
        raise ValueError("direct buoyancy needs matching x/value lists (>= 2 points)")
    _check_stations(x)
    x_b = np.asarray(x_b, dtype=float)
    b_per_m = np.asarray(b_per_m, dtype=float)
    if not (np.isfinite(x_b).all() and np.isfinite(b_per_m).all()):
        raise ValueError("direct buoyancy positions and values must be finite")
    if np.any(np.diff(x_b) <= 0.0):
        raise ValueError("direct buoyancy positions must ascend")
    if np.any(b_per_m < 0.0):
        raise ValueError("direct buoyancy values must be >= 0 at every position")
    if x_b[0] > x[0] + 1e-9 or x_b[-1] < x[-1] - 1e-9:
        raise ValueError("direct buoyancy positions must cover the whole hull")
    return np.interp(x, x_b, b_per_m), {"method": "direct"}


# --------------------------------------------------------------------------- #
# Still-water SF/BM
# --------------------------------------------------------------------------- #
@dataclass(frozen=True)
class LoadStrip:
    """Uniform loads in t/m from the preceding end (initially x=0) to x_end_m."""

    x_end_m: float
    weight_t_per_m: float
    buoyancy_t_per_m: float


def still_water_from_strips(strips: Sequence[LoadStrip]) -> StillWaterResult:
    """Integrate contiguous uniform loads, including peaks between boundaries.

    Barrass & Derrett, Ship Stability for Masters and Mates, 6th ed.,
    ch. 51, Fig. 51.3. Use this package's positive-hogging convention.
    Paired stations at a load step retain both one-sided densities. Within
    each strip shear is linear, so trapezoids integrate both curves exactly.
    Require force and moment balance to 1e-9 relative to W and W*length.
    """
    stations = []
    start = shear = 0.0
    for strip in strips:
        end, w, b = strip.x_end_m, strip.weight_t_per_m, strip.buoyancy_t_per_m
        if not isfinite(end) or end <= start:
            raise ValueError("strip ends must be finite and strictly increasing from 0")
        if not (isfinite(w) and isfinite(b)) or min(w, b) < 0:
            raise ValueError("weight and buoyancy must be finite and nonnegative")
        stations.append((start, w, b))
        next_shear = shear + (w - b) * (end - start)
        if shear < 0 < next_shear or next_shear < 0 < shear:
            # An interior zero of shear is a stationary bending moment.
            stations.append((start - shear / (w - b), w, b))
        stations.append((end, w, b))
        start, shear = end, next_shear

    if not any(w > 0 for _, w, _ in stations):
        raise ValueError("load strips must give positive displacement")
    x, weight, buoyancy = np.asarray(stations).T
    result = still_water_sf_bm(
        x, weight, buoyancy, closure_correction=False, closure_tolerance=1e-9
    )
    if not result.closure_ok:
        raise ValueError("weight and buoyancy must balance in force and moment")
    return result


def still_water_sf_bm(
    x: np.ndarray,
    w_per_m: np.ndarray,
    b_per_m: np.ndarray,
    closure_correction: bool = True,
    closure_tolerance: float = DEFAULT_CLOSURE_TOLERANCE,
    equilibrium: dict | None = None,
) -> StillWaterResult:
    """Integrate the load curve and report SF/BM with closure diagnostics.

    The *raw* end residuals (before any correction) are reported as fractions
    of displacement / displacement*length; ``closure_ok`` compares them to
    ``closure_tolerance``. If ``closure_correction`` is set, a linear
    correction is added to the buoyancy so the discrete integrals close
    exactly (standard loadicator practice); the correction never hides a bad
    balance because the raw residuals are what is checked.
    """
    if not 0.0 < closure_tolerance < 1.0:
        raise ValueError("closure_tolerance must be a fraction between 0 and 1")
    _check_stations(x, w_per_m=w_per_m, b_per_m=b_per_m)
    x = np.asarray(x, dtype=float)
    w = np.asarray(w_per_m, dtype=float)
    b = np.asarray(b_per_m, dtype=float)
    length = float(x[-1] - x[0])
    displacement = float(_cumtrapz(w, x)[-1])
    lcg = float(x[-1] - _moment(w, x)[-1] / displacement)

    q_raw = w - b
    sf_raw = _cumtrapz(q_raw, x)
    bm_raw = _moment(q_raw, x, sf_raw)
    frac_sf = float(sf_raw[-1] / displacement)
    frac_bm = float(bm_raw[-1] / (displacement * length))
    closure_ok = abs(frac_sf) <= closure_tolerance and abs(frac_bm) <= closure_tolerance

    if closure_correction:
        b = b + _linear_closure(x, sf_raw[-1], bm_raw[-1])
        sf = _cumtrapz(w - b, x)
        bm = _moment(w - b, x, sf)
        # The linear correction enforces the free-end boundary exactly.
        sf[-1] = bm[-1] = 0.0
    else:
        sf, bm = sf_raw, bm_raw

    interior = list(_extrema(x, w - b, sf, bm))
    candidates = list(zip(x, sf, bm)) + interior
    x_sf, peak_sf, _ = max(candidates, key=lambda p: abs(p[1]))
    x_hog, _, hog = max(candidates, key=lambda p: p[2])
    x_sag, _, sag = min(candidates, key=lambda p: p[2])
    return StillWaterResult(
        x_m=tuple(float(v) for v in x),
        weight_per_m_t=tuple(float(v) for v in w),
        buoyancy_per_m_t=tuple(float(v) for v in b),
        shear_force_t=tuple(float(v) for v in sf),
        bending_moment_t_m=tuple(float(v) for v in bm),
        displacement_t=displacement,
        lcg_m=lcg,
        max_shear_t=float(peak_sf),
        x_max_shear_m=float(x_sf),
        max_hogging_t_m=max(float(hog), 0.0),
        x_max_hogging_m=float(x_hog),
        max_sagging_t_m=min(float(sag), 0.0),
        x_max_sagging_m=float(x_sag),
        closure_shear_fraction=frac_sf,
        closure_moment_fraction=frac_bm,
        closure_correction_applied=bool(closure_correction),
        closure_ok=bool(closure_ok),
        equilibrium=dict(equilibrium or {}),
        interior_extrema_m=tuple(p[0] for p in interior),
    )


# --------------------------------------------------------------------------- #
# Utilisation vs allowables at frames
# --------------------------------------------------------------------------- #
def assessment_grid(
    result: StillWaterResult, *curves: AllowableCurve | None, wave: WaveLoads | None = None
) -> list[tuple[str, float]]:
    """Sample stations, still-water extrema, allowable knots and rule breakpoints."""
    _check_stations(result.x_m)
    first, last = result.x_m[0], result.x_m[-1]
    positions = set(result.x_m).union(result.interior_extrema_m)
    if wave is not None:
        # UR S11 Rev.10 bending and both shear distribution breakpoints.
        for fraction in (.2, .3, .4, .6, .65, .7, .85, 1.0):
            knot = first + fraction * wave.length_m
            if knot <= last:
                positions.add(knot)
    for curve in curves:
        if curve is not None:
            positions.update(x for x in curve.x_m if first <= x <= last)
    positions.update(_utilization_stationary_points(result, sorted(positions), curves, wave))
    return [(f"x={x:g} m", x) for x in sorted(positions)]


def _utilization_stationary_points(
    result: StillWaterResult,
    positions: list[float],
    curves: Sequence[AllowableCurve | None],
    wave: WaveLoads | None,
) -> list[float]:
    """Interior points where |demand| / allowable can peak between two knots.

    ``positions`` hold every station, allowable knot and rule breakpoint, so on
    each interval the still-water shear is quadratic, the still-water moment
    cubic, the rule wave load linear and each allowable linear. A ratio
    p(t)/A(t) is stationary where p'(t) A(t) - p(t) A'(t) = 0, a polynomial of
    degree <= 3 in t. Its roots are added for every demand and every allowable
    side (and A = 1); extra samples cost nothing, a missing one hides a peak.
    """
    if len(positions) < 2:
        return []
    knots = np.asarray(positions, dtype=float)
    wv = None
    if wave is not None:
        wv = rule_wave_loads(knots, wave.beam_m, wave.block_coefficient, wave.length_m)
    t = np.linspace(0.0, 1.0, 4)
    found: list[float] = []
    for k, (a, b) in enumerate(zip(knots, knots[1:])):
        h = b - a
        if h <= 0.0:
            continue
        sw = [_at(result, a + ti * h) for ti in t]
        sf = np.array([v[0] for v in sw])
        bm = np.array([v[1] for v in sw])
        demands = [sf, bm]
        if wv is not None:
            for base, arr in ((sf, wv.shear_positive_t), (sf, wv.shear_negative_t),
                              (bm, wv.hogging_t_m), (bm, wv.sagging_t_m)):
                demands.append(base + arr[k] + (arr[k + 1] - arr[k]) * t)
        limits = [(1.0, 1.0)]
        for curve in curves:
            if curve is not None:
                for table in (curve.positive, curve.negative):
                    limits.append((float(np.interp(a, curve.x_m, table)),
                                   float(np.interp(b, curve.x_m, table))))
        for demand in demands:
            p = np.poly1d(np.polyfit(t, demand, 3))
            for a0, a1 in limits:
                g = p.deriv() * np.poly1d([a1 - a0, a0]) - p * (a1 - a0)
                if g.order < 1:
                    continue
                for root in g.r:
                    if abs(root.imag) <= 1e-9 and 0.0 < root.real < 1.0:
                        found.append(float(a + root.real * h))
    return found


def _row_status(utilizations: Sequence[float | None], limit: float) -> str:
    """A failed check governs; a check without an allowable cannot pass."""
    if any(u is not None and not within_limit(u, limit) for u in utilizations):
        return "fail"
    return "no-allowable" if None in utilizations else "pass"


def utilization_at_frames(
    result: StillWaterResult,
    frames: list[tuple[str, float]],
    allowable_sf: AllowableCurve | None = None,
    allowable_bm: AllowableCurve | None = None,
    utilization_limit: float = 1.0,
) -> list[FrameUtilization]:
    """Interpolate SF/BM and the allowable curves at the reporting frames."""
    _require_utilization_limit(utilization_limit)
    x = np.asarray(result.x_m)
    rows: list[FrameUtilization] = []
    for name, xf in frames:
        if not (x[0] - 1e-9 <= xf <= x[-1] + 1e-9):
            raise ValueError(f"frame {name!r} at x={xf} lies outside the hull")
        sf_f, bm_f = _at(result, xf)
        sf_allow = allowable_sf.limit_for(xf, sf_f) if allowable_sf else None
        bm_allow = allowable_bm.limit_for(xf, bm_f) if allowable_bm else None
        sf_util = abs(sf_f) / sf_allow if sf_allow else None
        bm_util = abs(bm_f) / bm_allow if bm_allow else None
        status = _row_status((sf_util, bm_util), utilization_limit)
        rows.append(
            FrameUtilization(
                frame=name, x_m=float(xf),
                shear_force_t=sf_f, shear_allowable_t=sf_allow,
                shear_utilization=sf_util,
                bending_moment_t_m=bm_f, bending_allowable_t_m=bm_allow,
                bending_utilization=bm_util, status=status,
            )
        )
    return rows


# --------------------------------------------------------------------------- #
# IACS UR S11 rule wave loads along the hull + total (sw + wave) utilisation
# --------------------------------------------------------------------------- #
def rule_wave_loads(
    x: np.ndarray,
    beam_m: float,
    block_coefficient: float,
    length_m: float | None = None,
) -> WaveLoads:
    """IACS UR S11 wave BM/SF envelopes sampled at the stations ``x``.

    Wave bending moment (UR S11 Rev.10 Dec 2020, S11.2.2.1, distribution factor
    M of Fig. 2): ``Mwv,hog(x) = +0.19 C L^2 B Cb M(x)``,
    ``Mwv,sag(x) = -0.11 C L^2 B (Cb + 0.7) M(x)`` (kN·m). Wave shear force
    (S11.2.2.2, factors F1/F2 of Figs. 3-4):
    ``Fwv(+)(x) = +0.30 F1(x) C L B (Cb + 0.7)``,
    ``Fwv(-)(x) = -0.30 F2(x) C L B (Cb + 0.7)`` (kN). ``Cb >= 0.6`` (rule
    floor). Values are converted to t / t·m for combination with the
    still-water curves.

    ``length_m`` defaults to the station span; supply the rule length L
    explicitly when it differs from the integration grid. SCREENING NOTE:
    these are the unrestricted-service rule envelopes; the class-approved
    loading manual governs any compliance conclusion.
    """
    _check_stations(x)
    x = np.asarray(x, dtype=float)
    span = float(x[-1]) - float(x[0])
    if not isfinite(span) or span <= 0.0:
        raise ValueError("stations x must have a finite positive span")
    length = span if length_m is None else _s11_scalar("length_m", length_m)
    beam_m = _s11_scalar("beam_m", beam_m)
    if beam_m <= 0.0:
        raise ValueError("beam_m must be positive")
    cb = rule_block_coefficient(block_coefficient)
    c = wave_coefficient(length)
    if length < 90.0:
        note = (
            f"L = {length:g} m is below the IACS UR S11 applicability range "
            "(90-500 m); wave coefficient C extrapolated from the 90-300 m "
            "branch — screening only"
        )
    elif length > 500.0:
        note = (
            f"L = {length:g} m is above the IACS UR S11 applicability range "
            "(90-500 m) — screening only"
        )
    else:
        note = "within IACS UR S11 length range (90-500 m)"

    bm_hog_amid = 0.19 * c * length**2 * beam_m * cb                 # kN·m
    bm_sag_amid = -0.11 * c * length**2 * beam_m * (cb + 0.7)        # kN·m
    sf_base = 0.30 * c * length * beam_m * (cb + 0.7)                # kN

    xi = np.clip((x - x[0]) / length, 0.0, 1.0)
    m_factor = np.array([bending_distribution_factor(v) for v in xi])
    f1 = np.array([shear_distribution_factor_f1(v, cb) for v in xi])
    f2 = np.array([shear_distribution_factor_f2(v, cb) for v in xi])

    # F2 can exceed unity for a full hull. Check the peak before scaling.
    peak_shear = sf_base * float(max(f1.max(), f2.max()))
    if not all(map(isfinite, (bm_hog_amid, bm_sag_amid, peak_shear))):
        raise ValueError("beam_m is too large for the wave loads")

    return WaveLoads(
        x_m=tuple(float(v) for v in x),
        length_m=length,
        beam_m=float(beam_m),
        block_coefficient=float(block_coefficient),
        rule_block_coefficient=cb,
        wave_coefficient=c,
        hogging_t_m=tuple(float(v) for v in bm_hog_amid * m_factor / G_M_S2),
        sagging_t_m=tuple(float(v) for v in bm_sag_amid * m_factor / G_M_S2),
        shear_positive_t=tuple(float(v) for v in sf_base * f1 / G_M_S2),
        shear_negative_t=tuple(float(v) for v in -sf_base * f2 / G_M_S2),
        applicability_note=note,
        length_applicable=wave_length_applicable(length),
    )


def total_utilization_at_frames(
    result: StillWaterResult,
    wave: WaveLoads,
    frames: list[tuple[str, float]],
    allowable_sf_total: AllowableCurve | None = None,
    allowable_bm_total: AllowableCurve | None = None,
    utilization_limit: float = 1.0,
) -> list[TotalFrameUtilization]:
    """Total still-water + S11 wave utilisation vs *total* allowable curves.

    The total allowable curves are the **seagoing** permissible SF/BM from
    the approved loading manual (still-water permissible plus the rule wave
    envelope, i.e. the combined limit the loadicator checks at sea); the
    plain still-water allowables of :func:`utilization_at_frames` remain the
    harbour/still-water screen. Both combinations per sign are screened —
    ``sw + wave(+)`` and ``sw + wave(-)`` — and each combined value is
    checked against the allowable table matching its own sign; the governing
    utilisation is reported. SCREENING TIER ONLY: the class-approved loading
    instrument governs compliance conclusions.
    """
    _require_utilization_limit(utilization_limit)
    x = np.asarray(result.x_m)
    if wave.x_m != result.x_m:
        raise ValueError("wave loads must be sampled on the still-water grid")
    # Evaluate the rule on the requested positions, even for a single strip.
    frames = list(frames)
    grid = np.unique([x[0], *(xf for _, xf in frames), x[-1]])
    if grid[0] < x[0] or grid[-1] > x[-1]:
        raise ValueError("frame lies outside the hull")
    sampled = rule_wave_loads(grid, wave.beam_m, wave.block_coefficient, wave.length_m)

    def _governing(
        x_f: float,
        combos: dict[str, float],
        allowable: AllowableCurve | None,
    ) -> tuple[float | None, str]:
        """Governing utilisation over the sign combinations at ``x_f``."""
        best: tuple[float, str] | None = None
        for label, value in combos.items():
            if allowable is None:
                continue
            limit = allowable.limit_for(x_f, value)
            util = abs(value) / limit
            if best is None or util > best[0]:
                best = (util, label)
        if best is None:
            # no allowable: report the larger-magnitude combination
            label = max(combos, key=lambda k: abs(combos[k]))
            return None, label
        return best

    rows: list[TotalFrameUtilization] = []
    for name, xf in frames:
        if not (x[0] - 1e-9 <= xf <= x[-1] + 1e-9):
            raise ValueError(f"frame {name!r} at x={xf} lies outside the hull")

        sf_f, bm_f = _at(result, xf)
        j = int(np.searchsorted(grid, xf))
        sf_wv_pos = sampled.shear_positive_t[j]
        sf_wv_neg = sampled.shear_negative_t[j]
        sf_tot_pos = sf_f + sf_wv_pos
        sf_tot_neg = sf_f + sf_wv_neg
        sf_util, sf_gov = _governing(
            xf,
            {"positive": sf_tot_pos, "negative": sf_tot_neg},
            allowable_sf_total,
        )

        bm_wv_hog = sampled.hogging_t_m[j]
        bm_wv_sag = sampled.sagging_t_m[j]
        bm_tot_hog = bm_f + bm_wv_hog
        bm_tot_sag = bm_f + bm_wv_sag
        bm_util, bm_gov = _governing(
            xf,
            {"hogging": bm_tot_hog, "sagging": bm_tot_sag},
            allowable_bm_total,
        )

        status = _row_status((sf_util, bm_util), utilization_limit)
        rows.append(
            TotalFrameUtilization(
                frame=name, x_m=float(xf),
                sw_shear_t=sf_f,
                wave_shear_positive_t=sf_wv_pos,
                wave_shear_negative_t=sf_wv_neg,
                total_shear_positive_t=sf_tot_pos,
                total_shear_negative_t=sf_tot_neg,
                shear_allowable_positive_t=(
                    allowable_sf_total.limit_for(xf, +1.0)
                    if allowable_sf_total else None
                ),
                shear_allowable_negative_t=(
                    allowable_sf_total.limit_for(xf, -1.0)
                    if allowable_sf_total else None
                ),
                shear_utilization=sf_util,
                governing_shear=sf_gov,
                sw_bending_t_m=bm_f,
                wave_hogging_t_m=bm_wv_hog,
                wave_sagging_t_m=bm_wv_sag,
                total_hogging_t_m=bm_tot_hog,
                total_sagging_t_m=bm_tot_sag,
                bending_allowable_hogging_t_m=(
                    allowable_bm_total.limit_for(xf, +1.0)
                    if allowable_bm_total else None
                ),
                bending_allowable_sagging_t_m=(
                    allowable_bm_total.limit_for(xf, -1.0)
                    if allowable_bm_total else None
                ),
                bending_utilization=bm_util,
                governing_bending=bm_gov,
                status=status,
            )
        )
    return rows


# --------------------------------------------------------------------------- #
# Section modulus
# --------------------------------------------------------------------------- #
def section_properties(
    elements: list[SectionElement], depth_m: float | None = None
) -> dict:
    """Neutral axis, inertia and deck/keel section moduli of a midship section.

    ``depth_m`` is the height of the deck extreme fibre above the keel and must
    be given: the highest element centroid is below it and would overstate the
    deck modulus. An element centred above ``depth_m`` raises that fibre.
    """
    if not elements:
        raise ValueError("section needs at least one element")
    if depth_m is None or not isfinite(depth_m) or depth_m <= 0.0:
        raise ValueError(
            "section depth_m is required, finite and positive (height of the "
            "deck extreme fibre above the keel)"
        )
    area = sum(e.area_m2 for e in elements)
    if area <= 0.0:
        raise ValueError("section area must be positive")
    z_na = sum(e.area_m2 * e.z_m for e in elements) / area
    inertia = sum(
        e.i_self_m4 + e.area_m2 * (e.z_m - z_na) ** 2 for e in elements
    )
    z_top = max(depth_m, *(e.z_m for e in elements))
    if z_top <= z_na or z_na <= 0.0:
        raise ValueError(
            "neutral axis outside (keel, depth) — check element z_m values"
        )
    return {
        "area_m2": area,
        "neutral_axis_m": z_na,
        "inertia_m4": inertia,
        "sm_deck_m3": inertia / (z_top - z_na),
        "sm_keel_m3": inertia / z_na,
    }


def section_modulus_screen(
    result: StillWaterResult,
    sm_deck_m3: float,
    sm_keel_m3: float | None,
    yield_mpa: float,
    sm_source: str,
    wave: dict | None = None,
) -> list[SectionModulusScreen]:
    """Screen deck/keel bending stress at the still-water hog/sag extremes.

    If ``wave`` supplies ``{"beam_m": ..., "block_coefficient": ...}`` (and
    optionally ``length_m``), the IACS UR S11 wave bending moment is combined
    with the still-water extreme per condition; otherwise the still-water
    moment alone is screened.
    """
    length = result.x_m[-1] - result.x_m[0]
    msw = {
        "hogging": result.max_hogging_t_m * G_M_S2,   # kN·m
        "sagging": result.max_sagging_t_m * G_M_S2,
    }
    mwv = {"hogging": 0.0, "sagging": 0.0}
    if wave:
        wbm = wave_bending_moment(
            wave.get("length_m", length),
            wave["beam_m"],
            wave["block_coefficient"],
        )
        mwv = {"hogging": wbm.hogging_kn_m, "sagging": wbm.sagging_kn_m}

    screens: list[SectionModulusScreen] = []
    moduli = [("deck", sm_deck_m3)]
    if sm_keel_m3 is not None:
        moduli.append(("keel", sm_keel_m3))
    for condition in ("hogging", "sagging"):
        total = msw[condition] + mwv[condition]
        for location, sm in moduli:
            screens.append(
                SectionModulusScreen(
                    location=location,
                    condition=condition,
                    moment_kn_m=total,
                    still_water_kn_m=msw[condition],
                    wave_kn_m=mwv[condition],
                    section_modulus_m3=sm,
                    sm_source=sm_source,
                    check=section_modulus_check(total, sm, yield_mpa),
                )
            )
    return screens
