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
from math import copysign, isfinite
from types import EllipsisType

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
from digitalmodel.common.validate import finite, finite_values, non_negative_values, positive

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

    Supply a finite position, increasing finite drafts and matching finite
    nonnegative areas. Areas interpolate linearly above the first draft.
    """

    x_m: float
    drafts_m: tuple[float, ...]
    areas_m2: tuple[float, ...]

    def __post_init__(self) -> None:
        object.__setattr__(self, "x_m", finite("station x_m values", self.x_m))
        drafts = finite_values("station drafts_m values", self.drafts_m)
        areas = non_negative_values("station areas_m2 values", self.areas_m2)
        if drafts.ndim != 1 or areas.shape != drafts.shape or drafts.size < 2:
            raise ValueError(
                f"station at x={self.x_m}: drafts_m/areas_m2 must be equal-"
                "length lists with at least 2 points"
            )
        object.__setattr__(self, "drafts_m", tuple(drafts))
        object.__setattr__(self, "areas_m2", tuple(areas))
        if np.any(np.diff(drafts) <= 0):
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


def _integrals(y, x, piecewise_linear, quadratic=...):
    """Cumulative first and second integrals on a nondecreasing finite axis.

    Supply one finite signed ordinate per station, a Python bool for exact
    integration and optionally one finite signed x² coefficient per interval.
    """
    _check_stations(x)
    x = np.asarray(x, dtype=float)
    y = finite_values("load", y)
    if y.shape != x.shape:
        raise ValueError("load needs one value per station")
    first = _cumtrapz(y, x)
    _require_flag("piecewise_linear", piecewise_linear)
    h = np.diff(x)
    if quadratic is not ...:
        k = finite_values("quadratic", quadratic)
        if k.shape != h.shape:
            raise ValueError("quadratic needs one coefficient per interval")
        if not piecewise_linear and np.any(k):
            raise ValueError("quadratic loads require exact integration")
        # The load differs from its chord by k t(t-h).
        first[1:] -= np.cumsum(k * h**3 / 6)
    if not piecewise_linear:
        return first, _cumtrapz(first, x)
    # Endpoint derivative correction is exact through cubic shear.
    second = np.zeros_like(first)
    second[1:] = np.cumsum(0.5 * h * (first[1:] + first[:-1]) - h**2 * np.diff(y) / 12)
    return first, second


def _first_moment(y: np.ndarray, x: np.ndarray, piecewise_linear: bool) -> float:
    """``∫ x y dx``; exact for piecewise-linear ``y`` when requested."""
    if not piecewise_linear:
        return float(_cumtrapz(y * x, x)[-1])
    x0, x1, y0, y1 = x[:-1], x[1:], y[:-1], y[1:]
    return float(np.sum((x1 - x0) * (2 * x0 * y0 + x0 * y1 + x1 * y0 + 2 * x1 * y1)) / 6.0)


def _require_flag(name: str, value: object) -> bool:
    if not isinstance(value, bool):
        raise ValueError(f"{name} must be true or false")
    return value


def stationary_points(
    x: np.ndarray,
    q: np.ndarray,
    sf: np.ndarray,
    shear_slope: np.ndarray | EllipsisType = ...,
    moment_slope: np.ndarray | EllipsisType = ...,
    *,
    quadratic: np.ndarray | EllipsisType = ...,
) -> np.ndarray:
    """Positions strictly between stations where a demand curve is stationary.

    By default ``q`` is linear. For a quadratic load supply its finite
    x² coefficient per interval in ``quadratic`` (``sf' = q``). The
    shear ``sf + s_i x`` is stationary where ``q = -s_i``; the moment
    ``bm + m_i x`` where ``sf = -m_i``. ``shear_slope`` and ``moment_slope``
    give one added slope per interval, for a wave curve that is linear
    between stations; omitted slopes are zero (still water alone).
    Supply finite real vectors with at least two nondecreasing stations,
    one load and shear per station and one value per interval for each
    supplied slope. Repeated stations represent the two faces of a step.
    """
    xs = finite_values("stations x", x)
    q = finite_values("load q", q)
    sf = finite_values("shear force", sf)
    n = xs.size - 1
    if xs.ndim != 1 or n < 1 or np.any(xs[1:] < xs[:-1]):
        raise ValueError("stations x must have at least two nondecreasing positions")
    if q.shape != xs.shape or sf.shape != xs.shape:
        raise ValueError("x, q and sf need one value per station")
    intervals = []
    for name, values in (
        ("shear_slope", shear_slope), ("moment_slope", moment_slope), ("quadratic", quadratic)
    ):
        arr = np.zeros(n) if values is ... else finite_values(name, values)
        if arr.shape != (n,):
            raise ValueError(f"{name} needs one value per interval")
        intervals.append(arr)
    shear_slope, moment_slope, quadratic = intervals
    found = []
    for i in range(n):
        h = xs[i + 1] - xs[i]
        if h <= 0.0:
            continue
        dq = q[i + 1] - q[i]
        roots = []
        if quadratic[i] != 0:
            # In u = (x-x_i)/h, the load is q_i + (dq-k)u + k u².
            k = quadratic[i] * h**2
            for polynomial in (
                [q[i] + shear_slope[i], dq - k, k],
                [sf[i] + moment_slope[i], h * q[i], h * (dq - k) / 2, h * k / 3],
            ):
                for root in np.polynomial.polynomial.polyroots(polynomial):
                    position = xs[i] + h * root.real
                    if root.imag == 0 and xs[i] < position < xs[i + 1]:
                        found.append(position)
            continue
        # Shear stationary: q_i + dq t / h + s = 0.
        if dq != 0.0:
            roots.append(-(q[i] + shear_slope[i]) * h / dq)
        # Moment stationary: sf_i + q_i t + dq t² / (2h) + m = 0.
        a, b, c = dq / (2.0 * h), q[i], sf[i] + moment_slope[i]
        if a == 0.0 and b != 0.0:
            roots.append(-c / b)
        elif a != 0.0:
            discriminant = b * b - 4.0 * a * c
            if discriminant >= 0.0:
                # For nearly constant q, subtracting similar magnitudes loses
                # the small root. Recover it from the product of the roots.
                s = -0.5 * (b + copysign(np.sqrt(discriminant), b))
                if s != 0.0:  # A double root at the left station adds nothing.
                    roots.extend((s / a, c / s))
        # Keep positions that remain strictly inside the interval once rounded.
        found.extend(p for p in (xs[i] + t for t in roots) if xs[i] < p < xs[i + 1])
    return np.asarray(sorted(set(float(v) for v in found)))


def _insert_stations(x, extra, *curves):
    """Add ``extra`` positions, each strictly inside one interval of ``x``.

    Each curve is interpolated linearly in the interval that holds the new
    position. At a repeated (step) station the right face starts the interval.
    """
    extra = np.sort(np.asarray(extra, dtype=float))
    if extra.size == 0:
        return (x, *curves)
    i = np.searchsorted(x, extra, side="right") - 1
    frac = (extra - x[i]) / (x[i + 1] - x[i])
    return (
        np.insert(x, i + 1, extra),
        *(np.insert(c, i + 1, c[i] + frac * (c[i + 1] - c[i])) for c in curves),
    )


def _linear_closure(
    x: np.ndarray, force_target: float, moment_target: float,
    piecewise_linear: bool = False,
) -> np.ndarray:
    """Linear curve ``a + c*(x - L/2)`` whose discrete integral and double
    integral equal the targets on a finite nondecreasing axis. Supply
    finite signed targets and a Python bool for exact integration."""
    _check_stations(x)
    x = np.asarray(x, dtype=float)
    force_target = finite("force_target", force_target)
    moment_target = finite("moment_target", moment_target)
    phi = x - 0.5 * (x[0] + x[-1])
    ones = np.ones_like(x)
    a1, a2 = (v[-1] for v in _integrals(ones, x, piecewise_linear))
    p1, p2 = (v[-1] for v in _integrals(phi, x, piecewise_linear))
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
def buoyancy_box(
    x: np.ndarray, w_per_m: np.ndarray, piecewise_linear: bool = False
) -> tuple[np.ndarray, dict]:
    """Linear (trimmed box waterplane) buoyancy pinned to discrete closure.

    ``piecewise_linear`` integrates the weight curve exactly as linear between
    stations, so its force and first moment are preserved. Supply finite
    nonnegative weights on a finite nondecreasing axis and a Python bool.
    """
    _require_flag("piecewise_linear", piecewise_linear)
    _check_stations(x, w_per_m=w_per_m)
    force, moment = _integrals(w_per_m, x, piecewise_linear)
    b = _linear_closure(x, force[-1], moment[-1], piecewise_linear)
    if float(np.min(b)) < 0.0:
        raise ValueError(
            "box-mode buoyancy goes negative — trim too extreme for a linear "
            "waterplane; use a hydrostatics_table"
        )
    return b, {"method": "box"}


def _buoyancy_curve(stations, x, t_aft, t_fwd, rho_t_m3):
    """Quadratic buoyancy on the hull span for a finite linear waterline.

    Ordered HydroStations cover the nondecreasing finite hull axis. Drafts
    may be signed (dry ends), and water density must be positive.
    """
    from scipy.interpolate import PPoly

    _check_stations(x)
    start, end = float(x[0]), float(x[-1])
    aft, fwd = finite("t_aft", t_aft), finite("t_fwd", t_fwd)
    rho = positive("rho_t_m3", rho_t_m3)
    slope = (fwd - aft) / positive("hull length", end - start)
    grid = [start]
    coefficients = []
    for left, right in zip(stations, stations[1:]):
        lo, hi = max(start, left.x_m), min(end, right.x_m)
        if hi <= lo:
            continue
        # Both adjacent sections are evaluated at the local draft. Either
        # table can change slope within this span, as can the dry-end clamp.
        cuts = {lo, hi}
        if slope:
            for draft in (0.0, *left.drafts_m, *right.drafts_m):
                cross = start + (draft - aft) / slope
                if lo < cross < hi:
                    cuts.add(cross)
        span = right.x_m - left.x_m
        for upper in sorted(cuts)[1:]:
            lower = grid[-1]
            t0 = max(0.0, aft + slope * (lower - start))
            t1 = max(0.0, aft + slope * (upper - start))
            l0, r0 = left.area_at(t0), right.area_at(t0)
            dl = (left.area_at(t1) - l0) / (upper - lower)
            dr = (right.area_at(t1) - r0) / (upper - lower)
            # Expand A_left + fraction * (A_right - A_left) about lower.
            frac = (lower - left.x_m) / span
            coefficients.append((
                (dr - dl) / span,
                dl + frac * (dr - dl) + (r0 - l0) / span,
                (1 - frac) * l0 + frac * r0,
            ))
            grid.append(upper)
    return PPoly(rho * np.asarray(coefficients).T, grid, extrapolate=False)


def solve_waterline(
    stations: list[HydroStation],
    displacement_t: float,
    lcg_m: float,
    x: np.ndarray,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
    max_iter: int = 60,
    tolerance: float = 1e-10,
    piecewise_linear: bool = False,
) -> tuple[np.ndarray, float, float]:
    """Solve the trimmed waterline against a Bonjean hydrostatics table.

    Finds end drafts ``(T_aft, T_fwd)`` (linear waterline) such that the
    integrated buoyancy equals the displacement and the LCB aligns with the
    LCG. Returns ``(buoyancy_per_m_t, t_aft, t_fwd)``. ``piecewise_linear``
    uses the exact interpolated table for balance, including draft crossings.

    Supply distinct HydroStations covering a finite nondecreasing axis of
    positive span, positive displacement, density and tolerance, finite LCG,
    a positive integer iteration count and a Python bool for the mode.
    """
    _require_flag("piecewise_linear", piecewise_linear)
    _check_stations(x)
    x = np.asarray(x, dtype=float)
    displacement_t = positive("displacement_t", displacement_t)
    rho_t_m3 = positive("rho_t_m3", rho_t_m3)
    lcg_m = finite("lcg_m", lcg_m)
    tolerance = positive("tolerance", tolerance)
    iterations = positive("max_iter", max_iter)
    if not iterations.is_integer():
        raise ValueError("max_iter must be an integer")
    if not isinstance(stations, (list, tuple)) or len(stations) < 2 or not all(
        isinstance(s, HydroStation) for s in stations
    ):
        raise ValueError("stations needs at least two HydroStations")
    stations = sorted(stations, key=lambda s: s.x_m)
    xs = np.array([s.x_m for s in stations])
    if np.any(np.diff(xs) <= 0):
        raise ValueError("duplicate hydrostatic station x_m")
    if xs[0] > x[0] or xs[-1] < x[-1]:
        raise ValueError("hydrostatics stations must cover the full hull length")
    length = positive("hull length", x[-1] - x[0])

    def residuals(t_aft: float, t_fwd: float) -> tuple[float, float]:
        curve = _buoyancy_curve(stations, x, t_aft, t_fwd, rho_t_m3)
        if piecewise_linear:
            force = curve.antiderivative()
            total = float(force(x[-1]))
            first = x[-1] * total - float(force.antiderivative()(x[-1]))
        else:
            b = np.maximum(curve(x), 0.0)
            total = _cumtrapz(b, x)[-1]
            first = _first_moment(b, x, False)
        return total - displacement_t, first - displacement_t * lcg_m

    # Initial guess: even-keel draft by bisection on the mean immersed area.
    t_max = min(s.drafts_m[-1] for s in stations)
    lo, hi = 0.0, t_max
    if residuals(hi, hi)[0] < 0:
        raise ValueError(
            "displacement exceeds the buoyancy available in the hydrostatics "
            "table — vessel floats deeper than the table covers"
        )
    for _ in range(80):
        mid = 0.5 * (lo + hi)
        if residuals(mid, mid)[0] < 0:
            lo = mid
        else:
            hi = mid
    t_aft = t_fwd = 0.5 * (lo + hi)

    scale_f = displacement_t
    scale_m = displacement_t * length
    for _ in range(int(iterations)):
        r1, r2 = residuals(t_aft, t_fwd)
        if abs(r1) <= tolerance * scale_f and abs(r2) <= tolerance * scale_m:
            curve = _buoyancy_curve(stations, x, t_aft, t_fwd, rho_t_m3)
            return np.maximum(curve(x), 0.0), t_aft, t_fwd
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
    piecewise_linear: bool = False,
) -> tuple[np.ndarray, dict]:
    """Buoyancy from the waterline that matches displacement and LCG.

    ``piecewise_linear`` takes the weight's first moment exactly for a curve
    linear between stations, so a specified block LCG is preserved. Supply
    finite nonnegative weights on the solve_waterline axis with positive
    total weight. Stations and density follow solve_waterline.
    """
    _require_flag("piecewise_linear", piecewise_linear)
    _check_stations(x, w_per_m=w_per_m)
    x, w_per_m = np.asarray(x, dtype=float), np.asarray(w_per_m, dtype=float)
    displacement = positive("displacement_t", _cumtrapz(w_per_m, x)[-1])
    lcg = _first_moment(w_per_m, x, piecewise_linear) / displacement
    b, t_aft, t_fwd = solve_waterline(
        stations, displacement, lcg, x, rho_t_m3, piecewise_linear=piecewise_linear
    )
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
    piecewise_linear: bool = False,
    *,
    buoyancy_quadratic: np.ndarray | EllipsisType = ...,
) -> StillWaterResult:
    """Integrate the load curve and report SF/BM with closure diagnostics.

    The *raw* end residuals (before any correction) are reported as fractions
    of displacement / displacement*length; ``closure_ok`` compares them to
    ``closure_tolerance``. If ``closure_correction`` is set, a linear
    correction is added to the buoyancy so the discrete integrals close
    exactly (standard loadicator practice); the correction never hides a bad
    balance because the raw residuals are what is checked.

    ``piecewise_linear`` treats weight and buoyancy as linear between
    stations. Shear is then integrated exactly and bending moment exactly as
    the integral of a quadratic shear, the LCG exactly as a first moment, and
    each interior point where shear or moment is stationary is added as a
    station. With this mode, an optional finite x² coefficient per interval
    in ``buoyancy_quadratic`` represents a trimmed table exactly. The default
    keeps trapezoidal integration of both curves.

    Supply a nondecreasing finite station vector of positive span, matching
    nonnegative finite densities, positive displacement, Python Boolean
    flags and a finite tolerance strictly between zero and one.
    """
    _require_flag("closure_correction", closure_correction)
    _require_flag("piecewise_linear", piecewise_linear)
    closure_tolerance = finite("closure_tolerance", closure_tolerance)
    if not 0.0 < closure_tolerance < 1.0:
        raise ValueError("closure_tolerance must be a fraction between 0 and 1")
    _check_stations(x, w_per_m=w_per_m, b_per_m=b_per_m)
    x = np.asarray(x, dtype=float)
    w = np.asarray(w_per_m, dtype=float)
    b = np.asarray(b_per_m, dtype=float)
    length = positive("hull length", x[-1] - x[0])
    displacement = positive("displacement_t", _cumtrapz(w, x)[-1])
    lcg = _first_moment(w, x, piecewise_linear) / displacement

    h = np.diff(x)
    curvature = np.zeros_like(h)
    if buoyancy_quadratic is not ...:
        curvature = finite_values("buoyancy_quadratic", buoyancy_quadratic)
        if not piecewise_linear or curvature.shape != h.shape:
            raise ValueError("buoyancy_quadratic needs one coefficient per interval in exact mode")
        # A parabola first touches zero when k h² = (√b_left + √b_right)².
        bound = (np.sqrt(b[:-1]) + np.sqrt(b[1:])) ** 2
        if np.any(curvature * h**2 > bound * (1 + 32 * np.finfo(float).eps)):
            raise ValueError("buoyancy goes negative between stations")

    sf, bm = _integrals(w - b, x, piecewise_linear, -curvature)
    frac_sf = float(sf[-1] / displacement)
    frac_bm = float(bm[-1] / (displacement * length))
    closure_ok = abs(frac_sf) <= closure_tolerance and abs(frac_bm) <= closure_tolerance

    if closure_correction:
        b = b + _linear_closure(x, sf[-1], bm[-1], piecewise_linear)
        sf, bm = _integrals(w - b, x, piecewise_linear, -curvature)
    if piecewise_linear:
        extra = stationary_points(x, w - b, sf, quadratic=-curvature)
        if extra.size:
            i = np.searchsorted(x, extra, side="right") - 1
            delta = curvature[i] * (extra - x[i]) * (extra - x[i + 1])
            x, w, b = _insert_stations(x, extra, w, b)
            b[np.searchsorted(x, extra)] += delta
            curvature = np.insert(curvature, i, curvature[i])
            sf, bm = _integrals(w - b, x, piecewise_linear, -curvature)

    i_sf = int(np.argmax(np.abs(sf)))
    i_hog = int(np.argmax(bm))
    i_sag = int(np.argmin(bm))
    return StillWaterResult(
        x_m=tuple(float(v) for v in x),
        weight_per_m_t=tuple(float(v) for v in w),
        buoyancy_per_m_t=tuple(float(v) for v in b),
        shear_force_t=tuple(float(v) for v in sf),
        bending_moment_t_m=tuple(float(v) for v in bm),
        displacement_t=displacement,
        lcg_m=lcg,
        max_shear_t=float(sf[i_sf]),
        x_max_shear_m=float(x[i_sf]),
        max_hogging_t_m=max(float(bm[i_hog]), 0.0),
        x_max_hogging_m=float(x[i_hog]),
        max_sagging_t_m=min(float(bm[i_sag]), 0.0),
        x_max_sagging_m=float(x[i_sag]),
        closure_shear_fraction=frac_sf,
        closure_moment_fraction=frac_bm,
        closure_correction_applied=bool(closure_correction),
        closure_ok=bool(closure_ok),
        equilibrium=dict(equilibrium or {}),
    )


# --------------------------------------------------------------------------- #
# Utilisation vs allowables at frames
# --------------------------------------------------------------------------- #
def assessment_grid(
    result: StillWaterResult, *curves: AllowableCurve | None
) -> list[tuple[str, float]]:
    """Every station and allowable knot on the hull, as ``(name, x)`` frames.

    This includes resolved demand extrema. With varying allowables,
    utilisation can still peak between sampled positions.
    """
    _check_stations(result.x_m)
    first, last = result.x_m[0], result.x_m[-1]
    positions = set(result.x_m)
    for curve in curves:
        if curve is not None:
            positions.update(x for x in curve.x_m if first <= x <= last)
    return [(f"x={x:g} m", x) for x in sorted(positions)]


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
    sf = np.asarray(result.shear_force_t)
    bm = np.asarray(result.bending_moment_t_m)
    rows: list[FrameUtilization] = []
    for name, xf in frames:
        if not (x[0] - 1e-9 <= xf <= x[-1] + 1e-9):
            raise ValueError(f"frame {name!r} at x={xf} lies outside the hull")
        sf_f = float(np.interp(xf, x, sf))
        bm_f = float(np.interp(xf, x, bm))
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

    xi = np.clip((x - x[0]) / span, 0.0, 1.0)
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
    sf = np.asarray(result.shear_force_t)
    bm = np.asarray(result.bending_moment_t_m)
    wv_hog = np.asarray(wave.hogging_t_m)
    wv_sag = np.asarray(wave.sagging_t_m)
    wv_sf_pos = np.asarray(wave.shear_positive_t)
    wv_sf_neg = np.asarray(wave.shear_negative_t)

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

        sf_f = float(np.interp(xf, x, sf))
        sf_wv_pos = float(np.interp(xf, x, wv_sf_pos))
        sf_wv_neg = float(np.interp(xf, x, wv_sf_neg))
        sf_tot_pos = sf_f + sf_wv_pos
        sf_tot_neg = sf_f + sf_wv_neg
        sf_util, sf_gov = _governing(
            xf,
            {"positive": sf_tot_pos, "negative": sf_tot_neg},
            allowable_sf_total,
        )

        bm_f = float(np.interp(xf, x, bm))
        bm_wv_hog = float(np.interp(xf, x, wv_hog))
        bm_wv_sag = float(np.interp(xf, x, wv_sag))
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
