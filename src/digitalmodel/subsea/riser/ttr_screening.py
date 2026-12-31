"""Top-tensioned riser (TTR) static screen, first slice (#3947).

Covers one uniform outer casing on a TLP or spar with optional inner strings
(inner casing, tubing) that add weight but no bending stiffness:

* submerged weight per metre by Archimedes' principle: steel and contents in
  air minus the seawater displaced by the outer diameter; all non-steel area
  inside the outer casing holds one contents density;
* effective tension ``T(z) = T_base + w_s z`` with ``z`` from the wellhead,
  and tension factor ``TF = T_top / (w_s L)``;
* lateral response from
  :func:`digitalmodel.drilling_riser.riser_response.solve_static_response`
  with pinned ends and the effective tension varying linearly from ``T_base``
  at the wellhead to ``T_top`` (#4860). ``screening_tension_n`` keeps the base
  tension, the lowest tension in the string;
* geometric stroke component ``sqrt(L^2 + X^2) - L``, evaluated as
  ``X^2 / (hypot(L, X) + L)`` to avoid cancellation.

API STD 2RD is the method basis. The minimum tension factor and the stroke
capacity are caller inputs; this module holds no engineering default.
SI units throughout.
"""
from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

import numpy as np

from digitalmodel.drilling_riser.riser_response import RiserResponse, solve_static_response
from digitalmodel.drilling_riser.riser_response_base_spring import solve_static_response_base_spring
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.riser.ttr_tensioner import NOT_ESTABLISHED as _TENSIONER_GAPS
from digitalmodel.subsea.riser.ttr_tensioner import tensioner_stiffness_n_per_m, tensioner_tension_n

#: Standard acceleration of gravity [m/s^2], 3rd CGPM (1901).
STANDARD_GRAVITY = 9.80665

NOT_ESTABLISHED = (
    "Elastic stretch change under offset is not established; total stroke demand is not reported.",
    "Clamped stress joint at the wellhead is not established; both ends are pinned.",
    "Pressure end-cap and hoop stress and von Mises utilisation are not established.",
    "Dynamic tensioner response is not established.",
    "Keel-joint contact is not established.",
    "VIV and fatigue are not established.",
)

#: Gaps when the stress joint at the wellhead is a rotational spring (#7292).
BASE_SPRING_NOT_ESTABLISHED = (
    NOT_ESTABLISHED[0],
    "The stress-joint taper is not modelled: the wellhead end is a rotational spring of "
    "caller-supplied stiffness under one uniform EI; stress-joint section stresses are not reported.",
) + NOT_ESTABLISHED[2:]


@dataclass(frozen=True)
class TTRScreenResult:
    """Static screen result (SI units)."""

    submerged_weight_n_per_m: float
    total_submerged_weight_n: float
    top_tension_n: float
    base_tension_n: float
    tension_factor: float
    minimum_tension_factor: float
    screening_tension_n: float
    effective_tension_n: np.ndarray
    response: RiserResponse
    geometric_stroke_m: float
    stroke_capacity_m: float
    #: Rotational stiffness of the wellhead end [N.m/rad]: 0 pinned, inf clamped (#7292).
    base_rotational_stiffness_nm_per_rad: float = 0.0
    #: Moment at the wellhead end, ``k_theta * angle_lower`` [N.m]; 0 when pinned.
    base_moment_nm: float = 0.0
    not_established: tuple[str, ...] = NOT_ESTABLISHED

    @property
    def tension_factor_within_criterion(self) -> bool:
        return within_limit(self.minimum_tension_factor, self.tension_factor)

    @property
    def base_tension_positive(self) -> bool:
        return self.base_tension_n > 0.0

    @property
    def geometric_stroke_ratio(self) -> float:
        """Geometric stroke component over stroke capacity (not total demand)."""
        return self.geometric_stroke_m / self.stroke_capacity_m


def _annulus_area(od_m: float, wall_m: float) -> float:
    if od_m <= 0 or wall_m <= 0 or 2.0 * wall_m >= od_m:
        raise ValueError(f"wall thickness {wall_m} m must be positive and below half of OD {od_m} m")
    return math.pi / 4.0 * (od_m**2 - (od_m - 2.0 * wall_m) ** 2)


def submerged_weight_n_per_m(
    *,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
) -> float:
    """Return immersed weight [N/m] for concentric strings in any order.

    Dimensions in metres and steel and seawater densities must be finite
    and positive. Contents density may also be zero. Each wall is thinner
    than half its OD. Inner strings are (OD, wall) pairs with clearance
    inside the next larger bore, or an empty sequence.
    """
    outer_diameter_m = validate.positive("outer_diameter_m", outer_diameter_m)
    wall_thickness_m = validate.positive("wall_thickness_m", wall_thickness_m)
    steel_density_kg_m3 = validate.positive("steel_density_kg_m3", steel_density_kg_m3)
    contents_density_kg_m3 = validate.non_negative("contents_density_kg_m3", contents_density_kg_m3)
    seawater_density_kg_m3 = validate.positive("seawater_density_kg_m3", seawater_density_kg_m3)
    pairs = validate.finite_values("inner_strings", inner_strings)
    if pairs.shape != (0,) and (pairs.ndim != 2 or pairs.shape[1] != 2):
        raise ValueError(f"inner_strings must be (OD, wall) pairs in m, got shape {pairs.shape}")
    bore_d = outer_diameter_m - 2.0 * wall_thickness_m
    outer_steel = _annulus_area(outer_diameter_m, wall_thickness_m)
    inner_steel = 0.0
    available = bore_d
    for od, wall in sorted(pairs.tolist(), reverse=True):
        if od >= available:
            raise ValueError(f"inner string OD {od} m does not fit the {available} m bore")
        inner_steel += _annulus_area(od, wall)
        available = od - 2.0 * wall
    contents = math.pi / 4.0 * bore_d**2 - inner_steel
    displaced = math.pi / 4.0 * outer_diameter_m**2
    mass = steel_density_kg_m3 * (outer_steel + inner_steel) + contents_density_kg_m3 * contents
    return STANDARD_GRAVITY * (mass - seawater_density_kg_m3 * displaced)


def screen_ttr(
    *,
    length_m: float,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    youngs_modulus_pa: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
    top_offset_m: float,
    current_load_n_per_m: float,
    minimum_tension_factor: float,
    stroke_capacity_m: float,
    top_tension_n: float | None = None,
    tension_factor: float | None = None,
    n_nodes: int = 201,
    base_rotational_stiffness_nm_per_rad: float | None = None,
) -> TTRScreenResult:
    """Screen one TTR; give exactly one of ``top_tension_n`` or ``tension_factor``.

    ``base_rotational_stiffness_nm_per_rad`` (N.m/rad, caller input, no default
    value held here) makes the wellhead end a rotational spring for a stress
    joint: ``EI y''(0) = k_theta y'(0)``; ``math.inf`` clamps it. ``None`` keeps
    the pinned end (#7292).

    Accepted inputs (checked with :mod:`digitalmodel.common.validate`; a
    boolean, None, complex, timedelta, datetime, masked value or text raises
    TypeError, a value outside its domain ValueError): lengths, diameters,
    walls, the steel and seawater densities, Young's modulus, the tension
    inputs, the minimum tension factor and the stroke capacity are finite and
    positive; the contents density finite and nonnegative; ``top_offset_m`` and
    ``current_load_n_per_m`` finite of either sign; the base stiffness, when
    given, nonnegative or ``math.inf``; ``n_nodes`` a whole number of at least
    3; ``inner_strings`` finite positive (OD, wall) pairs (#8218).
    """
    if (top_tension_n is None) == (tension_factor is None):
        raise ValueError("give exactly one of top_tension_n or tension_factor")
    length_m = validate.positive("length_m", length_m)
    outer_diameter_m = validate.positive("outer_diameter_m", outer_diameter_m)
    wall_thickness_m = validate.positive("wall_thickness_m", wall_thickness_m)
    steel_density_kg_m3 = validate.positive("steel_density_kg_m3", steel_density_kg_m3)
    youngs_modulus_pa = validate.positive("youngs_modulus_pa", youngs_modulus_pa)
    contents_density_kg_m3 = validate.non_negative("contents_density_kg_m3", contents_density_kg_m3)
    seawater_density_kg_m3 = validate.positive("seawater_density_kg_m3", seawater_density_kg_m3)
    top_offset_m = validate.finite("top_offset_m", top_offset_m)
    current_load_n_per_m = validate.finite("current_load_n_per_m", current_load_n_per_m)
    minimum_tension_factor = validate.positive("minimum_tension_factor", minimum_tension_factor)
    stroke_capacity_m = validate.positive("stroke_capacity_m", stroke_capacity_m)
    if top_tension_n is not None:
        top_tension_n = validate.positive("top_tension_n", top_tension_n)
    else:
        tension_factor = validate.positive("tension_factor", tension_factor)
    if base_rotational_stiffness_nm_per_rad is not None:
        k = validate.real("base_rotational_stiffness_nm_per_rad", base_rotational_stiffness_nm_per_rad)
        if math.isnan(k) or k < 0:
            raise ValueError(f"base_rotational_stiffness_nm_per_rad must be nonnegative or inf, got {k!r}")
        base_rotational_stiffness_nm_per_rad = k
    validate.positive("n_nodes", n_nodes)  # refuses bool, timedelta64, NaN and text
    if not isinstance(n_nodes, (int, np.integer)):
        raise ValueError(f"n_nodes must be a whole number, got {n_nodes!r}")
    n_nodes = int(n_nodes)
    pairs = validate.finite_values("inner_strings", inner_strings)
    if pairs.shape != (0,) and (pairs.ndim != 2 or pairs.shape[1] != 2):
        raise ValueError(f"inner_strings must be (OD, wall) pairs in m, got shape {pairs.shape}")
    if (pairs <= 0).any():
        raise ValueError("inner_strings OD and wall must be finite and positive")
    inner_strings = [(float(od), float(wall)) for od, wall in pairs.reshape(-1, 2)]
    w_s = submerged_weight_n_per_m(
        outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
        inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
        contents_density_kg_m3=contents_density_kg_m3,
        seawater_density_kg_m3=seawater_density_kg_m3)
    if w_s <= 0:
        raise ValueError(f"submerged weight {w_s:.3f} N/m is not positive; tension factor undefined")
    total = w_s * length_m
    t_top = float(top_tension_n) if top_tension_n is not None else float(tension_factor) * total
    t_base = t_top - total
    if t_base <= 0:
        raise ValueError(f"base effective tension {t_base:.1f} N is not positive")
    bore_d = outer_diameter_m - 2.0 * wall_thickness_m
    ei = youngs_modulus_pa * math.pi / 64.0 * (outer_diameter_m**4 - bore_d**4)
    k_theta = 0.0
    base_moment = 0.0
    gaps = NOT_ESTABLISHED
    if base_rotational_stiffness_nm_per_rad is None:
        response = solve_static_response(
            length_m=length_m, top_offset_m=top_offset_m, tension_n=t_top, ei_nm2=ei,
            current_load_n_per_m=current_load_n_per_m, n_nodes=n_nodes,
            bottom_tension_n=t_base)
    else:
        k_theta = float(base_rotational_stiffness_nm_per_rad)
        response, base_moment = solve_static_response_base_spring(
            length_m=length_m, top_offset_m=top_offset_m, tension_n=t_top,
            bottom_tension_n=t_base, ei_nm2=ei,
            line_load_n_per_m=current_load_n_per_m,
            base_rotational_stiffness_nm_per_rad=k_theta, n_nodes=n_nodes)
        gaps = BASE_SPRING_NOT_ESTABLISHED
    x = float(top_offset_m)
    return TTRScreenResult(
        submerged_weight_n_per_m=w_s,
        total_submerged_weight_n=total,
        top_tension_n=t_top,
        base_tension_n=t_base,
        tension_factor=t_top / total,
        minimum_tension_factor=float(minimum_tension_factor),
        screening_tension_n=t_base,
        effective_tension_n=t_base + w_s * response.z_m,
        response=response,
        geometric_stroke_m=x * x / (math.hypot(length_m, x) + length_m),
        stroke_capacity_m=float(stroke_capacity_m),
        base_rotational_stiffness_nm_per_rad=k_theta,
        base_moment_nm=base_moment,
        not_established=gaps,
    )


#: Rod motion of a direct-acting tensioner when the riser top travels down
#: relative to the host. Push-up cylinders sit below the tension ring, so the
#: rods retract; pull-up cylinders hang above it, so the rods extend.
ROD_MOTION_ON_RISER_DOWN = {"push_up": "retract", "pull_up": "extend"}

TENSIONER_NOT_ESTABLISHED = (
    "Elastic stretch is not included in the tensioner stroke; only the geometric component and host set-down are.",
    "Clamped stress joint at the wellhead is not established; both ends are pinned.",
    "Pressure end-cap and hoop stress and von Mises utilisation are not established.",
    "Dynamic tensioner response is not established; the tensioner is a static gas spring.",
    "Keel-joint contact is not established.",
    "VIV and fatigue are not established.",
) + _TENSIONER_GAPS

#: Gaps when the elastic stretch change is coupled into the tensioner stroke:
#: the first rigid-riser line is replaced by the limits of the stretch model.
TENSIONER_STRETCH_NOT_ESTABLISHED = (
    "Elastic stretch counts the outer casing only; inner strings are assumed to carry no tension change. "
    "If they share it, the model overstates the magnitude of elastic length change and "
    "understates stroke magnitude. It understates top tension during gas compression "
    "and overstates it during expansion. "
    "Pressure and thermal stretch changes and the stretch of the bent shape beyond first order are not established.",
) + TENSIONER_NOT_ESTABLISHED[1:]


@dataclass(frozen=True)
class TTRTensionerScreenResult:
    """Static screen with the top tension taken from a hydropneumatic tensioner (SI units).

    ``tensioner_stroke_m`` is the riser-top travel down relative to the host,
    the stroke that compresses the tensioner gas: the geometric stroke
    component less the host set-down, and less the elastic stretch change
    ``elastic_stretch_change_m`` when ``elastic_stretch_included``. ``screen``
    is the static screen at the tensioner tension for that stroke.
    """

    screen: TTRScreenResult
    arrangement: str
    rod_motion: str
    nominal_tension_factor: float
    nominal_top_tension_n: float
    host_set_down_m: float
    tensioner_stroke_m: float
    tensioner_stiffness_n_per_m: float
    elastic_stretch_included: bool = False
    elastic_stretch_change_m: float = 0.0
    not_established: tuple[str, ...] = TENSIONER_NOT_ESTABLISHED

    @property
    def tensioner_stroke_ratio(self) -> float:
        """Stroke magnitude over the stroke capacity (travel available from nominal)."""
        return abs(self.tensioner_stroke_m) / self.screen.stroke_capacity_m

    @property
    def tensioner_stroke_within_capacity(self) -> bool:
        return within_limit(abs(self.tensioner_stroke_m), self.screen.stroke_capacity_m)


def screen_ttr_with_tensioner(
    *,
    length_m: float,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    youngs_modulus_pa: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
    top_offset_m: float,
    current_load_n_per_m: float,
    minimum_tension_factor: float,
    stroke_capacity_m: float,
    nominal_tension_factor: float,
    host_set_down_m: float,
    arrangement: str,
    nominal_gas_pressure_pa: float,
    gas_volume_m3: float,
    polytropic_exponent: float,
    n_nodes: int = 201,
    elastic_stretch: bool = False,
) -> TTRTensionerScreenResult:
    """Screen one TTR with the top tension from a direct-acting hydropneumatic tensioner.

    The tensioner holds ``nominal_tension_factor * w_s * L`` at nominal stroke
    (no offset, no set-down). Under a top offset ``X`` and host set-down
    ``s_d`` the riser top travels down relative to the host by
    ``(sqrt(L^2 + X^2) - L) - s_d``; downward travel compresses the gas in
    either arrangement, so tension rises and the tensioner restores the riser.
    ``arrangement`` (``push_up`` or ``pull_up``) sets only whether the rods
    retract or extend. Every gas input is the caller's.

    With ``elastic_stretch`` the riser stretch change couples into the stroke.
    A tension change ``dT = T(d) - T0`` at the top changes the effective
    tension by ``dT`` at every elevation (the submerged weight is unchanged),
    so the outer casing stretches by ``e = dT L / (E A_s)`` with ``A_s`` its
    steel area. The stretch lifts the riser top, so the stroke solves

    ``d = (sqrt(L^2 + X^2) - L) - s_d - (T(d) - T0) L / (E A_s)``,

    the gas spring and the riser in series. The residual rises monotonically
    in ``d``, so the root is unique and lies between zero and the rigid-riser
    stroke; it is found by bisection. Without ``elastic_stretch`` the riser is
    rigid in the stroke, as before.

    Accepted inputs (checked with :mod:`digitalmodel.common.validate`; a
    bool, NumPy bool, None, NaN, infinity, text, complex, masked, datetime or
    timedelta value is refused for every number): ``length_m``,
    ``outer_diameter_m``, ``wall_thickness_m``, ``steel_density_kg_m3``,
    ``youngs_modulus_pa``, ``seawater_density_kg_m3``,
    ``minimum_tension_factor``, ``stroke_capacity_m``,
    ``nominal_tension_factor`` and the three gas inputs are finite and
    positive; ``contents_density_kg_m3`` is finite and nonnegative;
    ``top_offset_m``, ``current_load_n_per_m`` and ``host_set_down_m`` are
    finite and of either sign; ``inner_strings`` is empty or (OD, wall) pairs,
    each finite and positive; ``n_nodes`` is a Python or NumPy integer of at
    least 3; ``arrangement`` is ``"push_up"`` or ``"pull_up"``;
    ``elastic_stretch`` is ``True`` or ``False``.
    """
    if not isinstance(arrangement, str) or arrangement not in ROD_MOTION_ON_RISER_DOWN:
        raise ValueError(f"arrangement must be one of {tuple(ROD_MOTION_ON_RISER_DOWN)}, got {arrangement!r}")
    if not isinstance(elastic_stretch, bool):
        raise ValueError("elastic_stretch must be True or False")
    length_m = validate.positive("length_m", length_m)
    outer_diameter_m = validate.positive("outer_diameter_m", outer_diameter_m)
    wall_thickness_m = validate.positive("wall_thickness_m", wall_thickness_m)
    steel_density_kg_m3 = validate.positive("steel_density_kg_m3", steel_density_kg_m3)
    youngs_modulus_pa = validate.positive("youngs_modulus_pa", youngs_modulus_pa)
    contents_density_kg_m3 = validate.non_negative("contents_density_kg_m3", contents_density_kg_m3)
    seawater_density_kg_m3 = validate.positive("seawater_density_kg_m3", seawater_density_kg_m3)
    top_offset_m = validate.finite("top_offset_m", top_offset_m)
    current_load_n_per_m = validate.finite("current_load_n_per_m", current_load_n_per_m)
    minimum_tension_factor = validate.positive("minimum_tension_factor", minimum_tension_factor)
    stroke_capacity_m = validate.positive("stroke_capacity_m", stroke_capacity_m)
    nominal_tension_factor = validate.positive("nominal_tension_factor", nominal_tension_factor)
    host_set_down_m = validate.finite("host_set_down_m", host_set_down_m)
    nominal_gas_pressure_pa = validate.positive("nominal_gas_pressure_pa", nominal_gas_pressure_pa)
    gas_volume_m3 = validate.positive("gas_volume_m3", gas_volume_m3)
    polytropic_exponent = validate.positive("polytropic_exponent", polytropic_exponent)
    validate.positive("n_nodes", n_nodes)  # refuses bool, timedelta64, NaN and text
    if not isinstance(n_nodes, (int, np.integer)):
        raise ValueError(f"n_nodes must be a whole number, got {n_nodes!r}")
    n_nodes = int(n_nodes)
    pairs = validate.finite_values("inner_strings", inner_strings)
    if pairs.shape != (0,) and (pairs.ndim != 2 or pairs.shape[1] != 2):
        raise ValueError(f"inner_strings must be (OD, wall) pairs in m, got shape {pairs.shape}")
    if (pairs <= 0).any():
        raise ValueError("inner_strings OD and wall must be finite and positive")
    inner_strings = [(float(od), float(wall)) for od, wall in pairs.reshape(-1, 2)]
    w_s = submerged_weight_n_per_m(
        outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
        inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
        contents_density_kg_m3=contents_density_kg_m3,
        seawater_density_kg_m3=seawater_density_kg_m3)
    if w_s <= 0:
        raise ValueError(f"submerged weight {w_s:.3f} N/m is not positive; tension factor undefined")
    t0 = nominal_tension_factor * w_s * length_m
    x = top_offset_m
    stroke = x * x / (math.hypot(length_m, x) + length_m) - host_set_down_m
    gas = {"nominal_tension_n": t0, "nominal_gas_pressure_pa": nominal_gas_pressure_pa,
           "gas_volume_m3": gas_volume_m3, "polytropic_exponent": polytropic_exponent}
    stretch = 0.0
    if elastic_stretch:
        compliance = length_m / (youngs_modulus_pa * _annulus_area(outer_diameter_m, wall_thickness_m))
        stroke = _stretch_coupled_stroke(stroke, t0, compliance, gas)
        stretch = (tensioner_tension_n(stroke, **gas) - t0) * compliance
    screen = screen_ttr(
        length_m=length_m, outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
        inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
        youngs_modulus_pa=youngs_modulus_pa, contents_density_kg_m3=contents_density_kg_m3,
        seawater_density_kg_m3=seawater_density_kg_m3, top_offset_m=top_offset_m,
        current_load_n_per_m=current_load_n_per_m, minimum_tension_factor=minimum_tension_factor,
        stroke_capacity_m=stroke_capacity_m, top_tension_n=tensioner_tension_n(stroke, **gas),
        n_nodes=n_nodes)
    return TTRTensionerScreenResult(
        screen=screen,
        arrangement=arrangement,
        rod_motion=ROD_MOTION_ON_RISER_DOWN[arrangement],
        nominal_tension_factor=float(nominal_tension_factor),
        nominal_top_tension_n=t0,
        host_set_down_m=float(host_set_down_m),
        tensioner_stroke_m=stroke,
        tensioner_stiffness_n_per_m=tensioner_stiffness_n_per_m(stroke, **gas),
        elastic_stretch_included=elastic_stretch,
        elastic_stretch_change_m=stretch,
        not_established=TENSIONER_STRETCH_NOT_ESTABLISHED if elastic_stretch else TENSIONER_NOT_ESTABLISHED,
    )


def _stretch_coupled_stroke(rigid_stroke_m: float, t0: float, compliance_m_per_n: float,
                            gas: dict) -> float:
    """Root of ``d - rigid + (T(d) - T0) c`` by bisection between 0 and ``rigid``.

    The residual is strictly increasing in ``d``: it is ``-rigid`` at zero and
    ``(T(rigid) - T0) c`` at ``rigid``, of opposite sign. A rigid stroke that
    would exhaust the gas is bracketed below the gas limit instead.
    """
    if rigid_stroke_m == 0.0:
        return 0.0

    def residual(d: float) -> float:
        return d - rigid_stroke_m + (tensioner_tension_n(d, **gas) - t0) * compliance_m_per_n

    lo, hi = sorted((0.0, rigid_stroke_m))
    gas_limit = gas["gas_volume_m3"] * gas["nominal_gas_pressure_pa"] / t0
    if hi >= gas_limit:
        hi = gas_limit * (1.0 - 1e-12)
        if residual(hi) < 0.0:
            raise ValueError("the stroke exhausts the tensioner gas before the riser stretch balances it")
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if residual(mid) > 0.0:
            hi = mid
        else:
            lo = mid
        if hi - lo <= 1e-13 * max(1.0, abs(rigid_stroke_m)):
            break
    return 0.5 * (lo + hi)
