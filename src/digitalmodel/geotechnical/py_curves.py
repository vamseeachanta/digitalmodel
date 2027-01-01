# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Soft-clay load-transfer backbones and a small lateral pile check solver.

Units: m, kN, kPa, kN/m³, EI in kN m². No empirical soil parameter is selected
automatically. Sources and applicability are recorded in
``docs/domains/geotechnical/soft-clay-pile-analysis.md``.

These are single-direction backbones, not hysteretic constitutive models.
API RP 2GEO, first edition (2011), soft-clay lateral/axial guidance is a
normative cross-reference only: compliance is NOT_EVALUATED.

The soft-clay constants of ``soft_clay_py`` were verified against API RP
2A-WSD, 21st edition (December 2000) with Supplement 3 (October 2007), 6.8.2
and 6.8.3, which give the same values (``citations/edition_evidence.yaml``,
``api-rp-2a-wsd-2000-pile-soil``). That includes the default minimum
transition depth: API RP 2A-WSD 6.8.2 says minimum values of XR should be
about 2.5 pile diameters, and the code applies exactly XR >= 2.5 D. That
statement rests on the held-copy check of that record (text layer); it is not
confirmed at a public source. ``soft_clay_py(..., api_xr_minimum=False)`` drops
that minimum and gives XR = 6D/(gamma'D/su + J) with no minimum, the Matlock
form of FHWA/RD-85/106 (1986), p. 78 (confirmed by the second reader). That
DNV-OS-J101 (2011) App. F B201 gives the same unfloored form is assumed: the
clause was not read at a public or held source. That basis goes past the API
recommendation (#5993).
"""

from __future__ import annotations

from bisect import bisect_right
from dataclasses import dataclass
import math
import numbers
from typing import Any, Literal, Mapping, Sequence

from digitalmodel.common import validate
from digitalmodel.geotechnical.database_schema import Quantity


def _is_number(value: object) -> bool:
    # NumPy timedelta64 is a numbers.Real; only integer and floating dtypes are numbers here.
    dtype_kind = getattr(getattr(value, "dtype", None), "kind", "f")
    return isinstance(value, numbers.Real) and not isinstance(value, bool) and dtype_kind in "iuf"


def _number(value: float, name: str, *, positive: bool = False) -> float:
    if not _is_number(value):  # NumPy integer and float scalars too (#5987)
        raise ValueError(f"{name} must be a finite number")
    try:
        value = float(value)
    except OverflowError as error:  # an int too large for a float (F32)
        raise ValueError(f"{name} must be a finite number") from error
    if not math.isfinite(value) or (value <= 0 if positive else value < 0):
        bound = "positive" if positive else "nonnegative"
        raise ValueError(f"{name} must be finite and {bound}")
    return float(value)


def _signed(value: float, name: str) -> float:
    if not _is_number(value):  # NumPy integer and float scalars too (#5987)
        raise ValueError(f"{name} must be a finite number")
    try:
        value = float(value)
    except OverflowError as error:  # an int too large for a float (F32)
        raise ValueError(f"{name} must be finite") from error
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite")
    return float(value)


def degradation_factor(cycles: float, exponent: float) -> float:
    """Return N**(-b), with both N and b explicitly supplied.

    Power-law degradation-index form requested for cyclic clay studies
    (1978 cyclic-clay study; see the calibration gap in the documentation).
    No material calibration or plasticity-index correlation is implied.
    N>=1; b>=0. A numerically exhausted material is rejected, not floored.
    """
    cycles = _number(cycles, "cycles", positive=True)
    exponent = _number(exponent, "exponent")
    if cycles < 1:
        raise ValueError("cycles must be at least one")
    factor = cycles ** (-exponent)
    if factor == 0:
        raise ValueError("degradation factor underflow; material exhausted")
    return factor


@dataclass(frozen=True)
class CyclicDegradation:
    """Independent user-calibrated strength and secant-stiffness exponents."""

    cycles: float
    strength_exponent: float
    stiffness_exponent: float

    def __post_init__(self) -> None:
        degradation_factor(self.cycles, self.strength_exponent)
        degradation_factor(self.cycles, self.stiffness_exponent)

    @property
    def strength_factor(self) -> float:
        """Return the multiplier on undrained strength or axial resistance."""
        return degradation_factor(self.cycles, self.strength_exponent)

    @property
    def stiffness_factor(self) -> float:
        """Return the multiplier on secant stiffness at homologous points."""
        return degradation_factor(self.cycles, self.stiffness_exponent)


@dataclass(frozen=True)
class Curve:
    """Piecewise-linear backbone, with a constant tail after the last point.

    ``symmetric`` gives odd reflection for lateral/shaft springs. Otherwise
    negative displacements carry zero resistance (compression-only toe).
    Axial resistances are stresses, not integrated pile forces.
    """

    displacements_m: tuple[float, ...]
    resistances: tuple[float, ...]
    resistance_unit: str
    symmetric: bool

    def __post_init__(self) -> None:
        # Freeze the arrays as floats before subtraction on a falling branch.
        for name in ("displacements_m", "resistances"):
            values = _sequence(getattr(self, name), name)
            object.__setattr__(self, name, tuple(_number(v, name) for v in values))
        if len(self.displacements_m) < 2 or len(self.displacements_m) != len(self.resistances):
            raise ValueError("curve needs matching arrays with at least two points")
        if self.displacements_m[0] != 0 or self.resistances[0] != 0:
            raise ValueError("curve must start at the origin")
        if any(b <= a for a, b in zip(self.displacements_m, self.displacements_m[1:])):
            raise ValueError("displacements must be strictly increasing")
        if self.resistance_unit not in ("kN/m", "kPa"):
            raise ValueError("unsupported resistance unit")
        if not isinstance(self.symmetric, bool):
            raise ValueError("symmetric must be a boolean")

    def resistance_at(self, displacement_m: float) -> float:
        """Interpolate the supplied backbone, preserving the force sign."""
        value = _signed(displacement_m, "displacement_m")
        if value < 0 and not self.symmetric:
            return 0.0
        x = abs(value)
        i = bisect_right(self.displacements_m, x)
        if i == len(self.displacements_m):
            resistance = self.resistances[-1]
        else:
            a, b = self.displacements_m[i - 1:i + 1]
            pa, pb = self.resistances[i - 1:i + 1]
            resistance = pa + (pb - pa) * ((x - a) / (b - a))
        return math.copysign(resistance, value)


@dataclass(frozen=True)
class SoftClay:
    """Required submerged soft-clay inputs; J and eps50 have no defaults."""

    su_kpa: float
    effective_unit_weight_kn_m3: float
    eps50: float
    j: float

    def __post_init__(self) -> None:
        for name in ("su_kpa", "eps50", "j"):
            object.__setattr__(self, name, _number(getattr(self, name), name, positive=True))
        object.__setattr__(self, "effective_unit_weight_kn_m3",
                           _number(self.effective_unit_weight_kn_m3, "effective_unit_weight_kn_m3"))


@dataclass(frozen=True)
class SoftClayPY:
    """Lateral curve plus its normalization and transition depth."""

    curve: Curve
    ultimate_kn_m: float
    y50_m: float
    transition_depth_m: float


def soft_clay_py(
    soil: SoftClay,
    *,
    depth_m: float,
    diameter_m: float,
    displacements_m: Sequence[float],
    cyclic: bool = False,
    degradation: CyclicDegradation | None = None,
    effective_stress_kpa: float | None = None,
    api_xr_minimum: bool = True,
) -> SoftClayPY:
    """Generate a submerged soft-clay p-y backbone, sampled at caller points.

    OTC 1204 (1970), public reproduction: OpenPile py_curves.matlock_1970
    notes, Ultimate resistance / Strain normalization / Transition zone /
    cyclic formulation. Constants 3, 9, 2.5, 6, 0.5, 8, 3, 12, 15 and 0.72
    below come from those equations. The exact cube root replaces the
    reproduction's rounded exponent 0.33. Capping the initial cyclic branch
    at 0.72 resolves its rounded junction without a force discontinuity.
    The transition depth is zr = max(6D/(gamma'D/su + J), 2.5D): API RP
    2A-WSD 6.8.2 recommends a minimum of about 2.5 pile diameters (held-copy
    check, not confirmed at a public source). With ``api_xr_minimum=False``
    the minimum is dropped, as in FHWA/RD-85/106 (1986), p. 78 (DNV-OS-J101
    (2011) App. F B201 assumed, clause not read); the cyclic tail can
    then exceed the API-basis value (#5993). zr affects only cyclic samples
    with y > 3yc. The code applies exactly 2.5D. A zr that is not finite and
    positive (gamma'D/su overflowing to inf) raises ValueError.

    For layered soils pass integrated effective stress; the transition-depth
    approximation uses average gamma'=sigma'/z. It is not a layered failure
    analysis. Strength degradation recomputes pu and zr. Scaling y50 by
    (pu_N/pu_1)/stiffness_factor gives the requested secant-stiffness factor
    at homologous static backbone points. Cyclic tail geometry also changes.
    """
    z = _number(depth_m, "depth_m")
    d = _number(diameter_m, "diameter_m", positive=True)
    if not isinstance(cyclic, bool):
        raise ValueError("cyclic must be a boolean")
    if not isinstance(api_xr_minimum, bool):
        raise ValueError("api_xr_minimum must be a boolean")
    if degradation is not None and not isinstance(degradation, CyclicDegradation):
        raise ValueError("degradation must be a CyclicDegradation or None")
    stress = _number(soil.effective_unit_weight_kn_m3 * z if effective_stress_kpa is None
                     else effective_stress_kpa, "effective_stress_kpa")
    if z == 0 and stress != 0:
        raise ValueError("effective stress at mudline must be zero")
    strength_factor = degradation.strength_factor if degradation else 1.0
    stiffness_factor = degradation.stiffness_factor if degradation else 1.0
    su = _number(soil.su_kpa * strength_factor, "degraded su", positive=True)

    def ultimate(strength: float) -> float:
        return min((3 * strength + stress) * d + soil.j * strength * z,
                   9 * strength * d)

    pu = _number(ultimate(su), "ultimate resistance", positive=True)
    baseline_pu = _number(ultimate(soil.su_kpa), "baseline ultimate resistance", positive=True)
    yc = _number(2.5 * soil.eps50 * d * (pu / baseline_pu) / stiffness_factor,
                 "degraded y50", positive=True)
    gamma = stress / z if z else soil.effective_unit_weight_kn_m3
    zr = 6 * d / (gamma * d / su + soil.j)
    if api_xr_minimum:
        zr = max(zr, 2.5 * d)
    zr = validate.positive("transition depth", zr)
    values = []
    for displacement in displacements_m:
        r = _number(displacement, "displacement_m") / yc
        if not cyclic:
            normalized = min(0.5 * r ** (1 / 3), 1.0)
        elif r <= 3:
            normalized = min(0.5 * r ** (1 / 3), 0.72)
        else:
            depth_ratio = min(z / zr, 1.0)
            fraction = min((r - 3) / 12, 1.0)
            normalized = 0.72 * (1 - (1 - depth_ratio) * fraction)
        values.append(pu * normalized)
    curve = Curve(tuple(displacements_m), tuple(values), "kN/m", True)
    return SoftClayPY(curve, pu, yc, zr)


def _normalized_points(points: Sequence[tuple[float, float]]) -> tuple[tuple[float, ...], tuple[float, ...]]:
    try:
        x, p = zip(*points, strict=True)
    except (ValueError, TypeError) as error:
        raise ValueError("normalized table needs pairs") from error
    checked = Curve(tuple(x), tuple(p), "kPa", True)
    if p[-1] != 1 or any(b < a for a, b in zip(p, p[1:])):
        raise ValueError("normalized mobilization must increase to unity")
    return checked.displacements_m, checked.resistances


def _axial_scaled_curve(
    x: Sequence[float], p: Sequence[float], symmetric: bool,
    degradation: CyclicDegradation | None,
) -> Curve:
    # F31: a falsy non-None value (0, False) was silently ignored, and any other
    # non-CyclicDegradation raised AttributeError.
    if degradation is not None and not isinstance(degradation, CyclicDegradation):
        raise ValueError("degradation must be a CyclicDegradation or None")
    strength = degradation.strength_factor if degradation else 1.0
    stiffness = degradation.stiffness_factor if degradation else 1.0
    return Curve(tuple(v * strength / stiffness for v in x),
                 tuple(v * strength for v in p), "kPa", symmetric)


def clay_tz(
    *, ultimate_kpa: float, diameter_m: float,
    normalized_points: Sequence[tuple[float, float]], residual_ratio: float,
    residual_displacement_ratio: float,
    degradation: CyclicDegradation | None = None,
) -> Curve:
    """Scale a caller-supplied t-z table and append an explicit residual point.

    Inputs are (z/D, t/tult) pairs increasing from the origin to peak unity.
    API RP 2GEO (2011), axial load-transfer guidance: table conformance is
    NOT_EVALUATED; no licensed table is embedded. Piecewise-linear shape and
    residual extension follow the public OpenPile tz_curves backbone approach.
    The residual location and ratio are required engineering selections.
    """
    ultimate = _number(ultimate_kpa, "ultimate_kpa", positive=True)
    diameter = _number(diameter_m, "diameter_m", positive=True)
    residual = _number(residual_ratio, "residual_ratio")
    end = _number(residual_displacement_ratio, "residual_displacement_ratio", positive=True)
    x, p = _normalized_points(normalized_points)
    if residual > 1 or end <= x[-1]:
        raise ValueError("residual ratio must be <=1 and residual slip beyond peak")
    return _axial_scaled_curve(
        tuple(v * diameter for v in x + (end,)),
        tuple(v * ultimate for v in p + (residual,)), True, degradation,
    )


def clay_qz(
    *, ultimate_kpa: float, diameter_m: float,
    normalized_points: Sequence[tuple[float, float]],
    degradation: CyclicDegradation | None = None,
) -> Curve:
    """Scale a caller-supplied compression-only q-z table, returning kPa.

    Table pairs are (z/D, q/qult). API RP 2GEO (2011) table conformance is
    NOT_EVALUATED. The caller supplies the ultimate stress from a separately
    assessed toe-capacity calculation; no bearing factor is assumed here.
    Multiply the resulting stress by the appropriate toe area outside this API.
    """
    ultimate = _number(ultimate_kpa, "ultimate_kpa", positive=True)
    diameter = _number(diameter_m, "diameter_m", positive=True)
    x, p = _normalized_points(normalized_points)
    return _axial_scaled_curve(tuple(v * diameter for v in x),
                               tuple(v * ultimate for v in p), False, degradation)


def clay_tz_kraft(
    *, ultimate_kpa: float, diameter_m: float, shear_modulus_kpa: float,
    load_ratios: Sequence[float], influence_radius_ratio: float,
    curve_factor: float, residual_ratio: float, residual_slip_m: float,
    degradation: CyclicDegradation | None = None,
) -> Curve:
    """Generate an axial shaft backbone using the public 1981 load-transfer equation.

    Source: OpenPile tz_curves.kraft_modification, public equation expression:
    z = t D/(2 G) ln[(R - Rf t/tult)/(1 - Rf t/tult)].
    R is influence radius / pile radius; R>1 and 0<=Rf<1.
    All curve-fitting and residual parameters are required; none of that
    implementation's empirical defaults or fixed residual slips is adopted.
    The residual slip is an increment beyond peak before degradation scaling.
    """
    ultimate = _number(ultimate_kpa, "ultimate_kpa", positive=True)
    diameter = _number(diameter_m, "diameter_m", positive=True)
    modulus = _number(shear_modulus_kpa, "shear_modulus_kpa", positive=True)
    radius = _number(influence_radius_ratio, "influence_radius_ratio", positive=True)
    fitting = _number(curve_factor, "curve_factor")
    residual = _number(residual_ratio, "residual_ratio")
    slip = _number(residual_slip_m, "residual_slip_m", positive=True)
    if radius <= 1 or fitting >= 1 or residual > 1:
        raise ValueError("require R>1, 0<=Rf<1, and 0<=residual_ratio<=1")
    try:
        ratios = tuple(load_ratios)
    except TypeError as error:  # F33: a number or None raised TypeError
        raise ValueError("load_ratios must be a sequence from zero to unity") from error
    if len(ratios) < 2 or ratios[0] != 0 or ratios[-1] != 1:
        raise ValueError("load_ratios must run from zero to unity")
    for ratio in ratios:
        _number(ratio, "load_ratio")
    if any(b <= a for a, b in zip(ratios, ratios[1:])):
        raise ValueError("load_ratios must increase strictly")
    t = tuple(r * ultimate for r in ratios)
    z = tuple(ti * diameter / (2 * modulus) *
              math.log((radius - fitting * r) / (1 - fitting * r))
              for r, ti in zip(ratios, t))
    return _axial_scaled_curve(z + (z[-1] + slip,),
                               t + (residual * ultimate,), True, degradation)


@dataclass(frozen=True)
class ClayLayer:
    """Explicit depth bounds below mudline and optional database row provenance."""

    top_m: float
    bottom_m: float
    soil: SoftClay
    source_row_ids: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(self, "top_m", _number(self.top_m, "top_m"))
        object.__setattr__(self, "bottom_m", _number(self.bottom_m, "bottom_m", positive=True))
        if not isinstance(self.soil, SoftClay):
            raise ValueError("soil must be a SoftClay instance")
        if self.bottom_m <= self.top_m:
            raise ValueError("layer bottom must be below its top")
        object.__setattr__(self, "source_row_ids", tuple(self.source_row_ids))


def clay_layer_from_database(
    *, top_m: float, bottom_m: float, quantities: Mapping[str, Quantity],
    selections_si: Mapping[str, float],
) -> ClayLayer:
    """Adapt explicitly selected database quantities without inferring a profile.

    Required keys: su (Pa), effective_unit_weight (N/m³), eps50 and j
    (dimensionless). Every selection is explicit, including a scalar row.
    Ranges require a selection inside the printed bounds; qualifiers and
    unavailable conversions are rejected by Quantity.in_si(). Rows must name
    the same soil unit. The caller assigns physical meaning and depth bounds;
    arbitrary database parameter labels and printed depth text are not parsed.
    """
    names = ("su", "effective_unit_weight", "eps50", "j")
    units = ("Pa", "N/m**3", "dimensionless", "dimensionless")
    if set(quantities) != set(names) or set(selections_si) != set(names):
        raise ValueError("all four quantities and explicit selections are required")
    values, provenance, soil_units = [], [], set()
    for name, unit in zip(names, units):
        quantity = quantities[name]
        if quantity.qualifier or quantity.source.read_status != "read":
            raise ValueError(f"{name}: qualified or unread database input")
        numeric = quantity.in_si()
        selected = _number(selections_si[name], name)
        if numeric.unit != unit:
            raise ValueError(f"{name}: incompatible SI unit")
        available = False
        if numeric.value is not None:
            available = selected == numeric.value
        elif numeric.minimum is not None and numeric.maximum is not None:
            available = numeric.minimum <= selected <= numeric.maximum
        if not available:
            raise ValueError(f"{name}: selection is outside the available database value")
        values.append(selected)
        provenance.append(quantity.parent_row_id)
        soil_units.add(quantity.row.soil_unit)
    if len(soil_units) != 1:
        raise ValueError("database quantities must describe one soil unit")
    # Exact SI prefix conversion (kilo=10³), not an empirical soil coefficient.
    soil = SoftClay(values[0] / 1000, values[1] / 1000, values[2], values[3])
    return ClayLayer(top_m, bottom_m, soil, tuple(provenance))


@dataclass(frozen=True)
class CurveFamily:
    """Depth-major tuples ready for a lateral beam spring discretization."""

    depths_m: tuple[float, ...]
    curves: tuple[Curve, ...]
    layer_indices: tuple[int, ...]
    source_row_ids: tuple[tuple[str, ...], ...]

    @property
    def resistance_arrays(self) -> tuple[tuple[float, ...], ...]:
        """Return depth-major p arrays in kN/m on the common displacement grid."""
        return tuple(curve.resistances for curve in self.curves)


def _sequence(value: Any, name: str) -> tuple:
    """Return the items of an iterable argument, refusing a non-iterable one."""
    try:
        return tuple(value)
    except TypeError as error:
        raise ValueError(f"{name} must be a sequence") from error


def assemble_py_family(
    *, layers: Sequence[ClayLayer], depths_m: Sequence[float], diameter_m: float,
    displacements_m: Sequence[float], cyclic: bool = False,
    degradation: CyclicDegradation | None = None,
) -> CurveFamily:
    """Integrate effective overburden through an explicit contiguous clay profile.

    Layer interfaces belong to the deeper layer; the final bottom is included.
    This applies local homogeneous-clay backbones at each station, using the
    integrated overburden and average effective unit weight for zr. Layered
    wedge mechanisms, group effects and monopile calibration are NOT_EVALUATED.
    """
    # F34: a non-sequence argument raised TypeError and a non-ClayLayer item
    # raised AttributeError; both are input errors like the other checks.
    layers = _sequence(layers, "layers")
    depths = _sequence(depths_m, "depths_m")
    grid = _sequence(displacements_m, "displacements_m")
    if not all(isinstance(layer, ClayLayer) for layer in layers):
        raise ValueError("layers must hold ClayLayer items")
    if not layers or layers[0].top_m != 0:
        raise ValueError("profile must start at mudline")
    if any(a.bottom_m != b.top_m for a, b in zip(layers, layers[1:])):
        raise ValueError("profile must be contiguous without overlaps")
    if not depths:
        raise ValueError("depths must not be empty")
    depths = tuple(_number(depth, "depth_m") for depth in depths)
    if any(b <= a for a, b in zip(depths, depths[1:])) or depths[-1] > layers[-1].bottom_m:
        raise ValueError("depths must increase inside the profile")
    tops = tuple(layer.top_m for layer in layers)
    curves, indices, provenance = [], [], []
    for depth in depths:
        index = bisect_right(tops, depth) - 1
        layer = layers[index]
        stress = sum(max(0, min(depth, item.bottom_m) - item.top_m) *
                     item.soil.effective_unit_weight_kn_m3 for item in layers[:index + 1])
        result = soft_clay_py(layer.soil, depth_m=depth, diameter_m=diameter_m,
                             displacements_m=grid, cyclic=cyclic, degradation=degradation,
                             effective_stress_kpa=stress)
        curves.append(result.curve)
        indices.append(index)
        provenance.append(layer.source_row_ids)
    return CurveFamily(depths, tuple(curves), tuple(indices), tuple(provenance))


@dataclass(frozen=True)
class LateralPileResult:
    """Converged displacements, signed soil reactions and equilibrium errors."""

    depths_m: tuple[float, ...]
    displacements_m: tuple[float, ...]
    soil_reaction_kn_m: tuple[float, ...]
    iterations: int
    residual_kn: float
    force_balance_kn: float
    moment_balance_kn_m: float
    base_shear_kn: float = 0.0
    base_moment_kn_m: float = 0.0
    distributed_moment_kn_m_per_m: tuple[float, ...] = ()
    element_rotation_rad: tuple[float, ...] = ()


def _check_spring(spring: Any, component: str, deformation: str, resistance: str) -> None:
    if (getattr(spring, "component", None) != component
            or getattr(spring, "deformation_unit", None) != deformation
            or getattr(spring, "resistance_unit", None) != resistance):
        raise ValueError(f"{component} spring requires {deformation} and {resistance}")


def _initial_slope(spring: Any) -> float:
    """Origin slope of a backbone spring (Curve or any deformations/resistances pair)."""
    xs = getattr(spring, "deformations", None) or spring.displacements_m
    return spring.resistances[1] / xs[1]


def _secant(spring: Any, value: float, scale: float = 1.0) -> float:
    return (scale * spring.resistance_at(value) / value if value
            else scale * _initial_slope(spring))


def _band_solve(diagonal: Sequence[float], first: Sequence[float],
                second: Sequence[float], rhs: Sequence[float]) -> list[float]:
    """Solve a symmetric positive-definite pentadiagonal system by LDLᵀ."""
    n = len(diagonal)
    pivots, l1, l2, forward = [0.0] * n, [0.0] * n, [0.0] * n, list(rhs)
    for i in range(n):
        if i >= 2:
            l2[i] = second[i] / pivots[i - 2]
        if i >= 1:
            cross = l2[i] * pivots[i - 2] * l1[i - 1] if i >= 2 else 0.0
            l1[i] = (first[i] - cross) / pivots[i - 1]
        pivots[i] = diagonal[i]
        if i >= 1:
            pivots[i] -= l1[i] ** 2 * pivots[i - 1]
            forward[i] -= l1[i] * forward[i - 1]
        if i >= 2:
            pivots[i] -= l2[i] ** 2 * pivots[i - 2]
            forward[i] -= l2[i] * forward[i - 2]
        if not math.isfinite(pivots[i]) or pivots[i] <= 0:
            raise ValueError("foundation support is singular or numerically ill-conditioned")
    solution = [f / d for f, d in zip(forward, pivots)]
    for i in range(n - 1, -1, -1):
        if i + 1 < n:
            solution[i] -= l1[i + 1] * solution[i + 1]
        if i + 2 < n:
            solution[i] -= l2[i + 2] * solution[i + 2]
    return solution


def solve_lateral_pile(
    *, depths_m: Sequence[float], ei_kn_m2: float, curves: Sequence[Curve],
    head_shear_kn: float, displacement_tolerance_m: float, force_tolerance_kn: float,
    max_iterations: int, relaxation: float, head_moment_kn_m: float = 0,
    moment_springs: Sequence[Any] | None = None,
    moment_scales_with_reaction: bool = False,
    base_shear_spring: Any | None = None,
    base_moment_spring: Any | None = None,
    shear_rigidity_kn: float | Literal["rigid"] = "rigid",
) -> LateralPileResult:
    """Solve a free-head, free-toe beam with symmetric lateral backbone springs.

    Use >=5 uniform depths from zero, positive EI and tolerances, finite loads,
    positive integer max_iterations and relaxation in (0, 1]. By default shear
    is rigid (Euler-Bernoulli). Positive finite shear_rigidity_kn = kappa*G*A
    selects Timoshenko. Independent midpoint rotations replace all slopes below.
    With r = h*theta, shear energy is kappa*G*A*(delta y-r)^2/(2h) per element
    and bending energy is EI*(delta r)^2/(2h^3) per interior node.

    Basis: MIT Structural Mechanics (2013), lecture 5, beam equilibrium;
    Beams on Elastic Foundation (1946), equation 19a is the independent check.
    Discrete bending energy is EI*h/2 * sum((D2 y)**2), with the exact central
    difference stencil D2=(1,-2,1)/h². Soil work uses trapezoidal nodal widths.
    Natural end conditions are free except for applied head shear and moment.
    Moment is conjugate to the forward-difference head rotation (y1-y0)/h.
    All numerical controls are caller supplied; no convergence is presumed.

    Secant iteration with relaxation follows the origin-loading branch.
    A descending spring can have multiple equilibria; continuation, stability,
    unloading, hysteresis, axial coupling and design acceptance are unsupported.
    Displacement increments, nodal residuals and total force balance must
    satisfy their limits; moment balance uses force_tolerance_kn times length.

    Optional rotational and base terms (PISA, #7317), each a backbone with
    ``resistance_at`` and ``resistances``/``deformations``:

    - ``moment_springs``: one distributed moment spring m(theta) in kN*m/m per
      element, evaluated at the element rotation theta_i = (y[i+1] - y[i])/h
      and integrated over the element length h (energy h/2 * k_m * theta_i**2).
      With ``moment_scales_with_reaction`` each spring is multiplied by the
      mean |p| of the element's two nodes from the previous iterate, as the
      General Dunkirk Sand Model normalises m by |p| D.
    - ``base_shear_spring``: H_b(y_toe) in kN at the toe node.
    - ``base_moment_spring``: M_b(theta_toe) in kN*m at the toe rotation
      (y[n-1] - y[n-2])/h.

    All three keep the system pentadiagonal. Force balance adds H_b; moment
    balance about the mudline adds h * sum(m_i), L * H_b and M_b.
    """
    grid = validate.non_negative_values("depths_m", depths_m)
    if grid.ndim != 1:
        raise ValueError("depths_m must be one-dimensional")
    depths, curves = tuple(grid.tolist()), _sequence(curves, "curves")
    n = len(depths)
    ei = validate.positive("ei_kn_m2", ei_kn_m2)
    shear = validate.finite("head_shear_kn", head_shear_kn)
    moment = validate.finite("head_moment_kn_m", head_moment_kn_m)
    y_tol = validate.positive("displacement_tolerance_m", displacement_tolerance_m)
    f_tol = validate.positive("force_tolerance_kn", force_tolerance_kn)
    relax = validate.in_range("relaxation", relaxation, 0, 1, low_inclusive=False)
    validate.positive("max_iterations", max_iterations)
    if not isinstance(max_iterations, numbers.Integral):
        raise ValueError("max_iterations must be an integer")
    max_iterations = int(max_iterations)
    if n < 5 or len(curves) != n or depths[0] != 0:
        raise ValueError("matching depths and curves need at least five nodes from mudline")
    h = validate.positive("mesh spacing", depths[-1] / (n - 1))
    # Mesh tolerance is floating-point bookkeeping, not a geotechnical limit.
    if any(z <= depths[i - 1] or not math.isclose(z, i * h, rel_tol=1e-12, abs_tol=1e-12)
           for i, z in enumerate(depths[1:], start=1)):
        raise ValueError("solver requires a uniform increasing depth grid")
    if any(getattr(c, "resistance_unit", None) != "kN/m" or not c.symmetric for c in curves):
        raise ValueError("solver requires symmetric lateral curves in kN/m")
    if sum(c.resistances[1] > 0 for c in curves) < 2:
        raise ValueError("foundation requires positive initial support at two depths")
    if isinstance(moment_springs, (str, bytes)):
        raise ValueError("moment_springs must be a sequence of springs")
    moment_springs = tuple(moment_springs) if moment_springs is not None else ()
    if moment_springs and len(moment_springs) != n - 1:
        raise ValueError("moment_springs needs one moment spring per element (nodes - 1)")
    for spring in moment_springs:
        _check_spring(spring, "distributed_moment", "rad", "kN*m/m")
    if base_shear_spring is not None:
        _check_spring(base_shear_spring, "base_shear", "m", "kN")
    if base_moment_spring is not None:
        _check_spring(base_moment_spring, "base_moment", "rad", "kN*m")
    if not isinstance(moment_scales_with_reaction, bool):
        raise ValueError("moment_scales_with_reaction must be a boolean")
    weights = [h] * n
    weights[0] = weights[-1] = h / 2
    diagonal, first, second = [0.0] * n, [0.0] * n, [0.0] * n
    try:
        c = ei / h**3
    except (OverflowError, ZeroDivisionError) as error:
        raise ValueError("mesh spacing cubed must fit in a positive float") from error
    # Outer products of the central curvature stencil preserve force/moment balance.
    for i in range(1, n - 1):
        diagonal[i - 1] += c
        diagonal[i] += 4 * c
        diagonal[i + 1] += c
        first[i] -= 2 * c
        first[i + 1] -= 2 * c
        second[i + 1] += c
    loads = [0.0] * n
    loads[0] = shear - moment / h
    loads[1] = moment / h
    timoshenko = not (isinstance(shear_rigidity_kn, str) and shear_rigidity_kn == "rigid")
    if timoshenko:
        # Interleave y0, r0, y1, r1, ..., y_toe. All rows have units of kN.
        k = validate.positive("shear_rigidity_kn", shear_rigidity_kn) / h
        diagonal = [k, k + c] + [2 * k, k + 2 * c] * (n - 3) + [2 * k, k + c, k]
        first = [0.0] + [k, -k] * (n - 1)
        second = [0.0, 0.0, -k] + [-c, -k] * (n - 2)
        loads = [shear, moment / h] + [0.0] * (2 * n - 3)
    stride = 2 if timoshenko else 1
    state = [0.0] * len(loads)
    theta = [0.0] * (n - 1)
    y = [0.0] * n
    reaction = [0.0] * n

    def element_scales(nodal: Sequence[float]) -> list[float]:
        if not moment_scales_with_reaction:
            return [1.0] * (n - 1)
        return [0.5 * (abs(a) + abs(b)) for a, b in zip(nodal, nodal[1:])]

    for iteration in range(1, max_iterations + 1):
        secants = [curve.resistance_at(yi) / yi if yi else
                   curve.resistances[1] / curve.displacements_m[1]
                   for curve, yi in zip(curves, y)]
        diag = list(diagonal)
        for i, (width, secant) in enumerate(zip(weights, secants)):
            diag[i * stride] += width * secant
        off = list(first)
        if moment_springs:
            scales = element_scales(reaction)
            for i, (spring, scale) in enumerate(zip(moment_springs, scales)):
                km = _secant(spring, theta[i], scale) / h
                if timoshenko:
                    diag[2 * i + 1] += km
                    continue
                diag[i] += km
                diag[i + 1] += km
                off[i + 1] -= km
        if base_shear_spring is not None:
            diag[-1] += _secant(base_shear_spring, y[-1])
        if base_moment_spring is not None:
            kb = _secant(base_moment_spring, theta[-1]) / h**2
            diag[-2] += kb
            if not timoshenko:
                diag[-1] += kb
                off[-1] -= kb
        candidate = _band_solve(diag, off, second, loads)
        updated = [old + relax * (new - old) for old, new in zip(state, candidate)]
        increment = max(abs(a - b) for a, b in zip(updated, state))
        state, y = updated, updated[::2] if timoshenko else updated
        if timoshenko:
            theta = [r / h for r in state[1::2]]
        elif moment_springs or base_moment_spring is not None:
            theta = [(b - a) / h for a, b in zip(y, y[1:])]
        reaction = [curve.resistance_at(yi) for curve, yi in zip(curves, y)]
        # Evaluate bending forces through curvature differences to reduce cancellation.
        bending = [0.0] * len(loads)
        if timoshenko:
            for j in range(1, len(state), 2):
                v = k * (state[j + 1] - state[j - 1] - state[j])
                bending[j - 1] -= v
                bending[j] -= v
                bending[j + 1] += v
        for i in range(1, n - 1):
            if timoshenko:
                j = 2 * i
                force = c * (state[j + 1] - state[j - 1])
                bending[j - 1] -= force
                bending[j + 1] += force
                continue
            force = c * (y[i - 1] - 2 * y[i] + y[i + 1])
            bending[i - 1] += force
            bending[i] -= 2 * force
            bending[i + 1] += force
        # Rotational and base reactions as nodal forces (virtual work).
        soil_moments = [0.0] * (n - 1)
        if moment_springs:
            for i, (spring, scale) in enumerate(zip(moment_springs, element_scales(reaction))):
                soil_moments[i] = scale * spring.resistance_at(theta[i])
                if timoshenko:
                    bending[2 * i + 1] += soil_moments[i]
                    continue
                bending[i] -= soil_moments[i]
                bending[i + 1] += soil_moments[i]
        base_shear = (base_shear_spring.resistance_at(y[-1])
                      if base_shear_spring is not None else 0.0)
        base_moment = (base_moment_spring.resistance_at(theta[-1])
                       if base_moment_spring is not None else 0.0)
        bending[-1] += base_shear + (0 if timoshenko else base_moment / h)
        bending[-2] += (1 if timoshenko else -1) * base_moment / h
        forces = [w * p for w, p in zip(weights, reaction)]
        for i, force in enumerate(forces):
            bending[i * stride] += force
        residual = max(abs(b - f) for b, f in zip(bending, loads))
        force_balance = math.fsum(forces) + base_shear - shear
        moment_balance = (math.fsum(z * f for z, f in zip(depths, forces))
                          + h * math.fsum(soil_moments) + depths[-1] * base_shear
                          + base_moment - moment)
        if (increment <= y_tol and residual <= f_tol and abs(force_balance) <= f_tol
                and abs(moment_balance) <= f_tol * depths[-1]):
            return LateralPileResult(
                depths, tuple(y), tuple(reaction), iteration, residual,
                force_balance, moment_balance, base_shear, base_moment,
                tuple(soil_moments) if moment_springs else (),
                tuple(theta) if timoshenko else (),
            )
    raise RuntimeError(f"lateral pile did not converge after {max_iterations} iterations")
