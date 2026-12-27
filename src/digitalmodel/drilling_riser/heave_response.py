"""Hull heave, riser stroke budget and riser stretch from imposed heave.

Method from a legacy engineering workbook, generalised. All inputs and outputs
are SI: m, s, N, N/m and fluid *weight* density N/m3 (force per volume).
Ratios and counts are dimensionless. Convert at the boundary with
``digitalmodel.common.units`` or ``digitalmodel.units.ureg``.

Formula blocks, one function each:

* ``waterplane_stiffness``: A = L*B per rectangular column, K = gamma*A,
  summed over identical columns.
* ``heave_period_with_risers``: identical parallel riser springs K_r = n*k at
  fixed effective mass give T = T0/sqrt(1 + K_r/K_w).
* ``wave_heave``: heave range = H * height multiplier * RAO; amplitude = range/2.
* ``scale_wave_stroke``: stroke * target RAO / reference RAO / height divisor.
* ``stroke_budget``: upstroke = tide + wave; downstroke = wave + offset +
  current + surge + tide; no downward allowance is guaranteed at peak upstroke.
* ``stop_margin``: up stop - net upstroke; negative means travel past the stop.
* ``buoyancy_stretch``: F = K_w*z; stretch = F/(n*k); a dynamic factor scales
  the stretch and the load per riser, D*F/n.
* ``riser_travel`` (PRO-137): set-down L - sqrt(L^2 - X^2) from steady plus
  dynamic offset, static stretch (T L - w L^2/2)/EA, heave, tide and draft
  change summed into up and down travel, and the margin to each stop.

Existing helpers are reused: ``floating_body.heave_stiffness`` (rho*g*A, with
rho = gamma/g so g cancels), and ``floating_body.hydrostatic_heave_period``.

Standards named in the source: API 2Met and API RP 2MET, clause not stated in
source. They identify the environmental inputs, not the formulas above; no
constant from a standard is embedded.

Limits: linear uncoupled heave, constant waterplane, identical parallel
springs, unchanged effective mass and scalar RAOs. Stroke budgets are
arithmetic envelopes, not a time history. Phase, damping, coupled dynamics,
stress and equipment acceptance are not calculated. Every factor (RAO, height
multiplier, dynamic factor, allowances, weight density) is a required input.
"""

from __future__ import annotations

from dataclasses import dataclass, fields
import math
from math import isfinite, pi

from digitalmodel.solvers.openfoam.validation.floating_body import (
    GRAVITY,
    heave_stiffness,
    hydrostatic_heave_period,
)


def _check(value: float, name: str, *, positive: bool = False, signed: bool = False) -> float:
    """Return ``value`` as float after rejecting bool, non-finite and bad signs."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite number")
    try:
        number = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must be a finite number") from exc
    if not isfinite(number):
        raise ValueError(f"{name} must be a finite number")
    if positive and number <= 0:
        raise ValueError(f"{name} must be positive")
    if not signed and number < 0:
        raise ValueError(f"{name} must be nonnegative")
    return number


def _count(value: int, name: str, *, allow_zero: bool = False) -> int:
    if isinstance(value, bool) or not isinstance(value, int):
        raise ValueError(f"{name} must be an integer count")
    if value < (0 if allow_zero else 1):
        raise ValueError(f"{name} must be {'nonnegative' if allow_zero else 'positive'}")
    return value


@dataclass(frozen=True)
class WaterplaneInput:
    """Identical rectangular columns at the waterline; weight density in N/m3."""

    column_length_m: float
    column_width_m: float
    column_count: int
    fluid_weight_density_n_m3: float


@dataclass(frozen=True)
class WaterplaneResult:
    column_area_m2: float
    total_area_m2: float
    column_stiffness_n_m: float
    total_stiffness_n_m: float


def waterplane_stiffness(data: WaterplaneInput) -> WaterplaneResult:
    """Return A = L*B and K = gamma*A per column and summed over the columns."""
    length = _check(data.column_length_m, "column_length_m", positive=True)
    width = _check(data.column_width_m, "column_width_m", positive=True)
    count = _count(data.column_count, "column_count")
    gamma = _check(data.fluid_weight_density_n_m3, "fluid_weight_density_n_m3", positive=True)
    area = _check(length * width, "column_area_m2", positive=True)
    column = _check(heave_stiffness(area, rho=gamma / GRAVITY), "column_stiffness_n_m")
    return WaterplaneResult(area, area * count, column, _check(column * count, "total_stiffness_n_m"))


@dataclass(frozen=True)
class PeriodInput:
    """Baseline heave period without risers; stiffness per riser in N/m."""

    baseline_period_s: float
    waterplane_stiffness_n_m: float
    riser_stiffness_n_m: float
    riser_count: int


@dataclass(frozen=True)
class PeriodResult:
    """Total riser stiffness, K_w/K_r (None without risers) and period."""

    total_riser_stiffness_n_m: float
    waterplane_to_riser_ratio: float | None
    period_s: float


def heave_period_with_risers(data: PeriodInput) -> PeriodResult:
    """Return T = 2*pi*sqrt(m/(K_w + n*k)) with m = K_w*(T0/(2*pi))**2.

    This equals T0/sqrt(1 + K_r/K_w): the effective mass is held fixed.
    """
    period = _check(data.baseline_period_s, "baseline_period_s", positive=True)
    k_w = _check(data.waterplane_stiffness_n_m, "waterplane_stiffness_n_m", positive=True)
    k = _check(data.riser_stiffness_n_m, "riser_stiffness_n_m")
    count = _count(data.riser_count, "riser_count", allow_zero=True)
    k_r = _check(k * count, "total_riser_stiffness_n_m")
    try:
        mass = _check(k_w * (period / (2.0 * pi)) ** 2, "effective_mass_kg", positive=True)
    except OverflowError as exc:
        raise ValueError("effective_mass_kg must be a finite number") from exc
    shifted = hydrostatic_heave_period(mass, _check(k_w + k_r, "total_stiffness_n_m"))
    return PeriodResult(k_r, k_w / k_r if k_r else None, _check(shifted, "period_s"))


@dataclass(frozen=True)
class WaveHeaveInput:
    """Wave height, heave RAO (m/m) and a supplied wave-height multiplier."""

    wave_height_m: float
    heave_rao_ratio: float
    height_multiplier_ratio: float


@dataclass(frozen=True)
class WaveHeaveResult:
    range_m: float
    amplitude_m: float


def wave_heave(data: WaveHeaveInput) -> WaveHeaveResult:
    """Return range = H * multiplier * RAO and amplitude = range / 2."""
    height = _check(data.wave_height_m, "wave_height_m")
    rao = _check(data.heave_rao_ratio, "heave_rao_ratio")
    factor = _check(data.height_multiplier_ratio, "height_multiplier_ratio", positive=True)
    heave = _check(height * factor * rao, "range_m")
    return WaveHeaveResult(heave, heave / 2.0)


@dataclass(frozen=True)
class WaveScaleInput:
    """Wave stroke at a reference RAO, rescaled to a target RAO and wave basis."""

    stroke_m: float
    reference_rao_ratio: float
    target_rao_ratio: float
    height_divisor_ratio: float


def scale_wave_stroke(data: WaveScaleInput) -> float:
    """Return stroke * target RAO / reference RAO / height divisor, in m."""
    stroke = _check(data.stroke_m, "stroke_m")
    reference = _check(data.reference_rao_ratio, "reference_rao_ratio", positive=True)
    target = _check(data.target_rao_ratio, "target_rao_ratio")
    divisor = _check(data.height_divisor_ratio, "height_divisor_ratio", positive=True)
    return _check(stroke * target / reference / divisor, "scaled_stroke_m")


@dataclass(frozen=True)
class StrokeBudgetInput:
    """Nonnegative excursion magnitudes in m, one per allowance."""

    tide_upstroke_m: float
    wave_upstroke_m: float
    offset_downstroke_m: float
    wave_downstroke_m: float
    current_downstroke_m: float
    surge_downstroke_m: float
    tide_downstroke_m: float


@dataclass(frozen=True)
class StrokeBudgetResult:
    """Directional extremes in m. With no simultaneous offsets, net equals upstroke."""

    upstroke_m: float
    downstroke_m: float
    total_stroke_m: float
    net_upstroke_m: float


def stroke_budget(data: StrokeBudgetInput) -> StrokeBudgetResult:
    """Sum each direction independently. High and low tide cannot coincide."""
    v = {f.name: _check(getattr(data, f.name), f.name) for f in fields(data)}
    up = v["tide_upstroke_m"] + v["wave_upstroke_m"]
    static_down = (v["offset_downstroke_m"] + v["current_downstroke_m"]
                   + v["surge_downstroke_m"] + v["tide_downstroke_m"])
    down = v["wave_downstroke_m"] + static_down
    return StrokeBudgetResult(
        _check(up, "upstroke_m"), _check(down, "downstroke_m"),
        _check(up + down, "total_stroke_m"), up,
    )


@dataclass(frozen=True)
class StopMarginInput:
    """Up-stop travel (nonnegative) and signed net upstroke, both in m."""

    up_stop_m: float
    net_upstroke_m: float


def stop_margin(data: StopMarginInput) -> float:
    """Return up stop - net upstroke in m; a negative value is travel past the stop."""
    stop = _check(data.up_stop_m, "up_stop_m")
    net = _check(data.net_upstroke_m, "net_upstroke_m", signed=True)
    return _check(stop - net, "stop_margin_m", signed=True)


@dataclass(frozen=True)
class BuoyancyStretchInput:
    """Waterplane stiffness, imposed heave and identical parallel riser springs."""

    waterplane_stiffness_n_m: float
    imposed_heave_m: float
    riser_stiffness_n_m: float
    riser_count: int
    dynamic_factor_ratio: float


@dataclass(frozen=True)
class BuoyancyStretchResult:
    buoyancy_force_n: float
    total_riser_stiffness_n_m: float
    quasi_static_stretch_m: float
    dynamic_stretch_m: float
    dynamic_load_per_riser_n: float


def buoyancy_stretch(data: BuoyancyStretchInput) -> BuoyancyStretchResult:
    """Return F = K_w*z, stretch F/(n*k), D*stretch and D*F/n per riser.

    F is the imposed-heave buoyancy increment, not an equilibrium solution of
    the combined hull and riser springs.
    """
    k_w = _check(data.waterplane_stiffness_n_m, "waterplane_stiffness_n_m", positive=True)
    heave = _check(data.imposed_heave_m, "imposed_heave_m")
    k = _check(data.riser_stiffness_n_m, "riser_stiffness_n_m", positive=True)
    count = _count(data.riser_count, "riser_count")
    factor = _check(data.dynamic_factor_ratio, "dynamic_factor_ratio", positive=True)
    force = _check(k_w * heave, "buoyancy_force_n")
    total = _check(k * count, "total_riser_stiffness_n_m", positive=True)
    stretch = _check(force / total, "quasi_static_stretch_m")
    return BuoyancyStretchResult(
        force, total, stretch, _check(stretch * factor, "dynamic_stretch_m"),
        _check(force * factor / count, "dynamic_load_per_riser_n"),
    )


@dataclass(frozen=True)
class StrokeAmplificationInput:
    """Entire supplied stroke magnitude m and explicit dimensionless factor.

    A complete directional budget can include static terms. Choosing to amplify
    those terms is a caller-supplied assumption, not the wave-only method.
    """

    stroke_m: float
    amplification_ratio: float


def amplified_stroke(data: StrokeAmplificationInput) -> float:
    """Return stroke times the supplied whole-budget amplification factor.

    No factor or peak probability is inferred from this multiplication.
    """
    stroke = _check(data.stroke_m, "stroke_m")
    factor = _check(data.amplification_ratio, "amplification_ratio", positive=True)
    return _check(stroke * factor, "amplified_stroke_m")


@dataclass(frozen=True)
class WavelengthInput:
    """Period in s and caller-qualified coefficient in m/s2 for lambda = c*T**2."""

    period_s: float
    coefficient_m_s2: float


def period_squared_wavelength_m(data: WavelengthInput) -> float:
    """Evaluate the supplied period-squared approximation; no depth correction.

    For deep water c = g/(2*pi). When depth is known, use the dispersion
    function in ``digitalmodel.solvers.openfoam.validation.wave_tank``.
    The coefficient requires caller qualification; no value is supplied here.
    """
    period = _check(data.period_s, "period_s", positive=True)
    coefficient = _check(data.coefficient_m_s2, "coefficient_m_s2", positive=True)
    try:
        result = coefficient * period ** 2
    except OverflowError as exc:
        raise ValueError("Wavelength exceeds the numeric range") from exc
    return _check(result, "wavelength_m", positive=True)


# ---------------------------------------------------------------------------
# Riser travel at the tensioner (PRO-137, #5466)
# ---------------------------------------------------------------------------

#: How the neutral (mid-travel) tensioner position was set. ``tensioned``: with the riser at
#: the stated top tension, so its static stretch takes no travel. ``untensioned``: with the
#: riser unstretched, so its static stretch takes up-travel (the riser top rises relative to
#: the deck by the stretch).
NEUTRAL_POSITION_BASES = ("tensioned", "untensioned")

RISER_TRAVEL_METHOD = {
    "set_down": (
        "geometric set-down of the top of a straight riser of fixed length L under platform "
        "offset X, the vertical drop L - sqrt(L^2 - X^2), evaluated as "
        "X (X/L) / (1 + sqrt(((L-X)/L)(1+X/L))); Pythagoras"
    ),
    "stretch": (
        "static elastic stretch of a riser whose effective tension falls linearly from T_top "
        "by its weight in water w: delta = (T_top L - w L^2 / 2) / EA; Hooke's law"
    ),
    "combination": (
        "steady and dynamic offsets add to one peak offset before set-down, because set-down "
        "is not linear in offset; heave, tide and draft change are amplitudes applied in both "
        "directions; all parts add arithmetically, which assumes their peaks coincide (an "
        "upper bound, not a time history)"
    ),
    "directions": (
        "down-travel: the riser moves down relative to the deck (set-down, deck heave up, tide "
        "up, draft decrease); up-travel: the riser moves up relative to the deck (deck heave "
        "down, tide down, draft increase, and stretch when the neutral position is untensioned)"
    ),
    "source": "first principles; the budget follows stroke_budget and stop_margin in this module",
    "limits": (
        "straight riser, constant tensioner tension (stretch does not change with offset or "
        "heave), linear elasticity, no riser bending, no tensioner stiffness, no time phasing; "
        "feasibility screening only"
    ),
}

_RISER_TRAVEL_FIELDS = (
    "riser_length_m", "top_tension_n", "weight_in_water_n_m", "axial_stiffness_n",
    "steady_offset_m", "dynamic_offset_m", "heave_amplitude_m", "tide_amplitude_m",
    "draft_change_m", "up_travel_available_m", "down_travel_available_m", "neutral_position_basis",
)


@dataclass(frozen=True)
class RiserTravelInput:
    """Riser and platform inputs for the travel budget at the tensioner, SI units.

    ``axial_stiffness_n`` is EA in N. Offsets are horizontal distances of the riser top from
    above the well, in m. Heave, tide and draft change are amplitudes (each applied up and
    down), in m. ``neutral_position_basis`` is one of :data:`NEUTRAL_POSITION_BASES`.
    """

    riser_length_m: float
    top_tension_n: float
    weight_in_water_n_m: float
    axial_stiffness_n: float
    steady_offset_m: float
    dynamic_offset_m: float
    heave_amplitude_m: float
    tide_amplitude_m: float
    draft_change_m: float
    up_travel_available_m: float
    down_travel_available_m: float
    neutral_position_basis: str

    @classmethod
    def from_mapping(cls, values: dict) -> "RiserTravelInput":
        """Build from a mapping; a missing or unknown input is refused by name."""
        if not isinstance(values, dict):
            raise ValueError("riser_travel inputs must be a mapping")
        missing = [name for name in _RISER_TRAVEL_FIELDS if values.get(name) is None]
        if missing:
            raise ValueError(f"riser_travel: missing input {', '.join(missing)}")
        unknown = sorted(map(str, set(values) - set(_RISER_TRAVEL_FIELDS)))
        if unknown:
            raise ValueError(f"riser_travel: unknown input {', '.join(unknown)}")
        return cls(**{name: values[name] for name in _RISER_TRAVEL_FIELDS})


@dataclass(frozen=True)
class RiserTravelResult:
    """Travel components, totals and margins in m, with the verdict in words."""

    set_down_steady_m: float
    set_down_total_m: float
    stretch_m: float
    stretch_in_up_travel_m: float
    bottom_tension_n: float
    up_parts_m: dict
    down_parts_m: dict
    up_travel_m: float
    down_travel_m: float
    up_margin_m: float
    down_margin_m: float
    verdict: str
    method: dict


def _set_down(length: float, offset: float) -> float:
    """Vertical drop of the top of a straight riser of fixed length under offset."""
    # Factor L²-X² near full offset and scale before multiplying to avoid overflow.
    ratio = offset / length
    height_ratio = math.sqrt((length - offset) / length * (1 + ratio))
    return offset * ratio / (1 + height_ratio)


def _travel_text(distance: float) -> str:
    """Keep the direction of a sub-millimetre margin visible in the verdict."""
    return f"{distance:.3g}" if 0 < distance < 0.0005 else f"{distance:.3f}"


def riser_travel(data: RiserTravelInput) -> RiserTravelResult:
    """Set-down, stretch, up and down travel and the margin to each stop.

    ``down_travel = set_down(X_steady + X_dynamic) + heave + tide + draft``, with
    ``set_down(X) = L - sqrt(L^2 - X^2)``;
    ``up_travel = heave + tide + draft (+ stretch when the neutral position is untensioned)``;
    margin = available - demand, and a negative margin is a FAIL, stated in words.
    """
    length = _check(data.riser_length_m, "riser_length_m", positive=True)
    tension = _check(data.top_tension_n, "top_tension_n", positive=True)
    weight = _check(data.weight_in_water_n_m, "weight_in_water_n_m")
    stiffness = _check(data.axial_stiffness_n, "axial_stiffness_n", positive=True)
    steady = _check(data.steady_offset_m, "steady_offset_m")
    dynamic = _check(data.dynamic_offset_m, "dynamic_offset_m")
    heave = _check(data.heave_amplitude_m, "heave_amplitude_m")
    tide = _check(data.tide_amplitude_m, "tide_amplitude_m")
    draft = _check(data.draft_change_m, "draft_change_m")
    up_available = _check(data.up_travel_available_m, "up_travel_available_m")
    down_available = _check(data.down_travel_available_m, "down_travel_available_m")
    basis = data.neutral_position_basis
    if basis not in NEUTRAL_POSITION_BASES:
        raise ValueError(f"neutral_position_basis must be one of {NEUTRAL_POSITION_BASES}")
    bottom = tension - weight * length
    if bottom <= 0:
        raise ValueError(
            f"top_tension_n {tension:g} N does not carry the riser's weight in water "
            f"({weight * length:g} N over {length:g} m); the bottom tension would be {bottom:g} N"
        )
    if steady + dynamic >= length:
        raise ValueError("steady_offset_m + dynamic_offset_m must be less than riser_length_m")
    set_down_steady = _set_down(length, steady)
    set_down_total = _set_down(length, steady + dynamic)
    mean_tension = tension - weight * length / 2
    stretch = _check(mean_tension / stiffness * length, "stretch_m")
    stretch_up = stretch if basis == "untensioned" else 0.0
    down_parts = {"set_down_m": set_down_total, "heave_m": heave, "tide_m": tide, "draft_change_m": draft}
    up_parts = {"heave_m": heave, "tide_m": tide, "draft_change_m": draft, "stretch_m": stretch_up}
    up = _check(sum(up_parts.values()), "up_travel_m")
    down = _check(sum(down_parts.values()), "down_travel_m")
    up_margin = up_available - up
    down_margin = down_available - down
    failures = []
    if up_margin < 0:
        failures.append(f"travel past the up stop by {_travel_text(-up_margin)} m")
    if down_margin < 0:
        failures.append(f"travel past the down stop by {_travel_text(-down_margin)} m")
    verdict = "FAIL: " + "; ".join(failures) if failures else (
        f"PASS: margin {_travel_text(up_margin)} m to the up stop and {_travel_text(down_margin)} m to the down stop"
    )
    return RiserTravelResult(
        set_down_steady, set_down_total, stretch, stretch_up, bottom, up_parts, down_parts,
        up, down, up_margin, down_margin, verdict, dict(RISER_TRAVEL_METHOD),
    )
