"""Blowdown need, start delay, wall heat-up and time to rupture: a screen.

Part 1, need and start delay. Depressuring is screened as required when the
segment's hydrocarbon inventory reaches the cited threshold, unless the
installation is normally unmanned and the inventory volume is at or below the
cited exemption volume. Manual initiation starts after the cited delay from
detection; automatic initiation starts at detection. The bundled historical
values (1.0 t; 6 m3 or less on a normally unmanned installation; manual start
3 min after detection; automatic immediate) are the NORSOK S-DP-001 Rev. 2
(1996) values supplied in issue #3821 for 11.3 steps 4-5, 9.4 and 13.3.2. They
are superseded and tests-only. Whether the 1.0 t threshold is inclusive is not
established from a primary copy; the screen treats an inventory equal to the
threshold as requiring depressuring.

Part 2, wall heat-up. A lumped-capacitance energy balance per unit area of
wall (Incropera, DeWitt, Bergman and Lavine, Fundamentals of Heat and Mass
Transfer, 6th ed., 2007, section 5.3, general lumped capacitance analysis):

    rho c t dT/dt = alpha q_inc - eps sigma (T^4 - T_s^4) - h (T - T_s)

with q_inc the cited incident flux of the fire screen (step 2), T_s a stated
sink temperature and sigma = 5.670374419e-8 W/(m2 K4) (CODATA 2018, exact in
the 2019 SI). Heat taken by the contents is not modelled: the result applies
to a wall section not wetted by liquid. The lumped model holds for a Biot
number below 0.1 (same text, section 5.2); the result reports the Biot number
from the largest combined convective and linearised radiative coefficient and
flags the run when it is 0.1 or more.

Part 3, remaining strength against falling pressure. Thin-wall membrane hoop
stress sigma_h = p (D_o - t) / (2 t) (Young and Budynas, Roark's Formulas for
Stress and Strain, 7th ed., 2002, Table 13.1, thin-walled cylinder under
uniform internal pressure; mean diameter D_o - t), against a caller-supplied,
cited strength-temperature curve (for example tensile strength at temperature
with a stated utilisation). Gauge pressure holds at its initial value until
blowdown starts, then follows the caller's cited depressuring curve, held
constant after its last point. Rupture is the first time sigma_h reaches the
strength at the wall temperature. Longitudinal stress, end loads, local
heating, creep and the blowdown hydraulics are not calculated, and no
strength or pressure curve is bundled.

API RP 521 is the cross-check named in issue #3821; it is not reproduced here
and no value is taken from it.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from typing import Annotated, Literal

import numpy as np
from pydantic import BeforeValidator, Field, StrictBool, field_validator, model_validator

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite_values, non_negative, positive
from digitalmodel.foam_system.sizing import Citation
from .criteria import (
    CitedValue,
    EditionCriteria,
    NonNegative,
    Positive,
    ScreeningModel,
    _quantity,
    validate_citation,
)

#: Stefan-Boltzmann constant [W/(m2 K4)], CODATA 2018 (exact in the 2019 SI).
STEFAN_BOLTZMANN = 5.670374419e-8
#: Biot-number bound for a lumped-capacitance model, Incropera et al. (2007) 5.2.
LUMPED_BIOT_LIMIT = 0.1
KELVIN_OFFSET = 273.15

Fraction = Annotated[float, Field(ge=0, le=1), BeforeValidator(_quantity)]
Celsius = Annotated[float, Field(gt=-KELVIN_OFFSET), BeforeValidator(_quantity)]
Initiation = Literal["manual", "automatic"]


# --------------------------------------------------------------------------- need


class BlowdownNeedInputs(ScreeningModel):
    """Isolatable segment: hydrocarbon mass [t] and volume [m3] at operating state."""

    hydrocarbon_inventory_t: NonNegative
    hydrocarbon_volume_m3: NonNegative
    normally_unmanned: StrictBool
    initiation: Initiation

    @model_validator(mode="after")
    def check_volume(self) -> BlowdownNeedInputs:
        if self.hydrocarbon_inventory_t > 0 and self.hydrocarbon_volume_m3 == 0:
            raise ValueError("positive inventory requires positive hydrocarbon_volume_m3")
        return self


@dataclass(frozen=True)
class BlowdownNeedResult:
    inputs: BlowdownNeedInputs
    criteria: EditionCriteria
    inventory_threshold: CitedValue
    exemption_volume: CitedValue | None
    manual_start_delay: CitedValue | None
    depressuring_required: bool
    basis: str
    start_delay_s: float


def screen_blowdown_need(
    inputs: BlowdownNeedInputs,
    criteria: EditionCriteria,
    *,
    allow_test_criteria: bool = False,
) -> BlowdownNeedResult:
    """Need for depressuring and the start delay [s] after detection.

    The exemption volume is read only for a normally unmanned installation and
    the manual delay only for manual initiation; each read value keeps its
    Citation sidecar on the result.
    """
    threshold = criteria.require(
        "blowdown_inventory_threshold", allow_test_criteria=allow_test_criteria
    )
    exemption = None
    if inputs.normally_unmanned:
        exemption = criteria.require(
            "unmanned_exemption_volume", allow_test_criteria=allow_test_criteria
        )
    if exemption is not None and within_limit(
        inputs.hydrocarbon_volume_m3, exemption.value
    ):
        required, basis = False, "normally unmanned; volume within exemption"
    elif within_limit(threshold.value, inputs.hydrocarbon_inventory_t):
        required, basis = True, "inventory at or above threshold"
    else:
        required, basis = False, "inventory below threshold"
    manual = None
    delay = 0.0
    if inputs.initiation == "manual":
        manual = criteria.require(
            "manual_blowdown_start_delay", allow_test_criteria=allow_test_criteria
        )
        delay = manual.value
    return BlowdownNeedResult(
        inputs, criteria, threshold, exemption, manual, required, basis, delay
    )


# ------------------------------------------------------------------ heat and strength


class WallThermalInputs(ScreeningModel):
    """Wall section exposed on its outer face; constant properties, SI units."""

    wall_thickness_m: Positive
    outside_diameter_m: Positive
    density_kg_m3: Positive
    specific_heat_j_kg_k: Positive
    thermal_conductivity_w_m_k: Positive
    absorptivity: Fraction
    emissivity: Fraction
    convection_coefficient_w_m2_k: NonNegative
    initial_temperature_c: Celsius
    sink_temperature_c: Celsius
    property_citation: Citation

    _citation_valid = field_validator("property_citation")(validate_citation)

    @model_validator(mode="after")
    def check_geometry(self) -> WallThermalInputs:
        if self.absorptivity == 0:
            raise ValueError("absorptivity must be positive for a fire exposure")
        if 2 * self.wall_thickness_m >= self.outside_diameter_m:
            raise ValueError("wall thickness must be less than half the diameter")
        return self


def _curve(points, name: str) -> tuple[tuple[float, float], ...]:
    """Finite real pairs with increasing abscissae and nonnegative ordinates."""
    rows = finite_values(name, points)
    if rows.ndim != 2 or not len(rows) or rows.shape[1] != 2:
        raise ValueError(f"{name} must be non-empty (x, y) pairs")
    if (rows[:, 1] < 0).any():
        raise ValueError(f"{name} ordinates must be non-negative")
    if (rows[1:, 0] <= rows[:-1, 0]).any():
        raise ValueError(f"{name} abscissae must be strictly increasing")
    return tuple((float(x), float(y)) for x, y in rows)


class RuptureInputs(ScreeningModel):
    """Initial gauge pressure [MPa], depressuring curve and strength curve.

    ``depressuring_curve`` is (time after blowdown start [s], gauge pressure
    [MPa]) starting at time 0 with the initial pressure. ``strength_curve`` is
    (wall temperature [degC], rupture stress [MPa]). Both carry citations.
    """

    initial_pressure_mpa: Positive
    depressuring_curve: tuple[tuple[float, float], ...]
    pressure_citation: Citation
    strength_curve: tuple[tuple[float, float], ...]
    strength_citation: Citation

    _citations_valid = field_validator("pressure_citation", "strength_citation")(
        validate_citation
    )

    @field_validator("depressuring_curve", "strength_curve", mode="before")
    @classmethod
    def check_curve(cls, value, info):
        return _curve(value, info.field_name)

    @model_validator(mode="after")
    def check_start(self) -> RuptureInputs:
        t0, p0 = self.depressuring_curve[0]
        if t0 != 0 or not math.isclose(p0, self.initial_pressure_mpa):
            raise ValueError(
                "depressuring_curve must start at time 0 with the initial pressure"
            )
        if len(self.strength_curve) < 2:
            raise ValueError("strength_curve needs at least two temperatures")
        return self


RuptureStatus = Literal["rupture", "no_rupture", "strength_curve_exceeded"]


@dataclass(frozen=True)
class RuptureResult:
    wall: WallThermalInputs
    rupture: RuptureInputs
    incident_flux: CitedValue
    start_delay_s: float
    duration_s: float
    status: RuptureStatus
    time_to_rupture_s: float | None
    stop_time_s: float
    biot_number: float
    times_s: tuple[float, ...]
    wall_temperature_c: tuple[float, ...]
    pressure_mpa: tuple[float, ...]
    hoop_stress_mpa: tuple[float, ...]
    strength_mpa: tuple[float, ...]

    @property
    def lumped_model_valid(self) -> bool:
        """Biot number below 0.1 (Incropera et al. 2007, 5.2)."""
        return self.biot_number < LUMPED_BIOT_LIMIT

    @property
    def peak_wall_temperature_c(self) -> float:
        return max(self.wall_temperature_c, default=self.wall.initial_temperature_c)


def _pressure(t: float, rupture: RuptureInputs, start: float) -> float:
    if t < start:
        return rupture.initial_pressure_mpa
    xs, ys = zip(*rupture.depressuring_curve)
    return float(np.interp(t - start, xs, ys))


def _strength(temp_c: float, rupture: RuptureInputs) -> float | None:
    xs, ys = zip(*rupture.strength_curve)
    # Converting Kelvin back to Celsius can shift an endpoint by a few ulps.
    if temp_c < xs[0] - 1e-10 or temp_c > xs[-1] + 1e-10:
        return None
    return float(np.interp(temp_c, xs, ys))


def _first_crossing(t0, t1, temp0_c, temp1_c, rate, stress0, stress1, rupture):
    """First (time, end time, end temperature) where stress reaches strength.

    Returns None when stress stays below strength over [t0, t1]. The step
    starts below strength. Temperatures are degC; ``rate`` takes Kelvin.
    """
    dt = t1 - t0
    m0 = rate(temp0_c + KELVIN_OFFSET) * dt
    m1 = rate(temp1_c + KELVIN_OFFSET) * dt

    def temp(s: float) -> float:
        return ((2 * s**3 - 3 * s**2 + 1) * temp0_c + (s**3 - 2 * s**2 + s) * m0
                + (3 * s**2 - 2 * s**3) * temp1_c + (s**3 - s**2) * m1)

    def margin(s: float) -> tuple[float, float] | None:
        strength = _strength(temp(s), rupture)
        return None if strength is None else (stress0 + (stress1 - stress0) * s, strength)

    def reached(s: float) -> bool:
        pair = margin(s)
        return pair is not None and within_limit(pair[1], pair[0])

    def above(s: float) -> bool:
        # Exact sign for locating the time; reached() keeps the 1e-9 equality.
        pair = margin(s)
        return pair is not None and pair[0] >= pair[1]

    # Strength slope on the segment holding the step (knots end steps).
    xs, ys = zip(*rupture.strength_curve)
    mid = 0.5 * (temp0_c + temp1_c)
    i = min(max(int(np.searchsorted(xs, mid)) - 1, 0), len(xs) - 2)
    slope = (ys[i + 1] - ys[i]) / (xs[i + 1] - xs[i])
    # d/ds of the Hermite interpolant: a2 s^2 + a1 s + a0.
    a2 = 6 * temp0_c + 3 * m0 - 6 * temp1_c + 3 * m1
    a1 = -6 * temp0_c - 4 * m0 + 6 * temp1_c - 2 * m1
    a0 = m0
    coeffs = [-slope * a2, -slope * a1, (stress1 - stress0) - slope * a0]
    while coeffs and coeffs[0] == 0:
        coeffs.pop(0)
    roots = np.roots(coeffs) if len(coeffs) > 1 else []
    candidates = sorted(float(r.real) for r in roots
                        if abs(r.imag) <= 1e-12 * max(1.0, abs(r.real)) and 0 < r.real < 1)
    for right in candidates + [1.0]:
        if reached(right):
            break
    else:
        return None
    lo, hi = 0.0, right
    for _ in range(60):
        half = 0.5 * (lo + hi)
        if above(half):
            hi = half
        else:
            lo = half
    return t0 + hi * dt, t0 + right * dt if right < 1 else t1, (
        temp(right) if right < 1 else temp1_c)


def screen_time_to_rupture(
    wall: WallThermalInputs,
    rupture: RuptureInputs,
    incident_flux: CitedValue,
    *,
    start_delay_s: float,
    duration_s: float,
    time_step_s: float = 1.0,
) -> RuptureResult:
    """Integrate wall temperature (RK4, bounded step) and find the rupture time [s].

    Time zero is detection, taken at fire start. ``incident_flux`` is a cited
    kW/m2 value, normally ``FireHeatLoadResult.criterion``. The run stops at
    rupture, at ``duration_s``, or with status ``strength_curve_exceeded``
    when the wall temperature leaves the strength curve's range; the strength
    is then not established.

    Within a step the pressure is linear in time (curve points are step
    ends) and the strength is linear in temperature (strength knots are step
    ends). The wall temperature is taken as the cubic Hermite interpolant of
    the step's end temperatures and heating rates, so stress minus strength is
    a cubic in time. Its stationary points and the step end are checked; the
    first time stress reaches strength, also inside a step whose ends are both
    below strength, is located by bisection of that cubic.

    The wall and rupture data must satisfy their input models, including the
    cited curves. Flux must be a positive cited value in kW/m2.
    Accepted inputs: ``start_delay_s`` finite and >= 0; ``duration_s`` and
    ``time_step_s`` finite and > 0 with the step not above the duration. Each
    is a Python or NumPy real number (int or float); booleans, NaN, None,
    complex, datetime, timedelta, masked values and text are refused.
    """
    wall = WallThermalInputs.model_validate(wall)
    rupture = RuptureInputs.model_validate(rupture)
    incident_flux = CitedValue.model_validate(incident_flux)
    if incident_flux.unit != "kW/m2":
        raise ValueError("incident_flux must be in kW/m2")
    try:
        start_delay_s = non_negative("start_delay_s", start_delay_s)
        duration_s = positive("duration_s", duration_s)
        time_step_s = positive("time_step_s", time_step_s)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if time_step_s > duration_s:
        raise ValueError(
            "duration_s and time_step_s must be positive, step <= duration"
        )

    q_abs = wall.absorptivity * incident_flux.value * 1e3
    capacity = wall.density_kg_m3 * wall.specific_heat_j_kg_k * wall.wall_thickness_m
    t_sink = wall.sink_temperature_c + KELVIN_OFFSET
    eps, h = wall.emissivity, wall.convection_coefficient_w_m2_k

    def rate(temp_k: float) -> float:
        loss = eps * STEFAN_BOLTZMANN * (temp_k**4 - t_sink**4) + h * (temp_k - t_sink)
        return (q_abs - loss) / capacity

    def hoop(p_mpa: float) -> float:
        t = wall.wall_thickness_m
        return p_mpa * (wall.outside_diameter_m - t) / (2 * t)

    def advance(temp: float, dt: float) -> float:
        k1 = rate(temp)
        k2 = rate(temp + 0.5 * dt * k1)
        k3 = rate(temp + 0.5 * dt * k2)
        k4 = rate(temp + dt * k3)
        return temp + dt * (k1 + 2 * k2 + 2 * k3 + k4) / 6

    times, temps, pressures, stresses, strengths = [], [], [], [], []
    temp_c = wall.initial_temperature_c
    t = 0.0
    breaks = iter(start_delay_s + x for x, _ in rupture.depressuring_curve)
    boundary = next(breaks)
    step = 1
    status: RuptureStatus = "no_rupture"
    rupture_time = None
    stop = float(duration_s)
    crossing = None
    while True:
        p = _pressure(t, rupture, start_delay_s)
        strength = _strength(temp_c, rupture)
        if strength is None:
            status, stop = "strength_curve_exceeded", t
            break
        stress = hoop(p)
        times.append(t)
        temps.append(temp_c)
        pressures.append(p)
        stresses.append(stress)
        strengths.append(strength)
        if crossing is not None or within_limit(strength, stress):
            status, stop = "rupture", t
            rupture_time = t if crossing is None else crossing
            break
        if t >= duration_s:
            break
        while boundary <= t:
            boundary = next(breaks, math.inf)
        if t >= step * time_step_s:
            step += 1
        end = min(step * time_step_s, boundary, duration_s)
        temp_k = temp_c + KELVIN_OFFSET
        # Bound the fractional change of heating rate by the largest loss
        # derivative along the step. The initial tangent bounds the rise.
        dt = end - t
        while True:
            upper = temp_k + dt * max(0.0, rate(temp_k))
            if dt * (h + 4 * eps * STEFAN_BOLTZMANN * upper**3) <= 0.02 * capacity:
                break
            dt *= 0.5
        end = min(end, t + dt)
        if end <= t:
            raise ValueError("time_step_s cannot advance the integration")
        next_c = advance(temp_k, end - t) - KELVIN_OFFSET
        if not math.isfinite(next_c) or next_c <= -KELVIN_OFFSET:
            raise ValueError("wall temperature integration diverged")
        # Check every strength segment, including its last supported point,
        # before declaring the curve exceeded on the next step.
        knots = (x for x, _ in rupture.strength_curve
                 if min(temp_c, next_c) < x < max(temp_c, next_c))
        knot = (min if next_c > temp_c else max)(knots, default=None)
        if knot is not None:
            # Solve on the same RK4 trajectory for heating or cooling. A
            # linear time fraction shifts the pressure at this temperature.
            lo, hi = t, end
            heating = next_c > temp_c
            while lo < (mid := lo + (hi - lo) / 2) < hi:
                mid_c = advance(temp_k, mid - t) - KELVIN_OFFSET
                if (heating and mid_c < knot) or (not heating and mid_c > knot):
                    lo = mid
                else:
                    hi = mid
            end = hi
            next_c = knot
        found = _first_crossing(
            t, end, temp_c, next_c, rate, hoop(_pressure(t, rupture, start_delay_s)),
            hoop(_pressure(end, rupture, start_delay_s)), rupture,
        )
        if found is not None:
            # Stop the step at the first point where stress reaches strength.
            crossing, end, next_c = found
        t, temp_c = end, next_c

    peak_k = max(temps, default=wall.initial_temperature_c) + KELVIN_OFFSET
    h_rad = eps * STEFAN_BOLTZMANN * (peak_k + t_sink) * (peak_k**2 + t_sink**2)
    biot = (h + h_rad) * wall.wall_thickness_m / wall.thermal_conductivity_w_m_k
    return RuptureResult(
        wall,
        rupture,
        incident_flux,
        float(start_delay_s),
        float(duration_s),
        status,
        rupture_time,
        stop,
        biot,
        tuple(times),
        tuple(temps),
        tuple(pressures),
        tuple(stresses),
        tuple(strengths),
    )
