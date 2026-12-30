# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Single-density containment operating points and elastic well transients.

The inflow equations reuse the forms already documented in
production_engineering/ipr_models.py: linear PI, Vogel and the empirical
back-pressure equation. The vertical lift uses hydrostatic head plus the
Darcy-Weisbach bore loss documented in subsea/umbilicals/chemical_flow.py:
p_bottom = p_wellhead + rho*g*h + f*(L/D)*rho*(q/area)^2/2.

The native bisection core intersects inflow with vertical lift and the
caller-supplied pressure-dependent choke capacity. A choke callback may wrap
hipps.valve_sizing liquid_capacity or gas_mass_capacity; its output must be
converted to the same local volumetric-rate basis as inflow. A fixed-density
gas approximation requires caller-qualified local volume conversion. This is
not a compositional or multiphase wellbore model.

All pressures are absolute Pa and rates are local m3/s. Geometry, gravity,
density, friction and inflow/choke coefficients are explicit inputs. No
catalogue rating or proprietary calibration is supplied. The staged trajectory
is a sequence of quasi-steady states, with required caller-qualified transient
pressure allowances. These allowances are inputs, not computed surge results.
The quasi-steady maximum bounded pressure, including each stage's allowance, is
passed to check_containment via an explicitly equivalent reservoir pressure
(peak + rho*g*h). The unchanged pressure check also evaluates the physical
terminal shut-in state separately. The native ``transient_shut_in`` path instead
computes the time history and peak internally from elastic characteristics,
an IPR/injection formation boundary and the nonlinear choke boundary. No
external surge allowance is required for that single-density model. No
API 17W / API STD 53 edition or clause
compliance is claimed; that qualification is NOT_EVALUATED under issue 1997.

Opened steady-flow method sources (slice 1): TR94-12, *Multiphase Flow
Production Model* (1994), section 2.4.1, equation 2-7, for linear PI:
https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program/300ae.pdf
DOE-HDBK-1012/3-92 (1992), HT-03 equations 3-1 (q=A*v), 3-12 (extended
Bernoulli) and 3-14 (Darcy loss), for constant-density lift:
https://www.energy.gov/documents/doe-hdbk-1012-92vol3
NIST DLMF (2010), v1.2.8, section 3.8(iii), for native root bracketing:
https://dlmf.nist.gov/3.8.iii
API clause text was not available for this slice; no standard limits are
inferred. Source qualification of the existing Vogel, gas and transient
methods remains OPEN for later slices of issue 1997.
"""

from __future__ import annotations

import math
from collections.abc import Callable, Sequence
from dataclasses import dataclass
from typing import Any

import numpy as np

from ...common import validate
from ..hipps.valve_sizing import _nonnegative, _positive
from ._root_finding import _bisect
from .containment_capacity import ContainmentResult, G, check_containment


@dataclass(frozen=True)
class FlowOperatingPoint:
    """Local-volume operating point with both intersection residuals."""

    flow_rate_m3_s: float
    wellhead_pressure_pa: float
    bottomhole_pressure_pa: float
    opening: float
    ipr_residual_m3_s: float
    choke_residual_m3_s: float


@dataclass(frozen=True)
class StagedContainment:
    """Quasi-steady states, explicit transient bounds and pressure checks."""

    time_s: tuple[float, ...]
    stages: tuple[FlowOperatingPoint, ...]
    transient_pressure_allowance_pa: tuple[float, ...]
    peak_pressure_pa: float
    peak_time_s: float
    terminal_containment: ContainmentResult
    peak_containment: ContainmentResult


def _inflow_inputs(pressure: float, reservoir_pressure: float) -> None:
    """Validate absolute pressures without inferring an engineering basis."""
    _positive(reservoir_pressure=reservoir_pressure)
    _nonnegative(pressure=pressure)


def linear_inflow(pressure: float, reservoir_pressure: float, productivity: float) -> float:
    """Calculate q = PI*(p_res-p_bottom), clamped against reverse production.

    Args:
        pressure: Absolute bottomhole pressure [Pa].
        reservoir_pressure: Absolute reservoir pressure [Pa].
        productivity: Caller-qualified PI [m3/(s*Pa)].

    Returns:
        Local volumetric flow [m3/s]; valid for the qualified linear regime.
    """
    _inflow_inputs(pressure, reservoir_pressure)
    _positive(productivity=productivity)
    return productivity * max(reservoir_pressure - pressure, 0.0)


def vogel_inflow(pressure: float, reservoir_pressure: float, maximum_rate: float) -> float:
    """Calculate the existing repository Vogel form in a local SI basis.

    Args:
        pressure: Absolute bottomhole pressure [Pa].
        reservoir_pressure: Absolute reservoir pressure [Pa].
        maximum_rate: Caller-qualified zero-bottomhole-pressure rate [m3/s].

    Returns:
        Local volumetric flow [m3/s] for a qualified solution-gas-drive regime.
    """
    _inflow_inputs(pressure, reservoir_pressure)
    _positive(maximum_rate=maximum_rate)
    ratio = min(pressure / reservoir_pressure, 1.0)
    return max(maximum_rate * (1 - 0.2 * ratio - 0.8 * ratio**2), 0.0)


def gas_backpressure_inflow(
    pressure: float, reservoir_pressure: float, coefficient: float, exponent: float,
) -> float:
    """Calculate the repository's empirical pressure-squared inflow form.

    Args:
        pressure: Absolute bottomhole pressure [Pa].
        reservoir_pressure: Absolute reservoir pressure [Pa].
        coefficient: Caller-qualified C [m3/(s*Pa**(2*exponent))].
        exponent: Caller-qualified exponent in the existing model's 0.5–1 range.

    Returns:
        Local volumetric rate [m3/s], after caller qualification of gas basis.

    Raises:
        ValueError: For invalid coefficients or exponent.
    """
    _inflow_inputs(pressure, reservoir_pressure)
    _positive(coefficient=coefficient, exponent=exponent)
    if not 0.5 <= exponent <= 1:
        raise ValueError("back-pressure exponent must be between 0.5 and 1")
    return coefficient * math.pow(max(reservoir_pressure**2 - pressure**2, 0), exponent)


def _rate(function: Callable[[float], float], pressure: float) -> float:
    """Evaluate a rate callback at finite nonnegative Pa and require finite nonnegative m³/s."""
    pressure = validate.non_negative("pressure", pressure)
    return validate.non_negative("callback_rate", function(pressure))


def solve_operating_point(
    *, inflow: Callable[[float], float], reservoir_pressure: float,
    column_density: float, vertical_depth: float, gravity: float,
    bore_length: float, bore_diameter: float, friction_factor: float,
    outlet_pressure: float, choke_capacity: Callable[[float], float], opening: float,
) -> FlowOperatingPoint:
    """Intersect monotonic inflow, constant-density lift and choke capacity.

    Args:
        inflow: Nonnegative decreasing q(p_bottom) [m3/s], zero at reservoir.
        reservoir_pressure: Absolute reservoir pressure [Pa].
        column_density: Qualified constant fluid density [kg/m3].
        vertical_depth: Reservoir datum to wellhead vertical rise [m].
        gravity: Gravitational acceleration [m/s2].
        bore_length: Combined wellbore and stack flow-path length [m].
        bore_diameter: Equivalent constant internal bore [m].
        friction_factor: Caller-qualified Darcy friction factor, nonnegative.
        outlet_pressure: Absolute choke outlet pressure [Pa].
        choke_capacity: Nonnegative increasing full-open q(p_wellhead) [m3/s].
        opening: Remaining capacity fraction in [0, 1].

    Returns:
        Local volumetric rate and pressures, with IPR and choke residuals.
        A blocked or fully closed path returns the physical static state.

    Raises:
        TypeError: For a Boolean, None, complex, time or text scalar input.
        ValueError: For nonfinite or out-of-domain inputs, a dry-column limit
            or invalid callbacks.
    """
    # validate refuses bool, np.bool_, None, complex, time and text scalars.
    reservoir_pressure = validate.positive("reservoir_pressure", reservoir_pressure)
    column_density = validate.positive("column_density", column_density)
    gravity = validate.positive("gravity", gravity)
    bore_diameter = validate.positive("bore_diameter", bore_diameter)
    vertical_depth = validate.non_negative("vertical_depth", vertical_depth)
    bore_length = validate.non_negative("bore_length", bore_length)
    friction_factor = validate.non_negative("friction_factor", friction_factor)
    outlet_pressure = validate.non_negative("outlet_pressure", outlet_pressure)
    opening = validate.in_range("opening", opening, 0, 1)
    head = column_density * gravity * vertical_depth
    static = reservoir_pressure - head
    if static <= 0 or _rate(inflow, reservoir_pressure) != 0:
        raise ValueError("positive static pressure and zero inflow at reservoir are required")
    if opening == 0 or outlet_pressure >= static:
        return FlowOperatingPoint(0, static, reservoir_pressure, opening, 0, 0)
    area = math.pi * bore_diameter**2 / 4
    resistance = friction_factor * bore_length / bore_diameter * column_density / (2 * area**2)
    return _intersect(inflow, choke_capacity, head, resistance, outlet_pressure,
                      static, opening)


def _intersect(
    inflow: Callable[[float], float], choke: Callable[[float], float],
    head: float, resistance: float, outlet: float, static: float, opening: float,
) -> FlowOperatingPoint:
    """Nest the IPR–VLP root inside the pressure-dependent choke intersection."""
    def supply(pressure: float) -> float:
        upper = _rate(inflow, pressure + head)
        return _bisect(
            lambda q: _rate(inflow, pressure + head + resistance*q*q) - q,
            0.0, upper,
        )

    def discharge(pressure: float) -> float:
        if pressure <= outlet:
            return 0.0
        return opening * _rate(choke, pressure)

    pressure = _bisect(
        lambda p: supply(p) - discharge(p), outlet, static,
    )
    flow = supply(pressure)
    bottom = pressure + head + resistance * flow**2
    return FlowOperatingPoint(flow, pressure, bottom, opening,
                              _rate(inflow, bottom) - flow,
                              discharge(pressure) - flow)


def staged_shut_in(
    *, time_s: Sequence[float], openings: Sequence[float],
    transient_pressure_allowance_pa: Sequence[float], rated_working_pressure: float,
    **well_inputs: Any,
) -> StagedContainment:
    """Evaluate quasi-steady closure stages with explicit transient bounds.

    Args:
        time_s: Strictly increasing nonnegative stage times [s].
        openings: Nonincreasing capacity fractions, ending at zero.
        transient_pressure_allowance_pa: Required nonnegative transient
            pressure bounds at each stage [Pa]; these are not computed here.
        rated_working_pressure: Qualified stack rated working pressure [Pa].
        **well_inputs: solve_operating_point inputs, excluding opening.

    Returns:
        Stages and peak/terminal checks. The peak check's equivalent reservoir
        pressure includes the supplied transient bound, not a new reservoir value.

    Raises:
        ValueError: For incomplete closure, invalid history or mismatched units.
    """
    _validate_stages(time_s, openings, transient_pressure_allowance_pa)
    rated_working_pressure = validate.positive("rated_working_pressure",
                                               rated_working_pressure)
    stages = tuple(solve_operating_point(opening=o, **well_inputs) for o in openings)
    bounded = [s.wellhead_pressure_pa + a for s, a in zip(
        stages, transient_pressure_allowance_pa
    )]
    index = max(range(len(bounded)), key=bounded.__getitem__)
    reservoir = float(well_inputs["reservoir_pressure"])
    depth = float(well_inputs["vertical_depth"])
    density = float(well_inputs["column_density"])
    gravity = float(well_inputs["gravity"])
    # The existing pressure check uses its own G. Convert the equivalent depth
    # so rho*G*depth_equivalent equals the explicitly supplied hydrostatic head.
    equivalent_depth = depth * gravity / G
    terminal = check_containment(rated_working_pressure, reservoir, equivalent_depth, density)
    equivalent_reservoir = bounded[index] + density * gravity * depth
    peak = check_containment(rated_working_pressure, equivalent_reservoir,
                             equivalent_depth, density)
    return StagedContainment(tuple(time_s), stages, tuple(transient_pressure_allowance_pa),
                             bounded[index], time_s[index], terminal, peak)


def _validate_stages(
    times: Sequence[float], openings: Sequence[float], allowances: Sequence[float],
) -> None:
    """Require finite nonnegative vectors, increasing times and fractions closing to zero."""
    vectors = []
    for name, values in (("time_s", times), ("openings", openings),
                         ("transient_allowance", allowances)):
        # Preserve individual scalar types in mixed sequences. Inferring a
        # numeric dtype can coerce a masked integer before validation.
        if isinstance(values, (list, tuple)):
            values = np.asarray(values, dtype=object)
        vectors.append(validate.non_negative_values(name, values))
    times, openings, allowances = vectors
    if (times.ndim != 1 or not times.size or openings.shape != times.shape
            or allowances.shape != times.shape):
        raise ValueError("nonempty equally sized stage histories are required")
    if np.any(np.diff(times) <= 0):
        raise ValueError("stage times must increase strictly")
    if openings[0] > 1 or np.any(np.diff(openings) > 0) or openings[-1] != 0:
        raise ValueError("opening fractions must close monotonically from at most one to zero")


# Relative characteristic change allowed between halvings, and the most halvings.
PEAK_GRID_TOLERANCE = 1e-3
PEAK_GRID_HALVINGS = 4
# Fewest cells before the halving test starts: dt = L/(cells*a), so the
# 2L/a acoustic round trip spans 2*cells = 64 steps. Coarser grids can agree
# while all of them miss a reflected peak between samples (review round 3).
PEAK_MIN_CELLS = 32
# Bound the cost of testing a lossless interval between two march samples.
PEAK_SUBSTEPS = 64


@dataclass(frozen=True)
class TransientContainment:
    """Native elastic wellhead trajectory and computed peak pressure check."""

    time_s: tuple[float, ...]
    wellhead_pressure_pa: tuple[float, ...]
    flow_rate_m3_s: tuple[float, ...]
    peak_pressure_pa: float
    peak_time_s: float
    terminal_containment: ContainmentResult
    peak_containment: ContainmentResult


def transient_shut_in(
    *, time_s: Sequence[float], openings: Sequence[float], acoustic_speed: float,
    cells: int, duration: float, reverse_productivity: float,
    rated_working_pressure: float, **well_inputs: Any,
) -> TransientContainment:
    """Compute an elastic, constant-density well/choke transient natively.

    Args:
        time_s: Finite vector of strictly increasing knot times [s] from zero.
        openings: Paired finite fractions in [0, 1], nonincreasing to zero.
        acoustic_speed: Positive constant acoustic speed [m/s].
        cells: Minimum equal well-reach intervals, Python or NumPy integer >= 2.
        duration: Positive duration [s] covering closure and at least one grid step.
        reverse_productivity: Nonnegative injection PI [m3/(s*Pa)] above reservoir
            pressure; zero models a nonreturn formation boundary.
        rated_working_pressure: Positive stack working pressure [Pa].
        **well_inputs: Finite real solve_operating_point inputs, excluding
            opening. Reservoir pressure, density, gravity, length, diameter,
            static pressure and initial flow must be positive. Depth, friction
            and outlet pressure must be nonnegative. Require continuous
            nonincreasing inflow (zero at reservoir) and nondecreasing choke
            capacity, both returning finite nonnegative real rates.

    Returns:
        Native wellhead pressure/rate history on the finest grid used, and
        its peak containment check. Terminal_containment checks static SIWHP
        separately, not the last oscillating sample. Time rounds up by less
        than one grid step.

    Raises:
        TypeError: For a Boolean, None, complex, time or text scalar input.
        ValueError: For invalid histories, nonfinite or out-of-domain values,
            model-domain exit, nonconvergence or an unresolved peak.

    Notes:
        Pressure potential removes constant-density vertical head. The
        characteristic equations use p +/- Z*q with Z=rho*a/area and explicit
        Darcy losses (Ghidaoui et al., A Review of Water Hammer Theory and
        Practice, 2005, section 11.1, equations 63–72). The formation boundary
        intersects the incoming characteristic with the supplied production IPR
        or explicit reverse PI. The choke boundary intersects the outgoing
        characteristic with the supplied pressure-dependent capacity. Opening
        is interpolated linearly between closure knots. The grid has dt=dx/a;
        refine up to eightfold to sample every closure knot or reject the grid,
        then double cells to at least PEAK_MIN_CELLS (32, so 64 steps per 2L/a
        round trip). Two successive halvings must resolve both wellhead
        characteristics and the peak within 0.1 % of the finer peak. Returning
        waves must also resolve the sampled peak to that tolerance at any
        rating. A pass additionally reserves margin for the grid change and
        wave variation. With Darcy losses the variation is a screening estimate.
        Withhold unresolved results after four halvings. Cavitation is not modeled.
    """
    _validate_stages(time_s, openings, [0.0]*len(time_s))
    acoustic_speed = validate.positive("acoustic_speed", acoustic_speed)
    duration = validate.positive("duration", duration)
    rated_working_pressure = validate.positive("rated_working_pressure",
                                               rated_working_pressure)
    reverse_productivity = validate.non_negative("reverse_productivity",
                                                 reverse_productivity)
    # validate refuses bool, np.bool_ and np.timedelta64 before the integer test.
    if validate.positive("cells", cells) < 2 or not isinstance(cells, (int, np.integer)):
        raise ValueError("cells must be an integer >= 2")
    cells = int(cells)
    time_s = [float(t) for t in time_s]
    openings = [float(o) for o in openings]
    if time_s[0] != 0 or duration < time_s[-1]:
        raise ValueError("closure history must start at zero and fit within duration")
    initial = solve_operating_point(opening=openings[0], **well_inputs)
    length = validate.positive("bore_length", well_inputs["bore_length"])
    validate.positive("initial_flow", initial.flow_rate_m3_s)
    dt = length / (cells * acoustic_speed)
    if duration < dt:
        raise ValueError("duration must include at least one characteristic step")
    # Keep dx/a = dt. Bound automatic refinement since work grows quadratically.
    for factor in range(1, 9):
        ticks = [t / (dt / factor) for t in time_s]
        if all(abs(t - round(t)) <= 4 * math.ulp(t) for t in ticks):
            cells *= factor
            dt /= factor
            break
    else:
        raise ValueError("choose cells that resolve every closure knot")
    # Doubling keeps every closure knot on the grid.
    while cells < PEAK_MIN_CELLS:
        cells, dt = 2 * cells, dt / 2
    area = math.pi * float(well_inputs["bore_diameter"])**2 / 4
    impedance = float(well_inputs["column_density"]) * acoustic_speed / area

    def lossless_peak_resolved() -> bool:
        """Check suspect steps of the current grid using the validated lossless well."""
        # Lossless waves travel unchanged between boundaries. Follow each
        # suspect interval from the initial wave through all its returns.
        head = (float(well_inputs["column_density"]) * float(well_inputs["gravity"])
                * float(well_inputs["vertical_depth"]))
        outlet = float(well_inputs["outlet_pressure"])
        reservoir = float(well_inputs["reservoir_pressure"])
        for start in np.unique((uncertain - 1) % round_trip_steps):
            ticks = range(int(start), len(pressure) - 1, round_trip_steps)
            left = reflected[start:-1:round_trip_steps].copy()
            for part in range(1, PEAK_SUBSTEPS + 1):
                incoming = initial.wellhead_pressure_pa + impedance * initial.flow_rate_m3_s
                bound = 0.0
                for k, tick in enumerate(ticks):
                    time = (tick + part / PEAK_SUBSTEPS) * dt
                    opening = _opening_at(time, time_s, openings)
                    p, q = _choke_boundary(incoming, impedance, outlet, opening,
                                           well_inputs["choke_capacity"])
                    if p + bound > limit:
                        return False
                    if k + 1 == len(ticks):
                        break
                    # Carry the subinterval's excursion to the next return.
                    right = p - impedance * q
                    bound += abs(right - left[k])
                    left[k] = right
                    p, q = _formation_boundary(right, impedance, head, reservoir,
                                               reverse_productivity, well_inputs["inflow"])
                    incoming = p + impedance * q
        return True

    previous = _well_march(initial, time_s, openings, acoustic_speed, cells, dt,
                           math.ceil(duration / dt), reverse_productivity,
                           rated_working_pressure, well_inputs)
    agreed = 0
    for _ in range(PEAK_GRID_HALVINGS):
        cells, dt = 2 * cells, dt / 2
        finer = _well_march(initial, time_s, openings, acoustic_speed, cells, dt,
                            math.ceil(duration / dt), reverse_productivity,
                            rated_working_pressure, well_inputs)
        # Equal maxima can hide a steep reflection between samples. Compare
        # both waves throughout the ramps and their returns, including new
        # midpoints: max(|dp + Z*dq|, |dp - Z*dq|) = |dp| + Z*|dq|.
        pressure = np.asarray(finer.wellhead_pressure_pa)
        flow = np.asarray(finer.flow_rate_m3_s)
        dp = pressure - np.interp(finer.time_s, previous.time_s, previous.wellhead_pressure_pa)
        dq = flow - np.interp(finer.time_s, previous.time_s, previous.flow_rate_m3_s)
        change = max(np.max(np.abs(dp) + impedance * np.abs(dq)),
                     abs(finer.peak_pressure_pa - previous.peak_pressure_pa))
        agreed = agreed + 1 if change <= PEAK_GRID_TOLERANCE * finer.peak_pressure_pa else 0
        previous = finer
        if agreed < 2:
            continue

        # A monotone formation can reverse the slope of the returning wave
        # without amplifying its excursion. At fixed opening the choke is
        # also nonexpansive. Closing raises both p and the reflected p-Zq.
        # Thus within a step p can exceed its right endpoint by the incoming
        # excursion, and p-Zq can differ from either endpoint by that much
        # plus its endpoint swing. Carry this forward one round trip at a time.
        reflected = pressure - impedance * flow
        excursion = np.zeros_like(pressure)
        round_trip_steps = 2 * cells
        for i in range(round_trip_steps + 1, len(pressure)):
            j = i - round_trip_steps
            excursion[i] = excursion[j] + abs(reflected[j] - reflected[j - 1])
        upper = pressure + excursion
        if finer.peak_containment.is_contained and change > rated_working_pressure - np.max(upper):
            continue

        # A generous rating (or a sampled failure) says nothing about peak
        # accuracy. Check the same excursion against the peak tolerance.
        limit = finer.peak_pressure_pa * (1 + PEAK_GRID_TOLERANCE)
        uncertain = np.flatnonzero(upper > limit)
        if not uncertain.size:
            return finer
        if well_inputs["friction_factor"] != 0:
            continue  # Distributed losses require another full march.

        if lossless_peak_resolved():
            return finer
    raise ValueError(
        "peak wellhead pressure is not grid-resolved after "
        f"{PEAK_GRID_HALVINGS} halvings; choose more cells")


def _opening_at(time: float, knots: Sequence[float], fractions: Sequence[float]) -> float:
    """Interpolate the specified conductance history without extrapolating travel."""
    for index in range(1, len(knots)):
        if time < knots[index]:
            fraction = (time-knots[index-1]) / (knots[index]-knots[index-1])
            return fractions[index-1] + fraction*(fractions[index]-fractions[index-1])
    return 0.0


def _formation_boundary(
    incoming: float, impedance: float, head: float, reservoir: float,
    reverse_pi: float, inflow: Callable[[float], float],
) -> tuple[float, float]:
    """Intersect production/injection response with the incoming characteristic."""
    bottom_at_zero = incoming + head
    if bottom_at_zero <= 0:
        # The zero-flow intercept can lie below the physical production branch.
        bottom = _bisect(lambda p: (p - bottom_at_zero) / impedance - _rate(inflow, p),
                         math.nextafter(0.0, 1.0), reservoir)
        return bottom - head, (bottom - bottom_at_zero) / impedance
    if bottom_at_zero >= reservoir:
        flow = -reverse_pi*(bottom_at_zero-reservoir)/(1+reverse_pi*impedance)
    else:
        upper = _rate(inflow, bottom_at_zero)
        flow = _bisect(lambda q: q-_rate(inflow, incoming+impedance*q+head), 0, upper)
    return incoming + impedance*flow, flow


def _choke_boundary(
    outgoing: float, impedance: float, outlet: float, opening: float,
    capacity: Callable[[float], float],
) -> tuple[float, float]:
    """Intersect nonlinear or choked capacity with the outgoing characteristic."""
    if opening == 0 or outgoing <= outlet:
        return outgoing, 0.0
    upper = (outgoing-outlet) / impedance

    def residual(flow: float) -> float:
        pressure = outgoing-impedance*flow
        rate = 0.0 if pressure <= outlet else opening*_rate(capacity, pressure)
        return flow-rate

    flow = _bisect(residual, 0, upper)
    return outgoing-impedance*flow, flow


def _well_march(
    initial: FlowOperatingPoint, knots: Sequence[float], fractions: Sequence[float],
    speed: float, cells: int, dt: float, steps: int, reverse_pi: float,
    rated: float, inputs: dict[str, Any],
) -> TransientContainment:
    """Advance characteristic pressure potential with distributed bore losses."""
    density = float(inputs["column_density"])
    depth, gravity = float(inputs["vertical_depth"]), float(inputs["gravity"])
    length, diameter = float(inputs["bore_length"]), float(inputs["bore_diameter"])
    reservoir, outlet = float(inputs["reservoir_pressure"]), float(inputs["outlet_pressure"])
    inflow: Callable[[float], float] = inputs["inflow"]
    capacity: Callable[[float], float] = inputs["choke_capacity"]
    head = density*gravity*depth
    area = math.pi*diameter**2/4
    impedance = density*speed/area
    loss = float(inputs["friction_factor"])*length/cells/diameter*density/(2*area**2)
    flow = [initial.flow_rate_m3_s]*(cells+1)
    pressure = [initial.wellhead_pressure_pa + loss*flow[0]**2*(cells-i)
                for i in range(cells+1)]
    times, history_p, history_q = [0.0], [pressure[-1]], [flow[-1]]
    for step in range(1, steps+1):
        plus = [p+impedance*q-loss*q*abs(q) for p, q in zip(pressure, flow)]
        minus = [p-impedance*q+loss*q*abs(q) for p, q in zip(pressure, flow)]
        pressure = [0.0] + [(plus[i-1]+minus[i+1])/2 for i in range(1, cells)] + [0.0]
        flow = [0.0] + [(plus[i-1]-minus[i+1])/(2*impedance) for i in range(1, cells)] + [0.0]
        pressure[0], flow[0] = _formation_boundary(
            minus[1], impedance, head, reservoir, reverse_pi, inflow)
        pressure[-1], flow[-1] = _choke_boundary(
            plus[-2], impedance, outlet, _opening_at(step*dt, knots, fractions), capacity)
        actual = [p+head*(1-i/cells) for i, p in enumerate(pressure)]
        if min(actual) <= 0 or not all(math.isfinite(p) for p in actual):
            raise ValueError("well transient left the positive-pressure model domain")
        times.append(step*dt)
        history_p.append(pressure[-1])
        history_q.append(flow[-1])
    index = max(range(len(history_p)), key=history_p.__getitem__)
    terminal = check_containment(rated, reservoir, depth*gravity/G, density)
    peak = check_containment(rated, history_p[index]+head, depth*gravity/G, density)
    return TransientContainment(tuple(times), tuple(history_p), tuple(history_q),
                                history_p[index], times[index], terminal, peak)
