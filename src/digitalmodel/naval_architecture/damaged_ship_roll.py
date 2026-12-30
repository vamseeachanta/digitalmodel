"""One roll DOF about a symmetric, upright damaged equilibrium (#9478).

Planning screen only. See docs/domains/naval-architecture/damaged-ship-roll.md for the derivation,
assumed dynamic floodwater model, validity limits and model-test discrepancy.
GM and GZ MUST already include static free surface. Inertia includes A44 and
damping excludes the moving floodwater. No progressive flooding or breach flow.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path

import numpy as np
from scipy.integrate import solve_ivp

from digitalmodel.common import validate
from digitalmodel.common.limits import strictly_below, within_limit
from digitalmodel.hydrodynamics import roll_damping_screening
from digitalmodel.hydrodynamics.diffraction.roll_damping import critical_damping
from digitalmodel.hydrodynamics.roll_damping_components import RollDampingComponents
from digitalmodel.solvers.openfoam.sloshing_coupling_analysis import (
    coupled_roll_response,
)
from digitalmodel.solvers.openfoam.sloshing_coupling_models import (
    NormalizedRollCoefficients,
)

from . import tank_sloshing
from .compartment_flooding import LostBuoyancyResult
from .damage_stability import interpolate_gz
from .seakeeping import G, encounter_frequency, natural_roll_period
from .tank_gauging.free_surface import rectangular_free_surface_moment_kg_m
from .vessel_stability_screening import GZCurve


@dataclass(frozen=True)
class Floodwater:
    """Equivalent rectangular slack surface. Supply density in kg/m³, damping as a fraction."""

    length_m: float
    breadth_m: float
    depth_m: float
    permeability: float
    density_kg_m3: float
    slosh_damping_ratio: float


@dataclass(frozen=True)
class BargeDamping:
    """Inputs from roll_damping_screening.build_hull for its zero-speed run_case."""

    hull: roll_damping_screening.Hull
    parameters: Mapping
    citation_root: Path | None = None


@dataclass(frozen=True)
class DamagedRollResult:
    """Peak excursion and fundamental moments. Shares use the sum of magnitudes.

    linear_valid is True only for the GM-only answer: the largest roll over
    restoring 0.9-1.1 x GM (linear_band_deg) times harmonic_factor, including
    mean heel and higher harmonics within the screening envelope. With a GZ
    table roll_amplitude_deg is always the integrated roll and the linear
    amplitude is a diagnostic.
    """

    natural_period_s: float
    encounter_period_s: float
    sloshing_period_s: float
    damaged_gm_m: float
    damping_ratio: float
    linear_limit_deg: float
    linear_amplitude_deg: float
    linear_valid: bool
    linear_band_deg: tuple[float, float] | None
    harmonic_factor: float | None
    integrated_amplitude_deg: float | None
    roll_amplitude_deg: float
    vanishing_angle_deg: float | None
    range_end_deg: float | None
    margin_deg: float | None
    wave_moment_nm: float
    floodwater_moment_nm: float
    wave_share: float | None
    floodwater_share: float | None
    warnings: tuple[str, ...]
    notice: str = (
        "Screening result. Verify with a qualified engineer before use. "
        "Planning only. Do not use for emergency decisions aboard or in place "
        "of damage stability rules. Dynamic floodwater transfer is assumed."
    )


def _linear_limit(curve: GZCurve, gm: float) -> float:
    """First exit from the ±10% band, including exits between GZ knots."""
    previous = 0.0
    for angle, arm in zip(curve.heel_deg[1:], curve.gz_m[1:]):
        tangent = gm * math.radians(angle)
        if not within_limit(abs(arm - tangent), 0.1 * tangent):
            slope = (1.1 if arm > tangent else 0.9) * gm
            if not previous:
                return 0.0
            left = curve.gz_at(previous) - slope * math.radians(previous)
            right = arm - slope * math.radians(angle)
            return previous + (angle - previous) * left / (left - right)
        previous = angle
    return previous


def _stability(
    displacement_t,
    damaged_gm_m,
    gz_curve,
    lost_buoyancy,
    linear_limit_deg,
    limit_angle_deg,
):
    """Find the first end of positive GZ for upright, piecewise-linear roll.

    Displacement, GM and supplied angle limits are positive finite scalars.
    Supply GM and a verified linear limit, an upright lost-buoyancy result,
    or a GZ curve with optional GM. The curve needs at least three paired
    finite real heel and arm values, strictly increasing heels from 0 to at
    most 180 degrees, zero upright arm (within 1e-10 m) and positive first slope.
    Return GM, curve, linear limit, vanishing angle, range end and its name.
    """
    displacement_t = validate.positive("displacement_t", displacement_t)
    limit_name = "limit_angle_deg"
    if limit_angle_deg is not None:
        limit_angle_deg = validate.positive("limit_angle_deg", limit_angle_deg)
    if lost_buoyancy is not None:
        if gz_curve is not None or damaged_gm_m is not None:
            raise ValueError("lost_buoyancy already supplies damaged GM and GZ")
        if not isinstance(lost_buoyancy, LostBuoyancyResult):
            raise ValueError("lost_buoyancy must be a LostBuoyancyResult")
        lost_mass = validate.positive(
            "lost displacement_t", lost_buoyancy.displacement_t
        )
        if not math.isclose(lost_mass, displacement_t):
            raise ValueError("displacement_t differs from lost_buoyancy")
        heel = validate.finite(
            "equilibrium_heel_deg", lost_buoyancy.equilibrium_heel_deg
        )
        if heel != 0:
            raise ValueError("lost_buoyancy needs a stable upright equilibrium")
        gz_curve = lost_buoyancy.gz_curve
        damaged_gm_m = validate.positive("damaged_gm_m", lost_buoyancy.gm_m)
        opening = lost_buoyancy.downflooding_angle_deg
        if opening is not None:
            opening = validate.positive("downflooding_angle_deg", opening)
            if limit_angle_deg is None or opening < limit_angle_deg:
                limit_angle_deg = opening
                limit_name = "the lost_buoyancy downflooding angle"

    if gz_curve is None:
        if damaged_gm_m is None or linear_limit_deg is None:
            raise ValueError(
                "supply GZ or damaged_gm_m with a verified linear_limit_deg"
            )
        gm = validate.positive("damaged_gm_m", damaged_gm_m)
        limit = validate.positive("linear_limit_deg", linear_limit_deg)
        return gm, None, limit, None, limit_angle_deg, limit_name

    if linear_limit_deg is not None:
        raise ValueError("linear_limit_deg is derived from the GZ curve")
    if not isinstance(gz_curve, GZCurve):
        raise ValueError("gz_curve must be a GZCurve")
    angles = validate.non_negative_values("heel_deg", gz_curve.heel_deg)
    arms = validate.finite_values("gz_m", gz_curve.gz_m)
    if angles.ndim != 1 or arms.ndim != 1:
        raise ValueError("heel_deg and gz_m must be vectors")
    gz_curve = GZCurve(tuple(angles.tolist()), tuple(arms.tolist()))
    if abs(gz_curve.gz_m[0]) > 1e-10:
        raise ValueError("GZ curve must have upright equilibrium")
    if gz_curve.heel_deg[-1] > 180:
        raise ValueError("GZ curve must end within 180 degrees")
    # The right derivative at zero of the piecewise linear interpolant.
    if damaged_gm_m is None:
        damaged_gm_m = gz_curve.gz_m[1] / math.radians(gz_curve.heel_deg[1])
    gm = validate.positive("damaged_gm_m", damaged_gm_m)
    if gz_curve.gz_m[1] <= 0:
        raise ValueError("GZ curve must be stable at zero")
    end, name = gz_curve.heel_deg[-1], "the end of the GZ table"
    vanish = None
    for i in range(2, len(arms)):
        if arms[i] <= 0:
            # Invert just the first descending segment that reaches zero.
            # Order the two arms low to high, including an exact zero knot.
            vanish = validate.positive(
                "positive GZ range",
                np.interp(0, (arms[i], arms[i - 1]), (angles[i], angles[i - 1])),
            )
            end, name = vanish, "the angle of vanishing stability"
            break
    if limit_angle_deg is not None and limit_angle_deg < end:
        end, name = limit_angle_deg, limit_name
    return gm, gz_curve, _linear_limit(gz_curve, gm), vanish, end, name


def _damping(damping, stiffness, inertia, gm, period, speed):
    critical = critical_damping(stiffness, inertia, 0.0)
    warnings = ()
    if isinstance(damping, BargeDamping):
        if speed:
            raise ValueError("BargeDamping requires zero speed_m_s")
        case = roll_damping_screening.run_case(
            damping.hull, damping.parameters, damping.citation_root
        )
        if not (
            math.isclose(gm, case["GM_m"])
            and math.isclose(period, case["Tn_s"])
            and math.isclose(critical, case["critical_MNms"] * 1e6)
        ):
            raise ValueError(
                "BargeDamping must match damaged GM, inertia and stiffness"
            )
        ratio = case["pct_critical"] / 100
        warnings = (*case["flags"], *case["warnings"])
    elif isinstance(damping, RollDampingComponents):
        ratio = damping.percent_critical(stiffness, inertia, 0.0) / 100
        warnings = damping.flags
    else:
        ratio = damping
    return validate.positive("damping", ratio), critical, warnings


def _flood_response(water: Floodwater, omega: float):
    """Assumed single-mode gain relative to static heel. Return only the excess torque/rad."""
    if not isinstance(water, Floodwater):
        raise ValueError("floodwater must be Floodwater")
    breadth = validate.positive("breadth_m", water.breadth_m)
    depth = validate.positive("depth_m", water.depth_m)
    mu = validate.in_range(
        "permeability", water.permeability, 0, 1, low_inclusive=False
    )
    zeta = validate.positive("slosh_damping_ratio", water.slosh_damping_ratio)
    moment = rectangular_free_surface_moment_kg_m(
        validate.positive("length_m", water.length_m),
        breadth,
        validate.positive("density_kg_m3", water.density_kg_m3),
        fill_state="slack",
    )
    frequency = tank_sloshing.tank_natural_frequency_hz(
        tank_sloshing.SloshingInput(breadth, depth, G)
    )
    period = tank_sloshing.natural_period_s(tank_sloshing.FrequencyInput(frequency))
    r = omega * period / math.tau
    if not strictly_below(r, 0.8):
        raise ValueError("encounter frequency must be below 0.8 of sloshing frequency")
    gain = 1 / complex(1 - r * r, 2 * zeta * r)
    # EN400 pp. 4-29–30: the static term mu*g*moment is already in damaged GZ.
    excess = mu * G * moment * (gain - 1)
    if not abs(gain) or not math.isfinite(abs(excess)):
        raise ValueError("floodwater response outside numeric range")
    return period, gain, excess


@dataclass(frozen=True)
class _Equation:
    """I phi'' + B phi' + weight GZ(phi) + K phi = M cos(omega t), SI and radians."""

    curve: GZCurve
    weight: float
    inertia: float
    damping: float
    stiffness: float
    excitation: float
    omega: float
    bound_rad: float

    def rhs(self, t, state):
        angle, rate = state
        # Trial steps may straddle a terminal event. Never extrapolate GZ.
        heel = min(math.degrees(abs(angle)), self.curve.heel_deg[-1])
        gz = interpolate_gz(self.curve.heel_deg, self.curve.gz_m, heel)
        restoring = self.weight * (gz if angle >= 0 else -gz)
        torque = self.excitation * math.cos(self.omega * t)
        return rate, (
            torque - restoring - self.stiffness * angle - self.damping * rate
        ) / self.inertia

    def cycle(self, state, max_step):
        def boundary(t, y):
            return self.bound_rad - abs(y[0])

        boundary.terminal = True

        def turning_point(t, y):
            return y[1]

        period = math.tau / self.omega
        solution = solve_ivp(
            self.rhs,
            (0, period),
            state,
            method="DOP853",
            rtol=1e-9,
            atol=1e-11,
            dense_output=True,
            max_step=max_step,
            events=(boundary, turning_point),
        )
        if solution.status != 0:
            raise ValueError("integration failed or reached the roll validity limit")
        extrema = solution.y_events[1]
        peak = max(abs(solution.y[0]))
        if len(extrema):
            peak = max(peak, max(abs(extrema[:, 0])))
        if peak >= self.bound_rad:
            raise ValueError("integration reached the roll validity limit")
        return solution, float(peak)


def _steady_roll(equation: _Equation, natural_period_s: float, start=(0.0, 0.0)):
    """Settle a roll equation with positive periods, starting at rest by default.

    Use finite real SI inputs. Weight, inertia, damping, frequency and angle
    limit are positive, excitation is nonnegative and extra stiffness is signed.
    Supply paired GZ vectors at nonnegative heels, and a finite (angle in rad,
    rate in rad/s) pair inside the angle limit. Require three repeat cycles
    relative to the cycle peak, then extract the first harmonic.
    """
    if not isinstance(equation, _Equation):
        raise ValueError("equation must be a roll equation")
    natural_period_s = validate.positive("natural_period_s", natural_period_s)
    if not isinstance(equation.curve, GZCurve):
        raise ValueError("equation requires a GZCurve")
    angles = validate.non_negative_values("heel_deg", equation.curve.heel_deg)
    arms = validate.finite_values("gz_m", equation.curve.gz_m)
    if angles.ndim != 1 or arms.ndim != 1:
        raise ValueError("heel_deg and gz_m must be vectors")
    equation = _Equation(
        curve=GZCurve(tuple(angles.tolist()), tuple(arms.tolist())),
        weight=validate.positive("weight", equation.weight),
        inertia=validate.positive("inertia", equation.inertia),
        damping=validate.positive("damping", equation.damping),
        stiffness=validate.finite("stiffness", equation.stiffness),
        excitation=validate.non_negative("excitation", equation.excitation),
        omega=validate.positive("omega", equation.omega),
        bound_rad=validate.positive("bound_rad", equation.bound_rad),
    )
    period = math.tau / equation.omega
    if not 0.1 <= period / natural_period_s <= 10:
        raise ValueError("encounter period outside integration limits")
    step = min(period, natural_period_s) / 32
    state = validate.finite_values("start", start)
    if state.shape != (2,) or not strictly_below(abs(state[0]), equation.bound_rad):
        raise ValueError(
            "start must be an angle and rate inside the roll validity limit"
        )
    repeats = 0
    for _ in range(300):
        solution, peak = equation.cycle(state, step)
        final = solution.y[:, -1]
        error = math.hypot(final[0] - state[0], (final[1] - state[1]) / equation.omega)
        # An absolute angle floor can accept a transient in near-following seas.
        repeats = repeats + 1 if error <= 1e-5 * peak else 0
        if repeats == 3:
            samples = solution.sol(np.arange(256) * period / 256)[0]
            return peak, complex(np.fft.rfft(samples)[1] * 2 / len(samples))
        state = final
    raise ValueError("steady periodic roll not established within 300 cycles")


BAND = (0.9, 1.1)
# Energy gives rms(rate) <= M/(sqrt(2) * total damping). In a period the
# distance travelled is at least twice the span and at most Te * rms(rate).
# Span bounds absolute heel only if the response crosses upright.
SPAN_PER_RESONANT = math.pi / math.sqrt(2)


def _band_roll(stiffness, rest, damping_omega, moment):
    """Largest and smallest |M/Z| for restoring c*C, c in BAND (radians).

    Z(c) = c C + rest + i damping_omega with rest = K - J Omega^2. |Z|^2 is
    quadratic in c, so the smallest amplitude lies at an end of the band and
    the largest at an end or at the undamped resonance c = -rest/C inside it.
    """
    factors = [*BAND]
    tuned = -rest / stiffness
    if BAND[0] < tuned < BAND[1]:
        factors.append(tuned)
    rolls = [
        abs(moment / complex(c * stiffness + rest, damping_omega)) for c in factors
    ]
    return min(rolls[:2]), max(rolls)


HARMONIC_LIMIT = 0.5


def _harmonic_share(stiffness, effective_stiffness, damping, inertia, omega):
    """Bound mean heel plus higher harmonics as a fraction of peak roll.

    Both stiffnesses, total damping, inertia and frequency are positive finite
    SI scalars. Normalize impedance by C. The mean has Parseval weight one,
    each real harmonic has weight one half. See the report for the tail bound.
    """
    stiffness = validate.positive("stiffness", stiffness)
    omega = validate.positive("omega", omega)
    static = validate.positive("effective_stiffness", effective_stiffness) / stiffness
    mass = validate.positive("inertia", inertia) * omega**2 / stiffness
    drag = validate.positive("damping", damping) * omega / stiffness
    cutoff = 400
    total = math.fsum(
        1 / ((static - mass * n**2) ** 2 + (drag * n) ** 2) for n in range(2, cutoff)
    )
    # For n >= cutoff, use the imaginary part, or the real part if already
    # past resonance. Integrate the decreasing majorant from cutoff - 1.
    tail = 1 / (drag**2 * (cutoff - 1))
    gap = mass - static / cutoff**2
    if gap > 0:
        tail = min(tail, 1 / (3 * gap**2 * (cutoff - 1) ** 3))
    return 0.1 * math.sqrt(1 / static**2 + 2 * (total + tail))


def _governing_limit(end, end_name, wall_limit):
    """Return (bound in rad, sentence naming the limit that governs)."""
    limits = [(math.radians(15), "the assumed 15 deg small-motion limit")]
    if end is not None:
        limits.append((math.radians(end), f"{end_name} {end:.3f} deg"))
    limits.append(
        (
            wall_limit,
            f"the assumed wall-rise limit {math.degrees(wall_limit):.3f} deg "
            "at 20% of floodwater depth",
        )
    )
    return min(limits)


def damaged_ship_roll(
    *,
    displacement_t: float,
    damping: float | RollDampingComponents | BargeDamping,
    wave_height_m: float,
    wave_period_s: float,
    heading_deg: float,
    speed_m_s: float,
    floodwater: Floodwater,
    effective_inertia_kg_m2: float | None = None,
    effective_radius_m: float | None = None,
    damaged_gm_m: float | None = None,
    gz_curve: GZCurve | None = None,
    lost_buoyancy: LostBuoyancyResult | None = None,
    linear_limit_deg: float | None = None,
    limit_angle_deg: float | None = None,
) -> DamagedRollResult:
    """Regular deep-water wave. Heading 0 following, 90 beam, 180 head seas.

    All numeric inputs are finite real scalars. Height and speed are nonnegative,
    heading is in [0, 180]. Displacement, wave period, effective inertia or
    radius, GM, supplied limits, damping ratio and floodwater fields are positive.
    Permeability is at most one. GZ requires paired finite heel and arm vectors.
    Provide one effective inertia basis, and damping as a fraction of critical,
    SI components or barge screening inputs (g=9.81). Use damaged hydrostatics
    on the same displacement basis. Supply a symmetric GZ table, a lost-buoyancy
    result, or fluid GM with an independently verified 10% linear limit. Pass
    any earlier downflooding limit as limit_angle_deg. Without GZ the end of
    positive stability cannot be inferred. With negative slosh stiffness and
    forcing, verify the band through the governing angle or supply GZ. The
    GM-only bound covers encounter-periodic roll inside the assumed limits.
    """
    try:
        mass = 1000 * validate.positive("displacement_t", displacement_t)
        height = validate.non_negative("wave_height_m", wave_height_m)
        speed = validate.non_negative("speed_m_s", speed_m_s)
        heading = validate.in_range("heading_deg", heading_deg, 0, 180)
        wave = validate.positive(
            "wave frequency",
            math.tau / validate.positive("wave_period_s", wave_period_s),
        )
        slope = wave**2 * height / (2 * G)
        if not within_limit(slope, 0.1):
            raise ValueError("wave slope kH/2 exceeds 0.1")
        omega = validate.positive(
            "encounter frequency", encounter_frequency(wave, speed, heading)
        )
        if (effective_inertia_kg_m2 is None) == (effective_radius_m is None):
            raise ValueError("supply exactly one effective inertia or radius")
        if effective_inertia_kg_m2 is not None:
            inertia = validate.positive(
                "effective_inertia_kg_m2", effective_inertia_kg_m2
            )
            radius = math.sqrt(inertia / mass)
        else:
            radius = validate.positive("effective_radius_m", effective_radius_m)
            inertia = mass * radius**2
        gm, curve, linear_limit, vanish, end, end_name = _stability(
            displacement_t,
            damaged_gm_m,
            gz_curve,
            lost_buoyancy,
            linear_limit_deg,
            limit_angle_deg,
        )
        # Explicit radius overrides the beam-based default (beam is unused).
        period = validate.positive(
            "natural period", natural_roll_period(beam_m=0, gm_m=gm, kxx_m=radius)
        )
        stiffness = mass * G * gm
        ratio, critical, warnings = _damping(
            damping, stiffness, inertia, gm, period, speed
        )
        tank_period, gain, excess = _flood_response(floodwater, omega)
    except (TypeError, OverflowError, ZeroDivisionError) as exc:
        raise ValueError(f"invalid roll input: {exc}") from exc

    encounter_period = validate.positive("encounter period", math.tau / omega)
    # JMSE 14 (2026) 1829, eq. 19. Assume unit effective slope and transverse projection.
    wave_nm = (
        0.0
        if heading in (0, 180)
        else stiffness * slope * math.sin(math.radians(heading))
    )
    coefficient = NormalizedRollCoefficients(
        stiffness=-excess.real,
        damping=-excess.imag / omega,
        omega_rad_s=omega,
        reference_amplitude_rad=math.radians(1),
        frequency_support_rad_s=(omega, omega),
        amplitude_support_rad=(0, math.pi / 2),
        condition=f"Assumed unit static gain for {floodwater}, linear diagnostic only",
        normalization="per_roll_angle_and_rate",
        stiffness_unit="N.m/rad",
        damping_unit="N.m/(rad/s)",
    )
    baseline_damping = validate.positive("baseline damping", ratio * critical)
    if stiffness + coefficient.stiffness <= 0:
        raise ValueError("nonpositive total restoring stiffness")
    response = 0j
    if wave_nm:
        response = coupled_roll_response(
            inertia_kg_m2=inertia,
            restoring_nm_per_rad=stiffness,
            damping_nm_s_per_rad=baseline_damping,
            omega_rad_s=omega,
            excitation_moment_nm=wave_nm,
            coefficients=coefficient,
        ).coupled_response_rad
    linear = math.degrees(abs(response))
    # Assumed small-motion envelope, including estimated wall rise <= 20% depth.
    wall_limit = (
        0.4 * float(floodwater.depth_m) / float(floodwater.breadth_m) / abs(gain)
    )
    bound, limit_name = _governing_limit(end, end_name, wall_limit)
    total_damping = baseline_damping + coefficient.damping
    # This limits peak-to-peak travel even when the mean heel is nonzero.
    span_deg = math.degrees(SPAN_PER_RESONANT * abs(wave_nm) / (omega * total_damping))
    integrated = None
    band = None
    harmonic = None
    if curve is None:
        # GM only: the GZ may lie anywhere in the verified +-10% band, so solve
        # the harmonic balance over restoring 0.9 C to 1.1 C, resonance included.
        low, high = _band_roll(
            stiffness,
            coefficient.stiffness - inertia * omega**2,
            omega * total_damping,
            wave_nm,
        )
        band = (math.degrees(low), math.degrees(high))
        if not within_limit(band[1], linear_limit):
            raise ValueError(
                f"linear roll over restoring 0.9 to 1.1 x GM reaches {band[1]:.3f} deg, "
                f"above linear_limit_deg {linear_limit:.3f} deg; "
                "supply the damaged GZ curve"
            )
        if not strictly_below(span_deg, linear_limit):
            raise ValueError(
                f"near resonance: the energy bound {span_deg:.3f} deg on the roll "
                f"span reaches linear_limit_deg {linear_limit:.3f} deg, so a "
                "larger roll cannot be excluded; supply the damaged GZ curve"
            )
        share = 0.0
        if wave_nm:
            if not strictly_below(-coefficient.stiffness, BAND[0] * stiffness):
                raise ValueError(
                    "lower restoring band cannot exclude nonzero mean heel. "
                    "Please supply the damaged GZ curve"
                )
            share = _harmonic_share(
                stiffness,
                stiffness + coefficient.stiffness,
                total_damping,
                inertia,
                omega,
            )
        if not strictly_below(share, HARMONIC_LIMIT):
            raise ValueError(
                f"near a superharmonic resonance: mean and higher harmonics may reach {share:.3f} "
                f"of the peak (limit {HARMONIC_LIMIT}); supply the damaged GZ curve"
            )
        # Positive GZ ensures a return through upright for K >= 0. For K < 0
        # the verified lower slope must dominate -K throughout the envelope.
        if wave_nm and coefficient.stiffness < 0 and math.radians(linear_limit) < bound:
            raise ValueError(
                f"nonzero mean heel cannot be excluded beyond linear_limit_deg "
                f"{linear_limit:.3f} deg up to {limit_name}; supply the damaged GZ curve"
            )
        harmonic = 1 / (1 - share)
        peak = math.radians(band[1] * harmonic)
        if not within_limit(math.degrees(peak), linear_limit):
            raise ValueError(
                f"roll with harmonic allowance {math.degrees(peak):.3f} deg is above "
                f"linear_limit_deg {linear_limit:.3f} deg; supply the damaged GZ curve"
            )
    elif wave_nm:
        # Using the same solver throughout removes the artificial switch only.
        equation = _Equation(
            curve,
            mass * G,
            inertia,
            total_damping,
            coefficient.stiffness,
            wave_nm,
            omega,
            bound,
        )
        try:
            peak, response = _steady_roll(equation, period)
        except ValueError as exc:
            if "validity limit" in str(exc):
                raise ValueError(
                    f"integrated roll reaches {limit_name}, which governs"
                ) from exc
            raise
        integrated = math.degrees(peak)
        # On each piece the total restoring moment is affine. Check both
        # knots and the (possibly interpolated) end of the screening range.
        end_deg = min(math.degrees(bound), curve.heel_deg[-1])
        restoring_positive = all(
            strictly_below(-coefficient.stiffness * math.radians(a), mass * G * z)
            for a, z in zip(curve.heel_deg[1:], curve.gz_m[1:])
            if a < end_deg
        ) and strictly_below(
            -coefficient.stiffness * math.radians(end_deg),
            mass * G * curve.gz_at(end_deg),
        )
        if not restoring_positive:
            warnings = (
                *warnings,
                f"Roll from rest. Total restoring may reverse by {limit_name}. "
                "A larger steady roll about a nonzero mean heel may coexist.",
            )
        elif not strictly_below(span_deg, math.degrees(bound)):
            warnings = (
                *warnings,
                f"Roll from rest. The energy bound {span_deg:.3f} deg on the roll "
                f"span reaches {limit_name}. A larger steady roll may coexist.",
            )
    else:
        peak, integrated = 0.0, 0.0
    if not strictly_below(peak, bound):
        raise ValueError(f"roll reaches {limit_name}, which governs")
    if end is None:
        warnings = (
            *warnings,
            "Range of stability not established without GZ or limit_angle_deg.",
        )
    elif vanish is None:
        warnings = (
            *warnings,
            "Vanishing angle not established. Margin uses available range only.",
        )
    flood_nm = abs(excess * response)
    total = validate.non_negative("moment sum", wave_nm + flood_nm)
    return DamagedRollResult(
        natural_period_s=period,
        encounter_period_s=encounter_period,
        sloshing_period_s=tank_period,
        damaged_gm_m=gm,
        damping_ratio=ratio,
        linear_limit_deg=linear_limit,
        linear_amplitude_deg=linear,
        linear_valid=band is not None,
        linear_band_deg=band,
        harmonic_factor=harmonic,
        integrated_amplitude_deg=integrated,
        roll_amplitude_deg=math.degrees(peak),
        vanishing_angle_deg=vanish,
        range_end_deg=end,
        margin_deg=None if end is None else end - math.degrees(peak),
        wave_moment_nm=wave_nm,
        floodwater_moment_nm=flood_nm,
        wave_share=wave_nm / total if total else None,
        floodwater_share=flood_nm / total if total else None,
        warnings=warnings,
    )
