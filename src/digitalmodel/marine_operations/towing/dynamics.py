"""One-dimensional tug and barge surge with a tension-only spring."""

import math
from bisect import bisect_left
from dataclasses import dataclass

from scipy.integrate import solve_ivp
from scipy.optimize import brentq

from digitalmodel.tug.constants import SEAWATER_DENSITY_T_M3

from ._validation import number, positive
from .drift_force import Flow, drift_force


@dataclass(frozen=True)
class SurgeSample:
    time_s: float
    gap_m: float
    tug_speed_m_s: float
    barge_speed_m_s: float
    tension_n: float


@dataclass(frozen=True)
class TowHistory:
    samples: tuple[SurgeSample, ...]
    contact: bool
    peak_tension_n: float


def simulate_tow(
    *,
    tug_mass_kg: float,
    barge_mass_kg: float,
    tug_force_n: float,
    current: Flow,
    wind: Flow,
    initial_gap_m: float,
    slack_gap_m: float,
    stiffness_n_m: float,
    duration_s: float,
    tug_speed_m_s: float = 0.0,
    barge_speed_m_s: float = 0.0,
    water_density_kg_m3: float = 1000 * SEAWATER_DENSITY_T_M3,
    max_step_s: float = 0.5,
) -> TowHistory:
    """Integrate two effective masses along +x, stopping at zero hull gap.

    The tug is ahead. Supply its constant net thrust excluding the line.
    The horizontal spring goes slack below slack_gap_m. The barge receives
    speed-dependent drag and the opposite line force. No impact model.
    """
    positive(
        tug_mass_kg=tug_mass_kg,
        barge_mass_kg=barge_mass_kg,
        initial_gap_m=initial_gap_m,
        slack_gap_m=slack_gap_m,
        stiffness_n_m=stiffness_n_m,
        duration_s=duration_s,
        max_step_s=max_step_s,
        water_density_kg_m3=water_density_kg_m3,
    )
    tug_force_n = number("tug_force_n", tug_force_n)
    tug_speed_m_s = number("tug_speed_m_s", tug_speed_m_s)
    barge_speed_m_s = number("barge_speed_m_s", barge_speed_m_s)
    if not all(map(math.isfinite, (tug_force_n, tug_speed_m_s, barge_speed_m_s))):
        raise ValueError("thrust and initial speeds must be finite")
    if current.velocity_m_s[1] or wind.velocity_m_s[1]:
        raise ValueError("surge model requires axial current and wind")

    def tension(gap: float) -> float:
        return stiffness_n_m * max(gap - slack_gap_m, 0.0)

    def rates(time, state):
        gap, tug_speed, barge_speed = state
        pull = tension(gap)
        drag = drift_force(
            current=current,
            wind=wind,
            tow_velocity_m_s=(barge_speed, 0.0),
            water_density_kg_m3=water_density_kg_m3,
        ).total_n[0]
        return (
            tug_speed - barge_speed,
            (tug_force_n - pull) / tug_mass_kg,
            (drag + pull) / barge_mass_kg,
        )

    def contact(time, state):
        return state[0]

    contact.terminal = True

    def turning_point(time, state):
        return state[1] - state[2]

    # Resolve the relative mode even with a coarse user sampling limit.
    omega = math.sqrt(stiffness_n_m * (1 / tug_mass_kg + 1 / barge_mass_kg))
    atol = 1e-10
    solution = solve_ivp(
        rates,
        (0.0, duration_s),
        (initial_gap_m, tug_speed_m_s, barge_speed_m_s),
        events=(contact, turning_point),
        dense_output=True,
        max_step=min(max_step_s, math.tau / (40 * omega)),
        rtol=1e-8,
        atol=atol,
    )
    if not solution.success:
        raise RuntimeError(solution.message)

    # A brief overlap can begin and end within a single integration step.
    # Check gap extrema for both missed contact and peak spring extension.
    hit = solution.status == 1 or solution.y[0, -1] <= atol
    end = float(solution.t[-1])
    peak = 0.0
    for time, (gap, _, _) in zip(solution.t_events[1], solution.y_events[1]):
        if gap <= atol:
            # A tangency within solver tolerance need not bracket a zero.
            end = time
            if gap < -atol:
                start = solution.t[bisect_left(solution.t, time) - 1]
                end = brentq(lambda t: solution.sol(t)[0], start, time)
            hit = True
            break
        peak = max(peak, float(tension(gap)))
    samples = [
        SurgeSample(float(t), float(gap), float(vt), float(vb), float(tension(gap)))
        for t, (gap, vt, vb) in zip(solution.t, solution.y.T)
        if t < end
    ]
    gap, vt, vb = solution.sol(end)
    final_gap = 0.0 if hit else float(gap)
    samples.append(
        SurgeSample(end, final_gap, float(vt), float(vb), tension(final_gap))
    )
    peak = max(peak, max(sample.tension_n for sample in samples))
    return TowHistory(tuple(samples), hit, peak)
