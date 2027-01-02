"""Power generation screens: load-step frequency response and capacity reliability.

Engines of the planned Deckhand MCP tools ``microgrid_load_step_screen`` and
``generation_capacity_reliability`` (issue #8065). Screening only: neither
replaces a dynamic study or a utility-grade reliability study.

Load step (``microgrid_load_step_screen``)
------------------------------------------
Aggregate single-machine model in per unit on ``system_mva``, frequency
deviation ``x = df / f0``:

- Swing equation ``2 H dx/dt = dPm - dPL - D x`` (Kundur, Power System
  Stability and Control, 1994, section 3.9).
- Speed governor with droop ``R`` and one time constant ``Tg``:
  ``Tg dPm/dt = -dPm - x / R`` (Kundur 1994, section 11.1).
- Initial rate of change of frequency at the step: ``-dPL / (2 H) * f0``.
- Steady state (composite regulating characteristic, Kundur 1994,
  section 11.1): ``x_ss = -dPL / (D + 1 / R)``.
- Nadir: exact step response of the second-order system
  ``2 H Tg s^2 + (2 H + D Tg) s + (D + 1/R) = 0``, under-, critically or
  over-damped (derived here from the two equations above). An overdamped
  response can have an interior nadir below the steady-state frequency.
- Settling time: the time after which ``|x(t) - x_ss|`` stays within 2 % of
  ``|x_ss|``, from the envelope of the exact transient (amplitude
  ``hypot(a, b) e^(-sigma t)`` when underdamped, ``|c1 + c2 t| exp(rr t)``
  after the last peak for critical damping, and the sum of magnitudes
  ``|c1| exp(r1 t) + |c2| exp(r2 t)`` when overdamped).
  The amplitude of the transient is several times the final
  deviation in a lightly damped system, so a fixed ``4 / (zeta wn)`` would
  report settling while the response is still far outside the band.

The model is linear. It does not limit the governor to the spinning reserve,
does not model turbine or engine dynamics beyond ``Tg``, inverter-based
resources, voltage dependence of load, or protection. When the step exceeds the
spinning reserve, the shortfall is a load-shed requirement and the linear nadir
is not valid. Frequency limits (IEEE 1547, NERC, utility or island rules) are not
held here: give ``nadir_limit_hz`` and ``rocof_limit_hz_per_s`` from the
governing document.

Capacity reliability (``generation_capacity_reliability``)
-----------------------------------------------------------
The screen builds the capacity outage probability table by adding one
independent two-state unit at a time. Each unit is on forced outage with
probability equal to its forced outage rate and in service otherwise.
Loss-of-load probability at a constant load is the probability that available
capacity is below the load. See ``RELIABILITY_REFERENCES`` for the
assumed table location and the conflicting edition records for Billinton and Allan.
Forced outage rates are user input: IEEE 493 (Gold Book) data are not held here,
so no default rate is given (not established without the user's source).
"""

from __future__ import annotations

import math
from fractions import Fraction
from typing import Any, Sequence

from digitalmodel.common import validate

__all__ = [
    "microgrid_load_step_screen",
    "capacity_outage_table",
    "generation_capacity_reliability",
]

SCREENING_NOTICE = (
    "Screening estimate. It does not replace a dynamic stability study or a "
    "generation adequacy study by a qualified engineer."
)

LOAD_STEP_REFERENCES = [
    "Kundur, Power System Stability and Control (1994), section 3.9: swing equation, "
    "inertia constant H",
    "Kundur (1994), section 11.1: governor droop and composite regulating characteristic",
    "Frequency and RoCoF limits: user supplied (IEEE 1547 and NERC values not held here)",
]

RELIABILITY_REFERENCES = [
    "Billinton and Allan, Reliability Evaluation of Power Systems (1996), "
    "chapter 2, pp. 18–82 (doi:10.1007/978-1-4899-1860-4_2). "
    "The Library of Congress record (LCCN 96027011) gives 2nd ed.; "
    "Springer's catalogue lists edition 1. "
    "Capacity outage probability tables: §2.2.2, p. 24 (assumed). "
    "The method text is unverified.",
    "Forced outage rates: user supplied (IEEE 493 values not held here: not established)",
]

HOURS_PER_YEAR = 8760.0


def _finite(name: str, value: Any, *, positive: bool = True, allow_zero: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    v = float(value)
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite")
    if positive and (v < 0 or (v == 0 and not allow_zero)):
        raise ValueError(f"{name} must be {'>= 0' if allow_zero else '> 0'}")
    return v


def _settling_from_envelope(
    envelope, x_ss_abs: float, time_scale: float, band: float = 0.02, start: float = 0.0
) -> float:
    """Time after which the transient envelope stays within ``band`` of ``x_ss``.

    ``envelope(t)`` bounds ``|x(t) - x_ss|`` and decays to zero monotonically from
    ``start`` onward; the search begins there, so a response whose transient
    passes through zero and grows again (a critically damped one with terms of
    opposite sign) is not cut off at its first entry into the band. The crossing
    is bracketed by doubling and then bisected.
    """
    target = band * x_ss_abs
    if target <= 0:
        return math.inf
    lo = max(0.0, start)
    hi = max(lo + time_scale, lo + 1e-9)
    for _ in range(200):
        if envelope(hi) <= target:
            break
        hi *= 2.0
    else:
        return math.inf
    if envelope(lo) <= target:
        return lo
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if envelope(mid) > target:
            lo = mid
        else:
            hi = mid
    return hi


def _step_response(h: float, r: float, d: float, tg: float, p: float) -> dict[str, float]:
    """Nadir of x(t) for a step p (pu) in the swing-plus-governor model."""
    a2 = 2.0 * h * tg
    a1 = 2.0 * h + d * tg
    a0 = d + 1.0 / r
    x_ss = -p / a0
    dx0 = -p / (2.0 * h)
    wn = math.sqrt(a0 / a2)
    zeta = a1 / (2.0 * math.sqrt(a0 * a2))
    sigma = zeta * wn
    if zeta < 1.0 - 1e-9:
        wd = wn * math.sqrt(1.0 - zeta**2)
        a = -x_ss
        b = (dx0 + sigma * a) / wd
        t_n = (math.atan2(wd * b - sigma * a, sigma * b + wd * a) % math.pi) / wd
        x_n = x_ss + math.exp(-sigma * t_n) * (a * math.cos(wd * t_n) + b * math.sin(wd * t_n))
        settling = _settling_from_envelope(
            lambda t: math.hypot(a, b) * math.exp(-sigma * t), abs(x_ss), 1.0 / sigma
        )
    elif zeta > 1.0 + 1e-9:
        root = math.sqrt(a1**2 - 4.0 * a2 * a0)
        r1 = (-a1 + root) / (2.0 * a2)  # slow root
        r2 = (-a1 - root) / (2.0 * a2)  # fast root
        c2 = (dx0 + r1 * x_ss) / (r2 - r1)
        c1 = -x_ss - c2
        ratio = -r2 * c2 / (r1 * c1) if c1 != 0 else 0.0
        t_n = math.log(ratio) / (r1 - r2) if ratio > 0 else math.inf
        if math.isfinite(t_n) and t_n > 0:
            x_n = x_ss + c1 * math.exp(r1 * t_n) + c2 * math.exp(r2 * t_n)
        else:
            t_n, x_n = math.inf, x_ss
        settling = _settling_from_envelope(
            lambda t: abs(c1) * math.exp(r1 * t) + abs(c2) * math.exp(r2 * t),
            abs(x_ss),
            1.0 / abs(r1),
        )
    else:
        rr = -a1 / (2.0 * a2)
        c1 = -x_ss
        c2 = dx0 - rr * c1
        t_n = -(rr * c1 + c2) / (rr * c2) if c2 != 0 else math.inf
        if math.isfinite(t_n) and t_n > 0:
            x_n = x_ss + (c1 + c2 * t_n) * math.exp(rr * t_n)
        else:
            t_n, x_n = math.inf, x_ss
        # |c1 + c2 t| exp(rr t) falls to zero at t = -c1 / c2 and rises again to a
        # peak at c2 + rr (c1 + c2 t) = 0; search from that peak so the crossing
        # found is the last one.
        t_peak = -1.0 / rr - c1 / c2 if c2 != 0 else 0.0
        settling = _settling_from_envelope(
            lambda t: abs(c1 + c2 * t) * math.exp(rr * t),
            abs(x_ss),
            1.0 / abs(rr),
            start=max(0.0, t_peak),
        )
    return {
        "x_nadir": min(x_n, x_ss),
        "t_nadir": t_n,
        "zeta": zeta,
        "wn": wn,
        "settling": settling,
    }


def microgrid_load_step_screen(
    inertia_constant_h_s: float,
    droop_pct: float,
    system_mva: float,
    step_load_mw: float,
    spinning_reserve_mw: float,
    *,
    governor_time_constant_s: float | None = None,
    load_damping_pu: float = 0.0,
    nominal_frequency_hz: float = 60.0,
    nadir_limit_hz: float | None = None,
    rocof_limit_hz_per_s: float | None = None,
) -> dict[str, Any]:
    """Frequency response of an islanded system to a sudden load step.

    ``inertia_constant_h_s`` is the aggregate H of the online units on the
    ``system_mva`` base [s]; ``droop_pct`` the governor droop [% speed for 100 %
    power]; ``step_load_mw`` the load added at once [MW]; ``spinning_reserve_mw``
    the headroom of the online units [MW]. ``governor_time_constant_s`` [s] is
    needed for the nadir and settling time; without it they are not established.
    ``load_damping_pu`` is D [pu power per pu frequency]; 0 neglects load relief.
    Frequency deviations are negative for a load increase.
    """
    h = _finite("inertia_constant_h_s", inertia_constant_h_s)
    r = _finite("droop_pct", droop_pct) / 100.0
    s = _finite("system_mva", system_mva)
    step = _finite("step_load_mw", step_load_mw)
    reserve = _finite("spinning_reserve_mw", spinning_reserve_mw, allow_zero=True)
    d = _finite("load_damping_pu", load_damping_pu, allow_zero=True)
    f0 = _finite("nominal_frequency_hz", nominal_frequency_hz)
    tg = None
    if governor_time_constant_s is not None:
        tg = _finite("governor_time_constant_s", governor_time_constant_s)
    if nadir_limit_hz is not None:
        nadir_limit_hz = _finite("nadir_limit_hz", nadir_limit_hz)
        if nadir_limit_hz >= f0:
            raise ValueError("nadir_limit_hz must be below nominal_frequency_hz")
    if rocof_limit_hz_per_s is not None:
        rocof_limit_hz_per_s = _finite("rocof_limit_hz_per_s", rocof_limit_hz_per_s)

    p = step / s
    warnings: list[str] = []
    rocof = -p / (2.0 * h) * f0
    x_ss = -p / (d + 1.0 / r)

    nadir_dev = t_nadir = zeta = wn = settling = None
    if tg is None:
        warnings.append(
            "frequency nadir and settling time not established: give "
            "governor_time_constant_s from the unit or governor data"
        )
    else:
        resp = _step_response(h, r, d, tg, p)
        nadir_dev = resp["x_nadir"] * f0
        t_nadir = resp["t_nadir"] if math.isfinite(resp["t_nadir"]) else None
        zeta, wn, settling = resp["zeta"], resp["wn"], resp["settling"]

    shed_reserve = max(0.0, step - reserve)
    shed_nadir = 0.0
    within = None
    if shed_reserve > 0:
        warnings.append(
            f"step {step:.3f} MW exceeds spinning reserve {reserve:.3f} MW: shed at least "
            f"{shed_reserve:.3f} MW; the linear nadir is not valid beyond the reserve"
        )
    if nadir_limit_hz is not None:
        if nadir_dev is None:
            warnings.append("nadir limit not checked: nadir not established")
        elif shed_reserve > 0:
            # The governor cannot deliver the step, so the linear nadir is not a
            # result to judge the limit by; the shed requirement stands on its own.
            warnings.append(
                "nadir limit not resolved: the step exceeds the spinning reserve, so the "
                "linear nadir is not valid; judge the limit on the post-shed step"
            )
        else:
            allowed = nadir_limit_hz - f0
            within = nadir_dev >= allowed
            if not within:
                # Deviation is linear in the step in this model.
                shed_nadir = step * (1.0 - allowed / nadir_dev)
    if shed_reserve > 0:
        # Only the nadir-derived requirement rests on the saturated governor.
        shed_nadir = 0.0
    rocof_within = None
    shed_rocof = 0.0
    if rocof_limit_hz_per_s is not None:
        rocof_within = abs(rocof) <= rocof_limit_hz_per_s
        if not rocof_within:
            # The initial RoCoF is set by inertia alone, so this requirement holds
            # whether or not the governor can deliver the step.
            shed_rocof = step * (1.0 - rocof_limit_hz_per_s / abs(rocof))
    if nadir_limit_hz is None and rocof_limit_hz_per_s is None:
        warnings.append(
            "no frequency or RoCoF limit given: limits are not held here; give the "
            "values from the governing interconnection or island rule"
        )
    warnings.append(
        "linear aggregate model: governor output not capped at the reserve; engine or "
        "turbine dynamics beyond Tg, inverter resources and protection not modelled"
    )

    return {
        "per_unit_step": p,
        "nominal_frequency_hz": f0,
        "rocof_hz_per_s": rocof,
        "rocof_within_limit": rocof_within,
        "steady_state_deviation_hz": x_ss * f0,
        "steady_state_frequency_hz": f0 + x_ss * f0,
        "frequency_nadir_deviation_hz": nadir_dev,
        "frequency_nadir_hz": None if nadir_dev is None else f0 + nadir_dev,
        "time_to_nadir_s": t_nadir,
        "damping_ratio": zeta,
        "natural_frequency_rad_s": wn,
        "settling_time_s": settling,
        "settling_band_pct": 2.0,
        "nadir_within_limit": within,
        "load_shed_required_mw": max(shed_reserve, shed_nadir, shed_rocof),
        "warnings": warnings,
        "review": [],
        "screening_notice": SCREENING_NOTICE,
        "references": list(LOAD_STEP_REFERENCES),
    }


def _check_units(unit_ratings_mw: Sequence[float], forced_outage_rates: Sequence[float]):
    """Check paired vectors of positive MW ratings and probabilities in [0, 1]."""
    ratings = validate.non_negative_values("unit_ratings_mw", unit_ratings_mw)
    fors = validate.non_negative_values("forced_outage_rates", forced_outage_rates)
    if ratings.ndim != 1 or fors.ndim != 1:
        raise ValueError("unit_ratings_mw and forced_outage_rates must be one-dimensional")
    if not ratings.size:
        raise ValueError("give at least one unit")
    if len(ratings) != len(fors):
        raise ValueError("unit_ratings_mw and forced_outage_rates differ in length")
    if (ratings == 0).any():
        raise ValueError("unit_ratings_mw must be positive")
    if (fors > 1).any():
        raise ValueError("forced_outage_rates must be in [0, 1]")
    return ratings.tolist(), fors.tolist()


def capacity_outage_table(
    unit_ratings_mw: Sequence[float], forced_outage_rates: Sequence[float]
) -> list[dict[str, float]]:
    """Exact capacity outage probability table of independent two-state units.

    Supply equal-length, nonempty vectors of finite positive ratings in MW
    and finite outage probabilities in [0, 1]. Total MW must fit in a float.
    Rows are ordered by increasing outage. Starting at the largest outage,
    group positive outages within 1e-9 MW of it or with the same float value.
    Repeat from the next ungrouped outage. Combined rows show the largest
    outage and least remaining capacity to nine decimal places, preserving
    positive values that would round to zero.

    Fields are ``capacity_out_mw``,
    ``capacity_available_mw``, ``probability`` (this group) and
    ``cumulative_probability`` (this group and all larger outages).
    """
    rows, _ = _outage_distribution(unit_ratings_mw, forced_outage_rates, load_mw=0.0)
    return rows


# Capacity comparisons use this tolerance so that decimal ratings summing to the
# load (10.1 + 20.2 = 30.299999999999997) count as carrying it.
_MW_DIGITS = 9
_MW_TOL = 10.0 ** -_MW_DIGITS


def _outage_distribution(
    unit_ratings_mw: Sequence[float], forced_outage_rates: Sequence[float], load_mw: float
) -> tuple[list[dict[str, float]], float]:
    """Use capacity_outage_table inputs and a finite nonnegative load (zero for table only)."""
    ratings, fors = _check_units(unit_ratings_mw, forced_outage_rates)
    load = validate.non_negative("load_mw", load_mw)
    # Sum the supplied decimal ratings exactly, even across large differences
    # in scale. In particular, 0.1 + 0.2 and 0.3 have the same capacity.
    capacities = [Fraction(str(c)) for c in ratings]
    installed = sum(capacities)
    validate.finite("unit_ratings_mw total", installed)
    # The product of the rate denominators is common to every state.
    # Keep integer weights until reporting, so the total is exactly one.
    table = {Fraction(0): 1}
    total = 1
    for c, q in zip(capacities, fors):
        down, denominator = Fraction(str(q)).as_integer_ratio()
        total *= denominator
        new: dict[Fraction, int] = {}
        for out, weight in table.items():
            new[out] = new.get(out, 0) + weight * (denominator - down)
            key = out + c
            new[key] = new.get(key, 0) + weight * down
        table = new

    groups: list[tuple[float, float, int]] = []
    group_max = installed
    lost = 0
    for mw in sorted(table, reverse=True):
        out = float(mw)
        available = float(installed - mw)
        weight = table[mw]
        # Equal reported outages may leave different small units available.
        # Check the load on each state before grouping for display.
        if available < load - _MW_TOL:
            lost += weight
        # Anchor at the largest outage so successive small gaps cannot
        # widen a group. Keep zero separate for the installed capacity.
        if groups and mw and (out == float(group_max) or group_max - mw <= _MW_TOL):
            largest, least, previous = groups[-1]
            groups[-1] = (
                round(largest, _MW_DIGITS) or largest,
                round(least, _MW_DIGITS) or least,
                previous + weight,
            )
            continue
        group_max = mw
        groups.append((out, available, weight))

    rows = []
    cum = 0
    for out, available, weight in groups:
        cum += weight
        rows.append(
            {
                "capacity_out_mw": out,
                "capacity_available_mw": available,
                "probability": weight / total,
                "cumulative_probability": cum / total,
            }
        )
    rows.reverse()
    return rows, lost / total


def generation_capacity_reliability(
    unit_ratings_mw: Sequence[float],
    forced_outage_rates: Sequence[float],
    load_mw: float,
    n_plus_k: int = 1,
) -> dict[str, Any]:
    """Capacity outage table, loss-of-load probability and an N+k check.

    Ratings and rates follow ``capacity_outage_table``. The constant load
    must be finite and positive in MW. ``n_plus_k`` is a nonnegative integer
    smaller than the unit count. It specifies the number of the
    largest units that may be out while the rest carry the load (deterministic
    check). With unchanged availability, using the peak load all year gives
    an upper bound on expected shortfall hours for a load duration curve.
    Equality is possible. Using the mean load gives no such bound.
    Loss of load is evaluated for each state before grouping reported outages.
    """
    ratings, fors = _check_units(unit_ratings_mw, forced_outage_rates)
    try:
        load = validate.positive("load_mw", load_mw)
        count = validate.non_negative("n_plus_k", n_plus_k)
    except TypeError as exc:
        raise ValueError(str(exc)) from None
    if not count.is_integer():
        raise ValueError("n_plus_k must be an integer >= 0")
    k = int(count)
    if k >= len(ratings):
        raise ValueError("n_plus_k must be smaller than the number of units")

    table, lolp = _outage_distribution(ratings, fors, load)
    installed = table[0]["capacity_available_mw"]
    expected = sum(c * (1.0 - q) for c, q in zip(ratings, fors))
    after = math.fsum(sorted(ratings)[: len(ratings) - k])
    warnings: list[str] = []
    if installed < load - _MW_TOL:
        warnings.append(f"installed capacity {installed:.3f} MW is below the load {load:.3f} MW")
    warnings.append(
        "independent two-state units: common-cause outages, fuel supply, derated states "
        "and planned maintenance are not modelled"
    )
    return {
        "installed_capacity_mw": installed,
        "load_mw": load,
        "capacity_outage_table": table,
        "loss_of_load_probability": lolp,
        "probability_load_served": 1.0 - lolp,
        "loss_of_load_expectation_h_per_yr_constant_load": lolp * HOURS_PER_YEAR,
        "expected_available_capacity_mw": expected,
        "expected_capacity_availability": expected / installed,
        "n_plus_k": {
            "k": k,
            "capacity_after_outage_mw": after,
            "margin_mw": after - load,
            "passes": after >= load - _MW_TOL,
        },
        "warnings": warnings,
        "review": [],
        "screening_notice": SCREENING_NOTICE,
        "references": list(RELIABILITY_REFERENCES),
    }
