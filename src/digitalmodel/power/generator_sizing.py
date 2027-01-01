"""Genset sizing screen: site derating, unit count and step voltage dip (issue #8065).

Engine of the planned Deckhand tool ``generator_sizing_screen``. Screening only.

- Site derating: the caller supplies the manufacturer's linear rates
  (percent per 100 m above an altitude, percent per degree C above a
  temperature). Without them the rated kW and the unit count are not established.
- Unit count (issue #9755): ``N = max(ceil(required rated kW / unit kW),
  ceil(required rated kVA / unit nameplate kVA))`` running units, a ratio on a
  whole number counting as on it, then redundancy ``n`` (+0), ``n+1``, ``n+2``
  or ``2n``. The required kVA uses the load power factor; the unit kVA is the
  manufacturer's nameplate ``unit_rating_kva``, whose rated power factor can
  differ from the load's. Without it the count and the dip are not established.
- Initial voltage dip: assume an unloaded generator behind its subtransient
  reactance ``Xd''`` and a purely inductive constant-impedance step of the
  calculated kVA. On the base of the ``N`` running units' nameplate kVA,
  ``dip = Xd'' S / (1 + Xd'' S)`` with ``S = step kVA / (N x unit_rating_kva)``.
  This is the dip before excitation recovery. Engine speed effects can deepen
  it, so it is not an upper bound; the maximum transient dip is not verified.
  Voltage regulator action and the motor's own power factor are not modelled.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate

__all__ = ["generator_sizing_screen"]

SCREENING_NOTICE = (
    "Screening estimate. It does not replace the genset manufacturer's sizing or a "
    "motor-starting study by a qualified engineer."
)

REFERENCES = [
    "Site derating rates and thresholds from the manufacturer, supplied by the caller",
    "Voltage divider with a purely inductive step (assumed)",
]

# A derating loss within this relative tolerance of 100 % counts as 100 %
# (no capacity); the same tolerance as a unit-count ratio on a whole number.
_LOSS_REL_TOL = 1e-9

_REDUNDANCY = {"n": lambda n: n, "n+1": lambda n: n + 1, "n+2": lambda n: n + 2, "2n": lambda n: 2 * n}


def _count(required: float, rating: float) -> int:
    """Units of ``rating`` that carry ``required``; a ratio on a whole number counts as on it."""
    ratio = required / rating
    nearest = round(ratio)
    if math.isclose(ratio, nearest, rel_tol=1e-9):
        return max(1, int(nearest))
    return max(1, math.ceil(ratio))


def generator_sizing_screen(
    load_profile_kw: Any,
    step_load_kw: float,
    motor_starting_kva: float,
    power_factor: float,
    altitude_m: float,
    ambient_temp_c: float,
    redundancy: str = "n+1",
    *,
    unit_rating_kw: float | None = None,
    unit_rating_kva: float | None = None,
    altitude_derate_pct_per_100m: float | None = None,
    derate_above_altitude_m: float | None = None,
    temp_derate_pct_per_c: float | None = None,
    derate_above_temp_c: float | None = None,
    xd_subtransient_pu: float | None = None,
) -> dict[str, Any]:
    """Required genset kW and kVA, unit count and initial voltage dip.

    The dip assumes a purely inductive step at the calculated kVA, before
    excitation recovery; the maximum transient dip is not verified.

    Inputs: ``load_profile_kw`` finite, non-negative values with a positive peak
    [kW]; ``step_load_kw`` and ``motor_starting_kva`` non-negative [kW, kVA];
    ``power_factor`` in (0, 1]; ``altitude_m`` in [-500, 11000] m;
    ``ambient_temp_c`` in [-60, 60] C; ``redundancy`` one of ``n``, ``n+1``,
    ``n+2``, ``2n``. Keyword inputs from the manufacturer's data:
    ``unit_rating_kw`` positive; ``unit_rating_kva`` the nameplate kVA,
    positive and at least ``unit_rating_kw``; the two derating rates non-negative, each with
    its threshold (altitude in [-500, 11000] m, temperature in [-60, 60] C),
    and each derating loss at the site below 100 % (a loss within a relative
    1e-9 of 100 % counts as no capacity and raises ``ValueError``);
    ``xd_subtransient_pu`` positive, on the unit's own kVA base.
    """
    loads = validate.non_negative_values("load_profile_kw", load_profile_kw).ravel()
    if loads.size == 0:
        raise ValueError("load_profile_kw must hold at least one value")
    peak = float(loads.max())
    if peak <= 0:
        raise ValueError("load_profile_kw must have a positive peak")
    step = validate.non_negative("step_load_kw", step_load_kw)
    motor = validate.non_negative("motor_starting_kva", motor_starting_kva)
    pf = validate.in_range("power_factor", power_factor, 0.0, 1.0, low_inclusive=False)
    alt = validate.in_range("altitude_m", altitude_m, -500.0, 11000.0)
    temp = validate.in_range("ambient_temp_c", ambient_temp_c, -60.0, 60.0)
    if not isinstance(redundancy, str) or redundancy.strip().lower() not in _REDUNDANCY:
        raise ValueError(f"redundancy must be one of {sorted(_REDUNDANCY)}, got {redundancy!r}")
    scheme = redundancy.strip().lower()
    rating = None if unit_rating_kw is None else validate.positive("unit_rating_kw", unit_rating_kw)
    rating_kva = None if unit_rating_kva is None else validate.positive("unit_rating_kva", unit_rating_kva)
    if rating is not None and rating_kva is not None and rating_kva < rating:
        raise ValueError(
            f"unit_rating_kva ({rating_kva}) must be at least unit_rating_kw ({rating})"
        )
    xd = None if xd_subtransient_pu is None else validate.positive("xd_subtransient_pu", xd_subtransient_pu)

    warnings: list[str] = []
    factors: dict[str, float | None] = {"altitude": None, "temperature": None}
    pairs = (
        ("altitude", altitude_derate_pct_per_100m, derate_above_altitude_m, alt, 100.0, (-500.0, 11000.0)),
        ("temperature", temp_derate_pct_per_c, derate_above_temp_c, temp, 1.0, (-60.0, 60.0)),
    )
    for key, rate, above, site, per, (lo, hi) in pairs:
        if rate is None or above is None:
            if rate is not None or above is not None:
                raise ValueError(f"give both the {key} derating rate and its threshold")
            warnings.append(
                f"{key} derating not established: give the manufacturer's rate and threshold"
            )
            continue
        r = validate.non_negative(f"{key} derating rate", rate)
        a = validate.in_range(f"{key} derating threshold", above, lo, hi)
        # Loss in percent, compared with 100 % before the factor is formed:
        # a decimal loss of 100 % can leave a roundoff residual such as
        # 1 - 0.032 * 3125 / 100 = 1.1e-16, which is no capacity, not a factor.
        loss_pct = r * max(0.0, site - a) / per
        if loss_pct > 100.0 or math.isclose(loss_pct, 100.0, rel_tol=_LOSS_REL_TOL):
            raise ValueError(f"{key} derating leaves no capacity at this site")
        factors[key] = 1.0 - loss_pct / 100.0
    combined = None
    if factors["altitude"] is not None and factors["temperature"] is not None:
        combined = factors["altitude"] * factors["temperature"]

    rated_kw = None if combined is None else peak / combined
    rated_kva = None if rated_kw is None else rated_kw / pf
    running = total = None
    missing = [
        name
        for name, value in (("unit_rating_kw", rating), ("unit_rating_kva", rating_kva))
        if value is None
    ]
    if missing:
        warnings.append(
            "unit count and voltage dip not established: give " + " and ".join(missing)
            + " (the manufacturer's nameplate kVA; its rated power factor can differ"
            " from the load's)"
        )
    elif rated_kw is not None:
        running = max(_count(rated_kw, rating), _count(rated_kva, rating_kva))
        total = _REDUNDANCY[scheme](running)

    step_kva = motor + step / pf
    dip = None
    if xd is None:
        warnings.append("voltage dip not established: give xd_subtransient_pu from the unit data")
    elif running is not None and step_kva > 0:
        s = step_kva / (running * rating_kva)
        dip = 100.0 * xd * s / (1.0 + xd * s)
    elif running is not None:
        dip = 0.0
    warnings.append(
        "Voltage dip is the initial dip before excitation recovery, for a purely "
        "inductive step at the calculated kVA on unloaded running units at their "
        "nameplate kVA, without regulator action. Engine speed effects can deepen "
        "it: the maximum transient dip is not verified. Engine frequency dip is not "
        "checked here."
    )
    return {
        "peak_load_kw": peak,
        "required_site_kw": peak,
        "required_site_kva": peak / pf,
        "derating_factors": {**factors, "combined": combined},
        "required_rated_kw": rated_kw,
        "required_rated_kva": rated_kva,
        "units_running": running,
        "units_total": total,
        "redundancy": scheme,
        "step_kva": step_kva,
        "voltage_dip_pct": dip,
        "warnings": warnings,
        "review": [],
        "screening_notice": SCREENING_NOTICE,
        "edition_basis": "Caller-supplied manufacturer rates and assumed inductive step",
        "references": list(REFERENCES),
    }
