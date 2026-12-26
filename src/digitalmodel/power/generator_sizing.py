"""Genset sizing screen: site derating, unit count and step voltage dip (issue #8065).

Engine of the planned Deckhand tool ``generator_sizing_screen``. Screening only.

- Site derating: ISO 8528-1 rates a genset at the ISO 3046-1 standard reference
  conditions and leaves site derating to the manufacturer. No published derating
  factors are held here, so the caller gives the manufacturer's linear rates
  (percent per 100 m above an altitude, percent per degree C above a
  temperature). Without them the rated kW and the unit count are not established.
- Unit count: ``N = ceil(required rated kW / unit rating)`` running units, then
  redundancy ``n`` (+0), ``n+1``, ``n+2`` or ``2n``.
- Voltage dip on the step: the generator behind its subtransient reactance
  ``Xd''`` feeds a constant-impedance block load, as in the impedance method of
  motor-starting studies (IEEE 3002.7). On the base of the ``N`` running units,
  ``dip = Xd'' S / (1 + Xd'' S)`` with ``S`` the step kVA per unit of the
  running units' nameplate kVA (``unit_rating_kw / power_factor`` each).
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
    "ISO 8528-1: genset ratings at the ISO 3046-1 standard reference conditions; "
    "site derating from the manufacturer (factors not held here; edition not checked)",
    "IEEE 3002.7: motor-starting studies, impedance method (edition not checked)",
]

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
    altitude_derate_pct_per_100m: float | None = None,
    derate_above_altitude_m: float | None = None,
    temp_derate_pct_per_c: float | None = None,
    derate_above_temp_c: float | None = None,
    xd_subtransient_pu: float | None = None,
) -> dict[str, Any]:
    """Required genset kW and kVA, unit count and voltage dip on the largest step.

    Inputs: ``load_profile_kw`` finite, non-negative values with a positive peak
    [kW]; ``step_load_kw`` and ``motor_starting_kva`` non-negative [kW, kVA];
    ``power_factor`` in (0, 1]; ``altitude_m`` in [-500, 11000] m;
    ``ambient_temp_c`` in [-60, 60] C; ``redundancy`` one of ``n``, ``n+1``,
    ``n+2``, ``2n``. Keyword inputs from the manufacturer's data:
    ``unit_rating_kw`` positive; the two derating rates non-negative, each with
    its threshold (altitude in [-500, 11000] m, temperature in [-60, 60] C);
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
        f = 1.0 - r / 100.0 * max(0.0, site - a) / per
        if f <= 0:
            raise ValueError(f"{key} derating leaves no capacity at this site")
        factors[key] = f
    combined = None
    if factors["altitude"] is not None and factors["temperature"] is not None:
        combined = factors["altitude"] * factors["temperature"]

    rated_kw = None if combined is None else peak / combined
    running = total = None
    if rated_kw is not None and rating is not None:
        running = _count(rated_kw, rating)
        total = _REDUNDANCY[scheme](running)
    elif rating is None:
        warnings.append("unit count not established: give unit_rating_kw")

    step_kva = motor + step / pf
    dip = None
    if xd is None:
        warnings.append("voltage dip not established: give xd_subtransient_pu from the unit data")
    elif running is not None and step_kva > 0:
        s = step_kva / (running * rating / pf)
        dip = 100.0 * xd * s / (1.0 + xd * s)
    elif running is not None:
        dip = 0.0
    warnings.append(
        "voltage dip with the N running units and no regulator action; transient "
        "frequency dip of the engine is not checked here"
    )
    return {
        "peak_load_kw": peak,
        "required_site_kw": peak,
        "required_site_kva": peak / pf,
        "derating_factors": {**factors, "combined": combined},
        "required_rated_kw": rated_kw,
        "required_rated_kva": None if rated_kw is None else rated_kw / pf,
        "units_running": running,
        "units_total": total,
        "redundancy": scheme,
        "step_kva": step_kva,
        "voltage_dip_pct": dip,
        "warnings": warnings,
        "review": [],
        "screening_notice": SCREENING_NOTICE,
        "edition_basis": "ISO 8528-1 and IEEE 3002.7 cited by title; derating factors user supplied",
        "references": list(REFERENCES),
    }
