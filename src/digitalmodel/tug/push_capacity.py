"""Sustained push at one alongside station from matched operating points (#7718).

Puertos del Estado ROM 3.1-99 (Spanish edition), §5.7.3 a), p. 163, supplies
the holding load factor used in rom31_beam_coefficients (reading assumed).
Section 5.4.4 and Figure 5.05 concern bollard pull and ahead thrust. Neither
establishes the normal contact force delivered to the ship in waves.

The three ratios below are definitions. Each compares sustained forces for
the same tug, heading, contact geometry and duty. They require observations
or explicit assumptions at the selected speed and sea state. No interpolation
or transfer between tug designs is implied.
"""

from __future__ import annotations

import math
from typing import Literal

from digitalmodel.common.validate import non_negative, positive
from digitalmodel.tug._inputs import _checked
from digitalmodel.tug.push_alongside import _count
from digitalmodel.tug.rom31_beam_coefficients import HOLDING_LOAD_FACTOR, REFERENCE


def _ratio(numerator: float, denominator: float) -> float:
    fraction = numerator / denominator
    if not math.isfinite(fraction) or (numerator > 0 and fraction == 0):
        raise ValueError("push fraction outside representable range")
    return fraction


def push_capacity_at_condition(
    *,
    propulsion: Literal["asd", "conventional"],
    bollard_pull_tf: float,
    static_push_tf: float,
    speed_m_s: float,
    calm_push_at_speed_tf: float,
    significant_wave_height_m: float,
    wave_push_at_speed_tf: float,
    unfactored_station_push_tf: float,
    tugs_available: int,
) -> dict:
    """Check identical tugs at one position against its unfactored beam load.

    Use the forward or aft push_required_tf from tug_push_alongside. Apply
    the holding factor here once. Supply per-tug normal push in tf at rest
    in calm water, at speed through water in calm water, and at that speed
    in the specified waves. Only reductions are covered. A positive final
    fraction can feed tug_push_alongside for unfactored sizing. Zero means
    loss of push. A non-negative margin leaves suitability not established.
    """
    if not isinstance(propulsion, str) or propulsion not in ("asd", "conventional"):
        raise ValueError("propulsion must be asd or conventional")
    bp = _checked(positive, "bollard_pull_tf", bollard_pull_tf)
    static = _checked(positive, "static_push_tf", static_push_tf)
    speed = _checked(non_negative, "speed_m_s", speed_m_s)
    calm = _checked(non_negative, "calm_push_at_speed_tf", calm_push_at_speed_tf)
    hs = _checked(non_negative, "significant_wave_height_m", significant_wave_height_m)
    waves = _checked(non_negative, "wave_push_at_speed_tf", wave_push_at_speed_tf)
    load = _checked(non_negative, "unfactored_station_push_tf", unfactored_station_push_tf)
    count = _count("tugs_available", tugs_available)
    if count is None:
        raise ValueError("tugs_available is required")
    if static > bp:
        raise ValueError("static_push_tf exceeds bollard_pull_tf")
    if calm > static or (speed == 0 and calm != static):
        raise ValueError("calm_push_at_speed_tf exceeds static_push_tf or differs at zero speed_m_s")
    if waves > calm or (hs == 0 and waves != calm):
        raise ValueError("wave_push_at_speed_tf exceeds calm push or differs at zero significant_wave_height_m")

    required = HOLDING_LOAD_FACTOR * load
    try:
        rated = count * bp
        available = count * waves
    except OverflowError as exc:
        raise ValueError("tugs_available is too large") from exc
    if not math.isfinite(rated) or not math.isfinite(required):
        raise ValueError("station bollard pull or factored push demand overflows")

    gaps = [
        f"Published {propulsion} push fractions at speed and in waves are not established. "
        "ROM 3.1-99 Figure 5.05 gives ahead thrust only.",
        "Wave loads on the ship, contact limits and continuity of contact are not evaluated.",
    ]
    if calm == 0:
        gaps.append("Wave retention is undefined after complete loss of calm-water push.")
    if not count:
        gaps.append("No tugs at this position. A minimum fraction per tug is undefined.")

    return {
        "propulsion": propulsion,
        "speed_m_s": speed,
        "significant_wave_height_m": hs,
        "static_push_fraction": _ratio(static, bp),
        "speed_retention": _ratio(calm, static),
        "wave_retention": _ratio(waves, calm) if calm else None,
        "push_fraction_of_bollard_pull": _ratio(waves, bp),
        "holding_load_factor": HOLDING_LOAD_FACTOR,
        "required_tf": required,
        "minimum_push_fraction": _ratio(required, rated) if count else None,
        "available_tf": available,
        "margin_tf": available - required,
        "status": "fail" if available < required else "not established",
        "references": [f"{REFERENCE} §5.7.3 a), p. 163 (holding factor, assumed)"],
        "assumptions": [
            "Caller push readings assumed for identical tugs at the same heading and duty. "
            "Static fraction = static push / BP, speed retention = calm push / static push, "
            "wave retention = push in waves / calm push at the same speed.",
            "Screening result. Verify with a qualified engineer before use.",
        ],
        "gaps": gaps,
    }
