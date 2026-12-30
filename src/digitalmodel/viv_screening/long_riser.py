"""Long-riser path of the VIV screen (#4868, PRO-129).

The short-span screen needs one unit modal stress for every mode (T1), escalates when any
mode reaches A/D 0.8 (T2) and when three or more modes lock in (T3). A tensioned riser
hundreds of diameters long has hundreds of closely spaced modes, so all three rules fire on
every deepwater riser and the screen carries no information. This path replaces those three
rules for risers longer than 100 diameters, by the desk decisions recorded on #4868:

1. A mode counts when its power-in length, the length over which the local current puts the
   mode inside the cross-flow response range of the amplitude model (reduced velocity 4 to 8),
   exceeds ``power_in_fraction`` of the riser length.
   The fraction is an assumed input, stated in the result, with a sensitivity at other
   fractions.
2. The unit modal stress of mode n comes from the pinned-beam mode shape,
   ``E (OD/2) D (n pi / L)^2`` at A/D = 1, where OD is the pipe outer diameter (the fibre
   distance) and D the hydrodynamic diameter (the amplitude reference).
3. The damage of the dominant counted mode is returned with the multi-mode caveat. The verdict
   is at most ``escalate`` when that damage uses more than 10 % of the allowable.

Assumptions stated here and in the result: the dominant mode is the counted mode with the
largest power-in, the integral of U^3 over its power-in region (Vandiver's power-in measure);
the current profile is linear between the given depths and constant beyond the first and last
depth; depth is measured along the riser from its top (0) to its length.
"""

import math

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.orcaflex.viv_screening import CF_RESPONSE_VR_RANGE

MIN_LENGTH_OVER_DIAMETER = 100.0
DAMAGE_SHARE_LIMIT = 0.10  # of the allowable, above which the verdict is at most escalate
PROFILE_SAMPLES = 4001
# The power-in region of a mode is where the local reduced velocity is inside the range over
# which the screen's cross-flow amplitude model gives a response (4 to 8). The wider lock-in
# band (3 to 16, DNV-RP-C205 2010 Sec. 9.1.7) would make the dominant mode, by power-in, one
# whose response the amplitude model sets to zero (T7) on most risers.
POWER_IN_BAND = CF_RESPONSE_VR_RANGE
CAVEAT = (
    "Damage of the dominant mode only. A long riser responds in several modes that share "
    "its length and time; that multi-mode response, and the damage it adds or removes, is "
    "not modelled here (SHEAR7/VIVANA-class analysis)."
)
METHOD = (
    "Long-riser path (#4868): modes counted by power-in length fraction (local reduced "
    "velocity 4 to 8); pinned-beam unit modal stress E (OD/2) D (n pi / L)^2; damage of the dominant "
    "mode by power-in (integral of U^3)."
)


def _fraction(block: dict, name: str) -> float:
    value = block.get(name)
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"viv_screening long_riser.{name} must be a finite number")
    if not 0 < value < 1:
        raise ValueError(f"viv_screening long_riser.{name} must be between 0 and 1")
    return float(value)


def parse(settings: dict, beam, viv) -> dict | None:
    """The long_riser block, checked, or None when the case does not declare it."""
    block = settings.get("long_riser")
    if block is None:
        return None
    if not isinstance(block, dict):
        raise ValueError("viv_screening long_riser must be a mapping")
    allowed = {"power_in_fraction", "sensitivity_fractions"}
    if unknown := sorted(map(str, set(block) - allowed)):
        raise ValueError(f"viv_screening long_riser has unknown keys: {unknown}")
    if "power_in_fraction" not in block:
        raise ValueError(
            "viv_screening long_riser.power_in_fraction is required (an assumed input; "
            "#4868 uses 0.10)"
        )
    fraction = _fraction(block, "power_in_fraction")
    sensitivity = block.get("sensitivity_fractions", [])
    if not isinstance(sensitivity, list):
        raise ValueError("viv_screening long_riser.sensitivity_fractions must be a list")
    sensitivity = [_fraction({"value": v}, "value") for v in sensitivity]
    if settings.get("unit_modal_stress_MPa") is not None:
        raise ValueError(
            "viv_screening long_riser computes the unit modal stress of each mode; "
            "omit unit_modal_stress_MPa"
        )
    if str(getattr(beam.boundary, "value", beam.boundary)) != "pinned_pinned":
        raise ValueError("viv_screening long_riser needs boundary pinned_pinned (pinned-beam mode shapes)")
    ratio = beam.length / viv.outer_diameter
    if not ratio > MIN_LENGTH_OVER_DIAMETER:
        raise ValueError(
            f"viv_screening long_riser applies to risers longer than {MIN_LENGTH_OVER_DIAMETER:g} "
            f"diameters; this one is {ratio:.4g} hydrodynamic diameters long"
        )
    return {"power_in_fraction": fraction, "sensitivity_fractions": sensitivity,
            "length_over_diameter": ratio}


def current_profile(environment: dict) -> list[tuple[float, float]]:
    """(depth m, speed m/s) points sorted by depth; a scalar speed is a uniform profile."""
    current = environment["current"]
    if "speed_m_s" in current:
        speed = float(current["speed_m_s"])
        return [(0.0, speed)]
    points = sorted((float(p["depth_m"]), float(p["speed_m_s"])) for p in current["profile"])
    depths = [d for d, _ in points]
    if len(set(depths)) != len(depths):
        raise ValueError("viv_screening long_riser needs distinct current profile depths")
    return points


def unit_modal_stress_mpa(mode: int, beam, hydrodynamic_diameter: float) -> float:
    """Pinned-beam stress at A/D = 1: E (OD/2) D (n pi / L)^2, in MPa."""
    curvature = (mode * math.pi / beam.length) ** 2
    return beam.youngs_modulus * (beam.outer_diameter / 2) * hydrodynamic_diameter * curvature / 1e6


def _speeds(profile: list[tuple[float, float]], length: float) -> tuple[np.ndarray, np.ndarray]:
    """Clip the piecewise linear profile to the riser, retaining every interior knot."""
    depths, speeds = zip(*profile)
    z = np.array([0.0, *(d for d in depths if 0 < d < length), length])
    return z, np.interp(z, depths, speeds)


def power_in(frequency: float, diameter: float, z: np.ndarray, u: np.ndarray) -> tuple[float, float]:
    """(length fraction, integral of U^3 dz) where the local reduced velocity is in the band."""
    scale = validate.positive("frequency", frequency) * diameter
    if len(u) != len(z):
        raise ValueError("power_in requires one speed (u) per depth (z)")
    low, high = (vr * scale for vr in POWER_IN_BAND)
    length = energy = 0.0
    for dz, start, end in zip(np.diff(z), u[:-1], u[1:]):
        slow, fast = sorted((start, end))
        a, b = max(slow, low), min(fast, high)
        if a > b:
            continue
        span = dz if fast == slow else dz * (b - a) / (fast - slow)
        length += span
        # Mean cube of a linear ramp, including the uniform limit a = b.
        energy += span * (a + b) * (a * a + b * b) / 4
    return float(length / (z[-1] - z[0])), float(energy)


def assess(rows: list[dict], settings: dict, beam, viv, block: dict, damage_of) -> dict:
    """Counted modes, dominant mode and its damage for the stated fraction and each sensitivity.

    ``damage_of(stress_range_MPa, row)`` returns the annual damage of one mode.
    """
    z, u = _speeds(current_profile(settings["environment"]), beam.length)
    measures = {}
    for row in rows:
        fraction, energy = power_in(row["f_n_Hz"], viv.outer_diameter, z, u)
        row["power_in_fraction"] = fraction
        row["power_in_U3"] = energy
        measures[row["mode"]] = (fraction, energy)
    required = settings["design_life_years"] * settings["dff"]

    def evaluate(cutoff: float) -> dict:
        counted = [row for row in rows if row["cf_lock_in"] and measures[row["mode"]][0] > cutoff]
        if not counted:
            return {"power_in_fraction": cutoff, "counted_modes": [], "dominant_mode": None,
                    "unit_modal_stress_MPa": None, "A_over_D": None, "stress_range_MPa": None,
                    "damage_rate_per_year": 0.0, "damage_share_of_allowable": 0.0,
                    "life_years": math.inf, "verdict": "pass"}
        dominant = max(counted, key=lambda row: (measures[row["mode"]][1], -row["mode"]))
        stress = unit_modal_stress_mpa(dominant["mode"], beam, viv.outer_diameter)
        if not dominant["A_over_D"] > 0:
            # Locked in with zero modelled A/D: the response is indeterminate (T7), not zero.
            return {"power_in_fraction": cutoff, "counted_modes": [row["mode"] for row in counted],
                    "dominant_mode": dominant["mode"], "unit_modal_stress_MPa": stress,
                    "A_over_D": dominant["A_over_D"], "stress_range_MPa": None,
                    "damage_rate_per_year": None, "damage_share_of_allowable": None,
                    "life_years": None, "verdict": "indeterminate"}
        stress_range = 2 * stress * dominant["A_over_D"]
        rate = damage_of(stress_range, dominant)
        share = rate * required
        life = 1 / rate if rate > 0 else math.inf
        if not within_limit(required, life):
            verdict = "fail"
        elif not within_limit(share, DAMAGE_SHARE_LIMIT):
            verdict = "escalate"
        else:
            verdict = "pass"
        return {"power_in_fraction": cutoff, "counted_modes": [row["mode"] for row in counted],
                "dominant_mode": dominant["mode"], "unit_modal_stress_MPa": stress,
                "A_over_D": dominant["A_over_D"], "stress_range_MPa": stress_range,
                "damage_rate_per_year": rate, "damage_share_of_allowable": share,
                "life_years": life, "verdict": verdict}

    main = evaluate(block["power_in_fraction"])
    return {
        **main,
        "method": METHOD,
        "assumed_inputs": {"power_in_fraction": block["power_in_fraction"]},
        "length_over_diameter": block["length_over_diameter"],
        "damage_share_limit": DAMAGE_SHARE_LIMIT,
        "caveat": CAVEAT,
        "sensitivity": [evaluate(f) for f in block["sensitivity_fractions"]],
        "dominant_row": next((row for row in rows if row["mode"] == main["dominant_mode"]), None),
    }
