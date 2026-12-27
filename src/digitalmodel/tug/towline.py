# ABOUTME: Towline load, required class minimum breaking load, and snap-back recoil energy
# ABOUTME: Excess assisted-vessel speed multiplies towline load 2-5x; parted lines recoil dangerously
"""Towline load and line-safety analysis (issue #1197).

The towline load is driven by the tug's bollard pull amplified by dynamic
effects — chiefly the assisted vessel's through-water speed, which can multiply
the static load several-fold (MAIB *Biter*: 4.6 kn vs the 2-3 kn norm raised
loads 2-5x). The required minimum breaking load (MBL) follows a named class
rule, edition and clause (``TOWLINE_RULES``). A parted line stores and releases
elastic energy in a snap-back arc — the dominant tug-crew injury path.

References:
    - DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3], July 2020, amended October 2020
    - DNV Rules for Classification of Ships Pt.5 Ch.7 Sec.2 D104, January 2010
    - ABS Steel Vessels Under 90 m, 2014, 5-11-1/9.3 and its towline clause 5.1
    - MAIB *Biter* (2023) on speed-driven towline load amplification
    - Maritime Mutual / Polestar snap-back loss-prevention guidance
"""

import math
from collections.abc import Callable
from dataclasses import dataclass

from digitalmodel.tug.constants import GRAVITY_M_S2
from digitalmodel.common.limits import within_limit
from digitalmodel.tug._inputs import _number


def _dnv_2020_factor(bollard_pull_t: float) -> float:
    """Utility factor K of DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3]."""
    design_force_kn = bollard_pull_t * GRAVITY_M_S2
    if design_force_kn <= 200.0:
        return 2.5
    if design_force_kn < 1000.0:
        return 2.625 - design_force_kn / 1600.0
    return 2.0


def _dnv_2010_factor(bollard_pull_t: float) -> float:
    """Table D1 of the DNV 2010 ship rules, Pt.5 Ch.7 Sec.2 D104."""
    if bollard_pull_t < 40.0:
        return 3.0
    if bollard_pull_t <= 90.0:
        return 3.64 - 0.8 * bollard_pull_t / 50.0
    return 2.2


def _abs_2014_factor(bollard_pull_t: float) -> float:
    """Reference Load 2BP of 5-11-1/9.3, without the discretionary reduction."""
    return 2.0


# Rule key -> (factor on bollard pull, rule reference). Every entry names its
# rule, edition and clause. Do not add a society without all three.
TOWLINE_RULES: dict[str, tuple[Callable[[float], float], str]] = {
    "DNV": (
        _dnv_2020_factor,
        "DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3], July 2020, amended October 2020",
    ),
    "DNV-2010": (
        _dnv_2010_factor,
        "DNV Rules for Classification of Ships Pt.5 Ch.7 Sec.2 D104 Table D1, "
        "January 2010",
    ),
    "ABS": (
        _abs_2014_factor,
        "ABS Rules for Steel Vessels Under 90 m, 2014, 5-11-1/9.3 (RL = 2BP)",
    ),
}


@dataclass
class TowlineLoadResult:
    """Towline load and required minimum breaking load."""

    static_load_t: float  # static load (= bollard pull), tonnes-force
    dynamic_factor: float  # amplification from speed/sea state
    design_load_t: float  # static * dynamic
    society: str
    safety_factor: float
    required_mbl_t: float  # design load * safety factor
    selected_mbl_t: float | None
    adequate: bool | None  # selected_mbl >= required_mbl
    rule: str  # rule, edition and clause behind safety_factor


def speed_amplification_factor(
    assist_speed_kn: float,
    reference_speed_kn: float = 2.5,
    exponent: float = 2.0,
    cap: float = 5.0,
) -> float:
    """Dynamic load amplification from assisted-vessel through-water speed.

    Towline load scales roughly with the square of speed; normalised to a
    recommended reference assist speed and capped to a realistic maximum.

        factor = min(cap, max(1, (V / V_ref)^exponent))

    With V_ref = 2.5 kn (mid of the 2-3 kn norm), an assist at 4.6 kn gives
    (4.6/2.5)^2 = 3.4x — within the reported 2-5x band.

    Args:
        assist_speed_kn: actual assisted-vessel through-water speed, knots.
        reference_speed_kn: recommended assist speed, knots.
        exponent: load-vs-speed exponent (≈2 for hydrodynamic load).
        cap: maximum credible amplification.

    Returns:
        Dynamic amplification factor (>= 1.0).
    """
    # #5364: refuse NaN and values with no physical meaning.
    v = float(assist_speed_kn)
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"assist_speed_kn must be finite and >= 0, got {assist_speed_kn!r}")
    v = float(reference_speed_kn)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"reference_speed_kn must be finite and > 0, got {reference_speed_kn!r}")
    v = float(exponent)
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"exponent must be finite and >= 0, got {exponent!r}")
    cap = _number("cap", cap)
    if not (math.isfinite(cap) and cap >= 1):
        raise ValueError(f"cap must be finite and >= 1, got {cap!r}")
    if assist_speed_kn < 0 or reference_speed_kn <= 0:
        raise ValueError("invalid speeds")
    raw = (assist_speed_kn / reference_speed_kn) ** exponent
    return min(cap, max(1.0, raw))


def towline_load(
    bollard_pull_t: float,
    society: str = "DNV",
    dynamic_factor: float = 1.0,
    selected_mbl_t: float | None = None,
) -> TowlineLoadResult:
    """Required towline minimum breaking load for a given bollard pull.

    design_load = bollard_pull * dynamic_factor
    required_MBL = design_load * class_factor(bollard_pull)

    The class factor falls as bollard pull rises, so it is read at the bollard
    pull and not at the amplified load. The dynamic factor is an addition of
    this module; none of the three rules contains it.

    Args:
        bollard_pull_t: static towline load, taken as the tug bollard pull,
            tonnes-force.
        society: key in TOWLINE_RULES:
            'DNV' - DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3], July 2020. K is
            2.5 up to 200 kN, 2.625 - Tb/1600 to 1000 kN, then 2.0.
            'DNV-2010' - Table D1 of the January 2010 ship rules, for a tug
            classed to them. 3.0 below 40 t, 3.64 - 0.8 BP/50 to 90 t, then 2.2.
            'ABS' - Under 90 m rules, 2014, RL = 2BP. The reduction above
            51 tf is at the discretion of ABS and is not applied.
            'LR' raises ValueError: no rule, edition and clause is on file.
        dynamic_factor: amplification from speed/sea state (see
            speed_amplification_factor).
        selected_mbl_t: candidate line MBL to check, tonnes-force (optional).

    Returns:
        TowlineLoadResult with required MBL, the rule used and adequacy of any
        selected line.

    Raises:
        ValueError: nonfinite or out-of-range input, or a society without a
            cited rule.
    """
    bollard_pull_t = _number("bollard_pull_t", bollard_pull_t)
    dynamic_factor = _number("dynamic_factor", dynamic_factor)
    if selected_mbl_t is not None:
        selected_mbl_t = _number("selected_mbl_t", selected_mbl_t)
    if not math.isfinite(bollard_pull_t) or bollard_pull_t <= 0:
        raise ValueError("bollard_pull_t must be positive and finite")
    if not math.isfinite(dynamic_factor) or dynamic_factor < 1.0:
        raise ValueError("dynamic_factor must be finite and >= 1.0")
    if selected_mbl_t is not None and (
        not math.isfinite(selected_mbl_t) or selected_mbl_t <= 0
    ):
        raise ValueError("selected_mbl_t must be positive and finite")

    key = society.upper()
    if key not in TOWLINE_RULES:
        raise ValueError(
            f"no cited towline rule for society {society!r}; "
            f"use one of {list(TOWLINE_RULES)}"
        )
    factor, rule = TOWLINE_RULES[key]
    sf = factor(bollard_pull_t)

    design_load = bollard_pull_t * dynamic_factor
    required_mbl = design_load * sf
    adequate = None if selected_mbl_t is None else within_limit(required_mbl, selected_mbl_t)

    return TowlineLoadResult(
        static_load_t=bollard_pull_t,
        dynamic_factor=dynamic_factor,
        design_load_t=design_load,
        society=key,
        safety_factor=sf,
        required_mbl_t=required_mbl,
        selected_mbl_t=selected_mbl_t,
        adequate=adequate,
        rule=rule,
    )


def snapback_recoil_energy(
    line_load_t: float,
    line_length_m: float,
    line_mbl_t: float,
    elongation_at_break: float = 0.20,
) -> float:
    """Elastic energy stored in a loaded towline (snap-back energy proxy), kJ.

    Models the line as a linear spring to break: stiffness k = (MBL*g)/(L0*eps),
    stored energy = 0.5 * F^2 / k, with F the load at parting. Higher values
    mean a more dangerous recoil; synthetic lines (large elongation) store more.

    Args:
        line_load_t: load in the line at the moment of parting, tonnes-force.
        line_length_m: stretched line length, m.
        line_mbl_t: line minimum breaking load, tonnes-force.
        elongation_at_break: fractional elongation at break (≈0.20 for many
            synthetics, lower for HMPE).

    Returns:
        Stored elastic energy released on parting, kJ.

    Raises:
        ValueError: if line_load_t is non-finite or negative (a rope carries
            tension only; U = P^2 / 2k holds for P >= 0), or if a line
            property is not finite and positive.
    """
    if not (math.isfinite(line_load_t) and line_load_t >= 0):
        raise ValueError(
            f"line_load_t must be finite and >= 0 (tension), got {line_load_t!r}"
        )
    for name, value in (
        ("line_length_m", line_length_m),
        ("line_mbl_t", line_mbl_t),
        ("elongation_at_break", elongation_at_break),
    ):
        # `value <= 0` is False for NaN, so test finiteness explicitly (#6028).
        if not (math.isfinite(value) and value > 0):
            raise ValueError(f"{name} must be finite and positive, got {value!r}")

    f = line_load_t * 1000.0 * GRAVITY_M_S2  # N
    mbl_n = line_mbl_t * 1000.0 * GRAVITY_M_S2  # N
    # L = L0 (1 + strain), with strain proportional to the applied load.
    original_length_m = line_length_m / (1 + elongation_at_break * (f / mbl_n))
    stiffness = mbl_n / (original_length_m * elongation_at_break)  # N/m
    energy_j = 0.5 * f**2 / stiffness
    return energy_j / 1000.0


@dataclass
class PadeyeForce:
    """Force on one padeye in tonnes-force, positive forward, starboard and up."""

    forward_t: float
    transverse_t: float
    vertical_t: float
    tension_t: float


def bridle_forces(
    tow_force_t: float,
    padeye_spacing_m: float,
    reach_m: float,
    rise_m: float = 0.0,
) -> tuple[PadeyeForce, PadeyeForce]:
    """Return port and starboard padeye forces for a symmetric two-leg bridle.

    tow_force_t is the longitudinal pull in tonnes-force. The junction is
    reach_m forward of the midpoint between level padeyes and rise_m above
    them (negative below). Each straight, weightless leg carries half the
    forward load. Its force vector is parallel to the leg. The towline must
    also balance the sum of the vertical components at the junction.

    Baker and Haynes (2020), Engineering Statics, §3.5, 3D Particle Equilibrium.
    """
    if not all(
        math.isfinite(v) for v in (tow_force_t, padeye_spacing_m, reach_m, rise_m)
    ):
        raise ValueError("bridle load and dimensions must be finite")
    if tow_force_t < 0 or padeye_spacing_m <= 0 or reach_m <= 0:
        raise ValueError("pull must be nonnegative and spacing and reach positive")

    forward = tow_force_t / 2
    transverse = forward * (padeye_spacing_m / 2) / reach_m
    vertical = forward * rise_m / reach_m
    tension = math.hypot(forward, transverse, vertical)
    return (
        PadeyeForce(forward, transverse, vertical, tension),
        PadeyeForce(forward, -transverse, vertical, tension),
    )
