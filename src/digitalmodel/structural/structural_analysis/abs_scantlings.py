"""ABS Steel Vessel Rules (2014) 3-2-9/5.1 and 5.3 bulkhead scantlings.

Workflow W5 step 2: the prescriptive plate thickness and stiffener section
modulus of a watertight (or collision) bulkhead, as required/actual checks.
Equations checked against the ABS 2014 edition (free on eagle.org); later
editions are not checked here.
"""

import math
from dataclasses import dataclass

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import positive

# 3-2-9/5.3 factor c by stiffener end attachment.
END_FACTOR = {
    "brackets_both_ends": 0.30,
    "bracket_one_end": 0.43,
    "clips": 0.56,
    "no_end_attachment": 0.60,
}


@dataclass(frozen=True)
class ScantlingCheck:
    item: str
    clause: str
    actual: float
    required: float
    unit: str
    passes: bool


def _end_factor(end_attachment: object) -> float:
    if not isinstance(end_attachment, str) or end_attachment not in END_FACTOR:
        raise ValueError(f"end_attachment must be one of {sorted(END_FACTOR)}, "
                         f"got {end_attachment!r}")
    return END_FACTOR[end_attachment]


def _collision_flag(collision: object) -> bool:
    if type(collision) is not bool:
        raise TypeError(f"collision must be True or False, got {collision!r}")
    return collision


def bulkhead_plate_thickness(
    spacing_mm: float, span_mm: float, head_m: float, *,
    yield_mpa: float, tensile_mpa: float, collision: bool = False,
) -> float:
    """3-2-9/5.1 required plating thickness (mm).

    t = s k sqrt(q h) / c + 1.5, not less than 6 or s/200 + 2.5; k from the
    aspect ratio alpha = longer/shorter edge, q = 235/Y with Y the lesser of
    yield and 0.72 x tensile, c = 254 collision / 290 other bulkhead.
    Domain: every number finite and > 0; collision a bool.
    """
    s = positive("spacing_mm", spacing_mm)
    span = positive("span_mm", span_mm)
    h = positive("head_m", head_m)
    y = min(positive("yield_mpa", yield_mpa), 0.72 * positive("tensile_mpa", tensile_mpa))
    c = 254.0 if _collision_flag(collision) else 290.0
    alpha = max(s, span) / min(s, span)
    k = 1.0 if alpha > 2 else (3.075 * math.sqrt(alpha) - 2.077) / (alpha + 0.272)
    t = s * k * math.sqrt(235.0 / y * h) / c + 1.5
    return max(t, 6.0, s / 200 + 2.5)


def bulkhead_stiffener_modulus(
    spacing_m: float, span_m: float, distance_m: float, *,
    end_attachment: str, collision: bool = False,
) -> float:
    """3-2-9/5.3 required stiffener section modulus with its plating (cm3).

    SM = 7.8 c h s l^2; h is the distance from mid-span to the damaged
    waterline, taken as 0.8 x distance + 1.22 when the distance is under
    6.10 m; collision bulkhead stiffeners need 25 % more.
    Domain: every number finite and > 0; end_attachment a key of END_FACTOR.
    """
    s = positive("spacing_m", spacing_m)
    span = positive("span_m", span_m)
    d = positive("distance_m", distance_m)
    c = _end_factor(end_attachment)
    factor = 1.25 if _collision_flag(collision) else 1.0
    h = d if d >= 6.10 else 0.8 * d + 1.22
    return factor * 7.8 * c * h * s * span**2


def abs_bulkhead_scantlings(
    *, actual_thickness_mm: float, actual_modulus_cm3: float,
    spacing_mm: float, span_mm: float, plate_head_m: float,
    stiffener_distance_m: float, yield_mpa: float, tensile_mpa: float,
    end_attachment: str, collision: bool = False,
) -> tuple[ScantlingCheck, ScantlingCheck]:
    """Plate thickness and stiffener modulus checks for one bulkhead panel.

    Domain: as the two required-value functions; actual values finite and > 0.
    """
    t_act = positive("actual_thickness_mm", actual_thickness_mm)
    z_act = positive("actual_modulus_cm3", actual_modulus_cm3)
    t_req = bulkhead_plate_thickness(
        spacing_mm, span_mm, plate_head_m, yield_mpa=yield_mpa,
        tensile_mpa=tensile_mpa, collision=collision)
    z_req = bulkhead_stiffener_modulus(
        spacing_mm / 1000, span_mm / 1000,  # validated by the plate check above
        stiffener_distance_m, end_attachment=end_attachment, collision=collision)
    return (
        ScantlingCheck("plate thickness", "3-2-9/5.1", t_act, t_req, "mm",
                       within_limit(t_req, t_act)),
        ScantlingCheck("stiffener section modulus", "3-2-9/5.3", z_act, z_req, "cm3",
                       within_limit(z_req, z_act)),
    )
