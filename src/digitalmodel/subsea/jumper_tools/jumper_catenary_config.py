# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Uniform, inextensible flexible catenary with a horizontal seabed tangent.

Source: Catenary Curve (2019), equations (1), (4), (9), (10), (14).
This is a scalar screening interface, consistent with catenary_riser's E1-E3
basis. It does not optimize a rigid jumper or calculate bending or soil reaction.
"""

import math
from dataclasses import dataclass

from digitalmodel.common.validate import non_negative, positive


@dataclass(frozen=True)
class CatenaryConfig:
    """Vertex/touchdown at (grounded_length, 0, 0), elevation upward.

    The first endpoint lies at the origin on a flat seabed. Grounded length
    equals its horizontal distance to touchdown; suspended_span excludes it.
    Angles are in radians. Lengths are metres and tensions are newtons.
    """

    parameter_m: float
    suspended_length_m: float
    suspended_span_m: float
    grounded_length_m: float
    rise_m: float
    horizontal_tension_n: float
    top_vertical_force_n: float
    top_tension_n: float
    hangoff_angle_from_horizontal_rad: float
    hangoff_angle_from_vertical_rad: float


def calculate_catenary_config(
    horizontal_tension_n: float,
    submerged_weight_n_m: float,
    rise_m: float,
    total_length_m: float,
) -> CatenaryConfig:
    """Return geometry for finite real scalars in SI units.

    Horizontal tension (N), downward weight (N/m) and total length (m) must
    be positive. Rise (m) must be nonnegative. Lengths equal within 1e-9
    relative tolerance use the entire line as the suspended arc. A shorter
    line outside that tolerance is infeasible. Any excess lies straight on
    a frictionless flat seabed. Endpoint span is an output.
    """
    try:
        horizontal_tension_n = positive("horizontal_tension_n", horizontal_tension_n)
        submerged_weight_n_m = positive("submerged_weight_n_m", submerged_weight_n_m)
        total_length_m = positive("total_length_m", total_length_m)
        rise_m = non_negative("rise_m", rise_m)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    a = positive("catenary parameter", horizontal_tension_n / submerged_weight_n_m)
    # Catenary Curve (2019), (9)-(10): s²=h*(h+2a). Factoring limits overflow.
    suspended = math.sqrt(rise_m) * math.hypot(
        math.sqrt(rise_m), math.sqrt(a) * math.sqrt(2)
    )
    non_negative("suspended length", suspended)
    # Both the computed arc and a decimal length can round at the tolerance edge.
    gap = abs(suspended - total_length_m) / max(suspended, total_length_m)
    if math.isclose(gap, 1e-9, rel_tol=1e-9, abs_tol=2 * math.ulp(1.0)) or gap < 1e-9:
        suspended = total_length_m
    elif suspended > total_length_m:
        raise ValueError("total length is shorter than the suspended catenary")
    # (10): x=a*asinh(s/a), retaining nearly flat spans without acosh(1+h/a).
    span = a * math.asinh(suspended / a)
    vertical = submerged_weight_n_m * suspended
    top = horizontal_tension_n + submerged_weight_n_m * rise_m
    for name, value in (
        ("span", span),
        ("vertical force", vertical),
        ("top tension", top),
    ):
        non_negative(name, value)
    # Equation (1): tangent from horizontal = atan2(V,H); complementary angle.
    return CatenaryConfig(
        a,
        suspended,
        span,
        total_length_m - suspended,
        rise_m,
        horizontal_tension_n,
        vertical,
        top,
        math.atan2(vertical, horizontal_tension_n),
        math.atan2(horizontal_tension_n, vertical),
    )
