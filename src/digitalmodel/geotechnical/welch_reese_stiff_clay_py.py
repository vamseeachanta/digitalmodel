# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Stiff clay above the water table, static p-y (Welch and Reese, 1972).

Equations read from the page images of FHWA-SA-91-048, COM624P Laterally
Loaded Pile Analysis Program for the Microcomputer, Version 2.0 (Federal
Highway Administration, August 1993; public domain), "Response of Stiff Clay
above the Water Table", pp. 336-338, which cites Welch and Reese (1972).
Welch and Reese (1972) itself was not read; its equation numbers are not
established.

Static procedure (b = pile diameter, x = depth, c = undrained strength):

- Eq. 3.8: p_u = [3 + gamma x / c + J x / b] c b, with c the average strength
  from the ground surface to x and J = 0.5 (p. 336, step 2); written here as
  3 c_a b + sigma_v b + J c_a x, sigma_v the integrated vertical stress
- Eq. 3.9: p_u = 9 c b, c at depth x (p. 326 definition); p_u is the smaller
- Eq. 3.10: y50 = 2.5 eps50 b
- Eq. 3.27: p / p_u = 0.5 (y / y50)**0.25
- Step 5: beyond y = 16 y50, p = p_u

The manual states that the unit weight "should reflect the position of the
water table" (p. 336), so above the water table it is the total unit weight.
The cyclic procedure (Eqs. 3.28-3.29: C = 9.6 (p/p_u)**4 and
y_c = y_s + y50 C log N) is not built here: the manual does not print the
base of the logarithm. Units: kPa, kN/m3, m, kN/m.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Sequence

from digitalmodel.geotechnical.py_curves import Curve, _number

# Coefficients printed in FHWA-SA-91-048.
WEDGE_BASE_FACTOR = 3.0      # Eq. 3.8
J_FACTOR = 0.5               # Eq. 3.8, p. 336 step 2
FLOW_FACTOR = 9.0            # Eq. 3.9
Y50_FACTOR = 2.5             # Eq. 3.10
HALF = 0.5                   # Eq. 3.27
EXPONENT = 0.25              # Eq. 3.27
PLATEAU_RATIO = 16.0         # p. 338 step 5


@dataclass(frozen=True)
class WelchReeseStiffClay:
    """Soil inputs at one depth; none has a default."""

    su_kpa: float
    unit_weight_kn_m3: float
    eps50: float


@dataclass(frozen=True)
class WelchReeseStiffClayPY:
    curve: Curve
    ultimate_kn_m: float
    y50_m: float


def welch_reese_1972_stiff_clay_static_py(
    soil: WelchReeseStiffClay,
    *,
    depth_m: float,
    diameter_m: float,
    displacements_m: Sequence[float],
    average_su_kpa: float | None = None,
    vertical_stress_kpa: float | None = None,
) -> WelchReeseStiffClayPY:
    """Static p-y backbone in kN/m, sampled at the caller's displacements.

    For layered soils pass the average strength over 0..x and the integrated
    vertical stress (gamma x); otherwise the layer values are taken as uniform
    from the ground surface.
    """
    x = _number(depth_m, "depth_m")
    b = _number(diameter_m, "diameter_m", positive=True)
    su = _number(soil.su_kpa, "su_kpa", positive=True)
    gamma = _number(soil.unit_weight_kn_m3, "unit_weight_kn_m3")
    eps50 = _number(soil.eps50, "eps50", positive=True)
    ca = _number(su if average_su_kpa is None else average_su_kpa, "average_su_kpa",
                 positive=True)
    stress = _number(gamma * x if vertical_stress_kpa is None else vertical_stress_kpa,
                     "vertical_stress_kpa")
    if x == 0 and stress != 0:
        raise ValueError("vertical stress at the ground surface must be zero")
    wedge = WEDGE_BASE_FACTOR * ca * b + stress * b + J_FACTOR * ca * x  # Eq. 3.8
    flow = FLOW_FACTOR * su * b                                        # Eq. 3.9
    pu = min(wedge, flow)
    y50 = Y50_FACTOR * eps50 * b                                       # Eq. 3.10
    values = []
    for displacement in displacements_m:
        y = abs(_number(displacement, "displacement_m"))
        if y >= PLATEAU_RATIO * y50:                                   # step 5
            values.append(pu)
        else:
            values.append(HALF * pu * (y / y50) ** EXPONENT)           # Eq. 3.27
    curve = Curve(tuple(displacements_m), tuple(values), "kN/m", True)
    return WelchReeseStiffClayPY(curve, pu, y50)
