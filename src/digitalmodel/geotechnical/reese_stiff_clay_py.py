# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Stiff clay below the water surface, static p-y (Reese, Cox and Koop, 1975).

Equations read from FHWA-SA-91-048, COM624P Laterally Loaded Pile Analysis
Program for the Microcomputer, Version 2.0 (Federal Highway Administration,
August 1993, via ROSA P,
reproduction subject to approval per p. 2), "Response of Stiff Clay below the Water
Surface", pp. 328-333, which cites Reese, Cox and Koop (1975), OTC 2312.
OTC 2312 itself was not read; its equation numbers are not established.

Static procedure (b = pile diameter, x = depth, c = undrained strength at x,
c_a = average undrained strength over 0..x, gamma' = submerged unit weight):

- Eq. 3.14: p_ct = 2 c_a b + gamma' b x + 2.83 c_a x
- Eq. 3.15: p_cd = 11 c b; p_c is the smaller of the two
- Eq. 3.16: p = (k x) y, initial straight line
- Eq. 3.17: y50 = eps50 b
- Eq. 3.18: p = 0.5 p_c (y / y50)**0.5 up to y = A_s y50
- Eq. 3.19: p = 0.5 p_c (y / y50)**0.5 - 0.055 p_c ((y - A_s y50) / (A_s y50))**1.25
  up to y = 6 A_s y50
- Eq. 3.20: p = 0.5 p_c (6 A_s)**0.5 - 0.411 p_c - (0.0625 / y50) p_c (y - 6 A_s y50)
  up to y = 18 A_s y50
- Eq. 3.21: p = 0.5 p_c (6 A_s)**0.5 - 0.411 p_c - 0.75 p_c A_s beyond; Eq. 3.22
  prints the same line rounded as p_c (1.225 sqrt(A_s) - 0.75 A_s - 0.411)

Eq. 3.16 governs until it meets the curved branches (note to step 10); this
module takes the smaller of Eq. 3.16 and the curved branch at each y, which
is that rule for a line through the origin. A_s (Fig. 3.7, a function of x/b)
and k (Table 3.2) are read from figures and tables; they have no defaults and
the caller supplies them. With x = 0 the initial modulus k x is zero and the
curve is zero at the mudline, as the equations give.

The cyclic curve (Eqs. 3.23-3.26) is not built here: A_c (Fig. 3.7) is a
figure value, and the manual prints y_p = 4.1 A_c y50 (Eq. 3.23); which
coefficient OTC 2312 uses is not established. Units: kPa, kN/m3, m, kN/m.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

from digitalmodel.geotechnical.py_curves import Curve, _number

# Coefficients printed in FHWA-SA-91-048 Eqs. 3.14-3.21.
WEDGE_STRENGTH_FACTOR = 2.83     # Eq. 3.14
FLOW_STRENGTH_FACTOR = 11.0      # Eq. 3.15
SECOND_PARABOLA_FACTOR = 0.055   # Eq. 3.19
SECOND_PARABOLA_EXPONENT = 1.25  # Eq. 3.19
LINE_OFFSET = 0.411              # Eqs. 3.20-3.21
LINE_SLOPE = 0.0625              # Eq. 3.20
FINAL_DROP = 0.75                # Eq. 3.21


@dataclass(frozen=True)
class ReeseStiffClay:
    """Soil inputs at one depth; none has a default."""

    su_kpa: float
    effective_unit_weight_kn_m3: float
    eps50: float
    a_s: float
    k_kn_m3: float


@dataclass(frozen=True)
class ReeseStiffClayPY:
    curve: Curve
    ultimate_kn_m: float
    y50_m: float


def reese_1975_stiff_clay_static_py(
    soil: ReeseStiffClay,
    *,
    depth_m: float,
    diameter_m: float,
    displacements_m: Sequence[float],
    average_su_kpa: float | None = None,
    effective_stress_kpa: float | None = None,
) -> ReeseStiffClayPY:
    """Static p-y backbone in kN/m, sampled at the caller's displacements.

    For layered soils pass the average strength over 0..x (c_a) and the
    integrated vertical effective stress (gamma' x); otherwise the layer
    values are taken as uniform from the mudline.
    """
    x = _number(depth_m, "depth_m")
    b = _number(diameter_m, "diameter_m", positive=True)
    su = _number(soil.su_kpa, "su_kpa", positive=True)
    gamma = _number(soil.effective_unit_weight_kn_m3, "effective_unit_weight_kn_m3")
    eps50 = _number(soil.eps50, "eps50", positive=True)
    a_s = _number(soil.a_s, "a_s", positive=True)
    if a_s > 1.0:
        raise ValueError("a_s must not exceed 1 (FHWA-SA-91-048, Fig. 3.7)")
    k = _number(soil.k_kn_m3, "k_kn_m3", positive=True)
    ca = _number(su if average_su_kpa is None else average_su_kpa, "average_su_kpa",
                 positive=True)
    stress = _number(gamma * x if effective_stress_kpa is None else effective_stress_kpa,
                     "effective_stress_kpa")
    if x == 0 and stress != 0:
        raise ValueError("effective stress at mudline must be zero")
    pct = 2 * ca * b + stress * b + WEDGE_STRENGTH_FACTOR * ca * x   # Eq. 3.14
    pcd = FLOW_STRENGTH_FACTOR * su * b                              # Eq. 3.15
    pc = min(pct, pcd)
    y50 = eps50 * b                                                  # Eq. 3.17
    ay = a_s * y50
    plateau = 0.5 * pc * math.sqrt(6 * a_s) - LINE_OFFSET * pc
    values = []
    for displacement in displacements_m:
        y = abs(_number(displacement, "displacement_m"))
        if y <= ay:
            curved = 0.5 * pc * math.sqrt(y / y50)                   # Eq. 3.18
        elif y <= 6 * ay:
            curved = (0.5 * pc * math.sqrt(y / y50)                  # Eq. 3.19
                      - SECOND_PARABOLA_FACTOR * pc
                      * ((y - ay) / ay) ** SECOND_PARABOLA_EXPONENT)
        elif y <= 18 * ay:
            curved = plateau - LINE_SLOPE / y50 * pc * (y - 6 * ay)  # Eq. 3.20
        else:
            curved = plateau - FINAL_DROP * pc * a_s                 # Eq. 3.21
        values.append(min(k * x * y, curved))                        # Eq. 3.16
    curve = Curve(tuple(displacements_m), tuple(values), "kN/m", True)
    return ReeseStiffClayPY(curve, pc, y50)
