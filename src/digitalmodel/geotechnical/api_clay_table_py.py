# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""API RP 2A-WSD soft-clay p-y curves from the point table.

API RP 2A-WSD (2000) 6.8.3 gives the Matlock (1970) soft-clay curve as a
point table of p/pu against y/yc, linear between points. OpenPile 1.0.3
``openpile.utils.py_curves.api_clay`` prints the same points in its notes
(it cites API RP 2GEO, 2014, and DNV-RP-C212):

- static: (0, 0), (0.1, 0.23), (0.3, 0.33), (1, 0.50), (3, 0.72), (8, 1.00),
  then pu beyond 8 yc;
- cyclic: (0, 0), (0.1, 0.23), (0.3, 0.33), (1, 0.50), (3, 0.72), then
  0.72 min(1, z / X_R) at 15 yc and beyond.

pu, yc = 2.5 eps50 D and X_R are those of ``py_curves.soft_clay_py``
(Matlock 1970; the 2.5 D floor on X_R follows OpenPile). The table values are
two-figure roundings of 0.5 (y/yc)**(1/3); ``soft_clay_py`` keeps the
continuous form, this module keeps the table. Units: kPa, m, kN/m.
"""

from __future__ import annotations

from digitalmodel.geotechnical.py_curves import (
    Curve,
    SoftClay,
    SoftClayPY,
    _number,
    soft_clay_py,
)

# (y / yc, p / pu), API RP 2A-WSD (2000) 6.8.3.
STATIC_POINTS = ((0.0, 0.0), (0.1, 0.23), (0.3, 0.33), (1.0, 0.50), (3.0, 0.72), (8.0, 1.00))
# The last fraction is multiplied by min(1, z / X_R).
CYCLIC_POINTS = ((0.0, 0.0), (0.1, 0.23), (0.3, 0.33), (1.0, 0.50), (3.0, 0.72), (15.0, 0.72))


def api_soft_clay_table_py(
    soil: SoftClay,
    *,
    depth_m: float,
    diameter_m: float,
    cyclic: bool = False,
    effective_stress_kpa: float | None = None,
) -> SoftClayPY:
    """API point-table soft-clay p-y curve in kN/m, odd-symmetric.

    For layered soils pass the integrated vertical effective stress; X_R
    then uses the average gamma' = sigma' / z, as in ``soft_clay_py``.
    """
    z = _number(depth_m, "depth_m")
    if z < 0:
        raise ValueError("depth_m must not be negative")
    if not isinstance(cyclic, bool):
        raise ValueError("cyclic must be a boolean")
    # pu, yc and X_R only; the sampled backbone of soft_clay_py is not used.
    base = soft_clay_py(soil, depth_m=z, diameter_m=diameter_m, displacements_m=(0.0, 1.0),
                        effective_stress_kpa=effective_stress_kpa)
    pu, yc, zr = base.ultimate_kn_m, base.y50_m, base.transition_depth_m
    if cyclic:
        points = list(CYCLIC_POINTS)
        points[-1] = (points[-1][0], points[-1][1] * min(1.0, z / zr))
    else:
        points = list(STATIC_POINTS)
    curve = Curve(tuple(r * yc for r, _ in points), tuple(f * pu for _, f in points),
                  "kN/m", True)
    return SoftClayPY(curve, pu, yc, zr)
