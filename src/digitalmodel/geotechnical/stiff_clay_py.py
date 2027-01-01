# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Modified Matlock cyclic p-y spring for stiff clay.

Equations as documented for OpenPile 1.0.3 ``openpile.utils.py_curves.
modified_Matlock`` (package source and docstring), which cites
Bhattacharya, S., Carrington, T.M. and Aldridge, T.R. (2006), Design of
FPSO piles against storm loading, OTC 17861. The paper itself was not read
in this run; its equation numbers are not established.

Ultimate resistance, y50 and the transition depth X_R are those of Matlock
(1970), as in ``py_curves.soft_clay_py``. The cyclic curve is:

- p = (Pmax / 2) (y / y50)**(1/3) for y <= y50
- below X_R (z <= X_R): p = (Pmax / 2) [1 - (1 - z/X_R)(y - y50) / (14 y50)]
  for y50 < y <= 15 y50, then (Pmax / 2) z / X_R
- at or below X_R depth (z > X_R): p = Pmax / 2 for y > y50

OpenPile writes the initial exponent as 0.33; 1/3 is used here, as in
``soft_clay_py``. The static curve of the method is the Matlock (1970) static
curve, so only the cyclic curve is built here; static loading uses
``soft_clay_py``. The OpenPile notes name su = 96 kPa as the threshold above
which a clay is taken as stiff; the validity range of the calibration is not
established. Units: kPa, m, kN/m.
"""

from __future__ import annotations

from typing import Sequence

from digitalmodel.geotechnical.py_curves import (
    Curve,
    SoftClay,
    SoftClayPY,
    _number,
)

PEAK_Y_OVER_Y50 = 1.0
PEAK_FRACTION = 0.5
RESIDUAL_Y_OVER_Y50 = 15.0


def modified_matlock_stiff_clay_py(
    soil: SoftClay,
    *,
    depth_m: float,
    diameter_m: float,
    displacements_m: Sequence[float],
    effective_stress_kpa: float | None = None,
) -> SoftClayPY:
    """Cyclic stiff-clay p-y backbone in kN/m, sampled at caller points.

    For layered soils pass the integrated vertical effective stress; the
    transition depth then uses the average gamma' = sigma' / z, as in
    ``soft_clay_py``.
    """
    z = _number(depth_m, "depth_m")
    if z < 0:
        raise ValueError("depth_m must not be negative")
    d = _number(diameter_m, "diameter_m", positive=True)
    stress = _number(soil.effective_unit_weight_kn_m3 * z if effective_stress_kpa is None
                     else effective_stress_kpa, "effective_stress_kpa")
    if z == 0 and stress != 0:
        raise ValueError("effective stress at mudline must be zero")
    su = soil.su_kpa
    pu = _number(min((3 * su + stress) * d + soil.j * su * z, 9 * su * d),
                 "ultimate resistance", positive=True)
    y50 = 2.5 * soil.eps50 * d
    gamma = stress / z if z else soil.effective_unit_weight_kn_m3
    zr = max(6 * d / (gamma * d / su + soil.j), 2.5 * d)
    depth_ratio = min(z / zr, 1.0)
    span = RESIDUAL_Y_OVER_Y50 - PEAK_Y_OVER_Y50
    values = []
    for displacement in displacements_m:
        r = abs(_number(displacement, "displacement_m")) / y50
        if r <= PEAK_Y_OVER_Y50:
            normalized = PEAK_FRACTION * r ** (1 / 3)
        else:
            fraction = min((r - PEAK_Y_OVER_Y50) / span, 1.0)
            normalized = PEAK_FRACTION * (1 - (1 - depth_ratio) * fraction)
        values.append(pu * normalized)
    curve = Curve(tuple(displacements_m), tuple(values), "kN/m", True)
    return SoftClayPY(curve, pu, y50, zr)
