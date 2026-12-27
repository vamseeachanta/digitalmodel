# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Reese (1997) p-y spring for a laterally loaded pile in weak rock.

Equations as documented for OpenPile 1.0.3 ``openpile.utils.py_curves.
reese_weakrock`` (docstring sections Ultimate resistance of rock, Initial
portion of p-y curve, Remaining non-linear response), which cites
Reese, L.C. (1997), Analysis of laterally loaded piles in weak rock,
J. Geotech. Geoenviron. Eng. 123(11). The paper itself was not read in this
run; its equation numbers are not established.

- alpha_r = 1 - (2/3) RQD/100
- p_ur = alpha_r q_ur b (1 + 1.4 x_r / b), at most 5.2 alpha_r q_ur b
- K_ir = 100 + 400 x_r / (3 b), at most 500; E_py,i = K_ir E_ir
- y_rm = k_rm b
- y_A = (p_ur / (2 y_rm**0.25 E_py,i))**(4/3)
- p = E_py,i y for y <= y_A; p = (p_ur / 2) (y / y_rm)**0.25 up to p_ur,
  reached at y = max(16 y_rm, p_ur / E_py,i)

OpenPile 1.0.3 writes the y_A exponent as 1.333; 4/3 is used here, so the
two branches meet at y_A. OpenPile clamps RQD into 0-100; here RQD outside
0-100 and k_rm outside the 0.00005-0.0005 range stated in the same notes are
refused. The calibration is empirical (load tests in weak rock with q_u from
about 1.9 to 16 MPa, per the OpenPile notes); use outside that range is not
established. Units: kPa, m, kN/m.
"""

from __future__ import annotations

import math

from digitalmodel.geotechnical.py_curves import Curve

K_RM_RANGE = (0.00005, 0.0005)
DEFAULT_POINTS = 40


def _finite(value: float, name: str, *, positive: bool = False) -> float:
    if isinstance(value, bool):
        raise ValueError(f"{name} must be a finite number")
    number = float(value)
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite")
    if positive and number <= 0:
        raise ValueError(f"{name} must be positive")
    return number


def reese_1997_weak_rock_parameters(*, depth_below_rock_m: float, initial_modulus_kpa: float,
                                    ucs_kpa: float, rqd_percent: float, diameter_m: float,
                                    k_rm: float) -> dict[str, float]:
    """Return alpha_r, p_ur, E_py,i, y_rm, y_A and the displacement at p_ur."""
    x_r = _finite(depth_below_rock_m, "depth_below_rock_m")
    if x_r < 0:
        raise ValueError("depth_below_rock_m must not be negative")
    e_ir = _finite(initial_modulus_kpa, "initial_modulus_kpa", positive=True)
    q_ur = _finite(ucs_kpa, "ucs_kpa", positive=True)
    rqd = _finite(rqd_percent, "rqd_percent")
    if not 0.0 <= rqd <= 100.0:
        raise ValueError("rqd_percent must be within 0 to 100")
    b = _finite(diameter_m, "diameter_m", positive=True)
    k = _finite(k_rm, "k_rm", positive=True)
    if not K_RM_RANGE[0] <= k <= K_RM_RANGE[1]:
        raise ValueError("k_rm must be within 0.00005 to 0.0005 (Reese 1997 range, "
                         "as stated in the OpenPile 1.0.3 notes)")
    alpha_r = 1.0 - 2.0 / 3.0 * rqd / 100.0
    p_ur = min(alpha_r * q_ur * b * (1.0 + 1.4 * x_r / b), 5.2 * alpha_r * q_ur * b)
    e_py = min(100.0 + 400.0 * x_r / (3.0 * b), 500.0) * e_ir
    y_rm = k * b
    y_a = (p_ur / (2.0 * y_rm**0.25 * e_py)) ** (4.0 / 3.0)
    return {"alpha_r": alpha_r, "ultimate_resistance_kn_m": p_ur,
            "initial_slope_kn_m2": e_py, "y_rm_m": y_rm, "y_a_m": y_a,
            "y_ultimate_m": max(16.0 * y_rm, p_ur / e_py)}


def reese_1997_weak_rock_py(*, depth_below_rock_m: float, initial_modulus_kpa: float,
                            ucs_kpa: float, rqd_percent: float, diameter_m: float,
                            k_rm: float, points: int = DEFAULT_POINTS) -> Curve:
    """Reese (1997) weak-rock p-y backbone in kN/m, constant beyond p_ur.

    The power branch is sampled at ``points`` geometric steps from y_A to
    16 y_rm; between samples the curve is linear, as for every Curve.
    """
    if int(points) < 2:
        raise ValueError("points must be at least 2")
    par = reese_1997_weak_rock_parameters(
        depth_below_rock_m=depth_below_rock_m, initial_modulus_kpa=initial_modulus_kpa,
        ucs_kpa=ucs_kpa, rqd_percent=rqd_percent, diameter_m=diameter_m, k_rm=k_rm)
    p_ur, e_py = par["ultimate_resistance_kn_m"], par["initial_slope_kn_m2"]
    y_a, y_u, y_rm = par["y_a_m"], par["y_ultimate_m"], par["y_rm_m"]
    if y_a >= y_u:
        # The linear branch reaches p_ur first; the power branch is not used.
        return Curve((0.0, y_u), (0.0, p_ur), "kN/m", True)
    n = int(points)
    ys = [y_a * (y_u / y_a) ** (i / (n - 1)) for i in range(n)]
    ps = [p_ur / 2.0 * (y / y_rm) ** 0.25 for y in ys]
    ps[-1] = p_ur
    return Curve((0.0, *ys), (0.0, *ps), "kN/m", True)
