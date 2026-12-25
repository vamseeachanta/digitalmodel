# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA distributed lateral load (p-y) springs for monopiles (#7317).

The backbone is the PISA four-parameter conic in normalised form (Byrne et al.
2020; Burd et al. 2020), solved here for the normalised resistance:

    -n (p/p_u - v/v_u)**2 + (1 - n) (p/p_u - v k / p_u) (p/p_u - 1) = 0,
    v <= v_u;  p = p_u for v > v_u.

Calibrations, normalisations and depth functions are recorded as numbers only,
cited through OpenPile 1.0.3 (``openpile/utils/py_curves.py``, functions
``cowden_clay`` and ``dunkirk_sand``; ``openpile/core/misc.py`` ``conic``).
The papers themselves were not read in this run. This module is written from
the equations; no OpenPile code is copied.

Scope: the distributed lateral load component only. The distributed moment,
base shear and base moment springs of the PISA model are not established here,
so these springs alone do not reproduce a PISA monopile analysis.

Units: m, kPa, kN/m.
"""

from __future__ import annotations

import math
from typing import Sequence

from digitalmodel.geotechnical.py_curves import Curve

# Cowden till, Byrne et al. (2020), as in OpenPile 1.0.3 cowden_clay.
COWDEN_CLAY: dict[str, float] = {
    "v_pu": 241.4,
    "k_p1": 10.6,
    "k_p2": -1.650,
    "n_p1": 0.9390,
    "n_p2": -0.03345,
    "p_u1": 10.7,
    "p_u2": -7.101,
    "p_u_decay": -0.3085,
}

# General Dunkirk Sand Model, Burd et al. (2020), as in OpenPile 1.0.3
# dunkirk_sand. Each parameter is "<name>_0 + <name>_dr * Dr", Dr a fraction.
DUNKIRK_SAND: dict[str, float] = {
    "v_pu_0": 146.1,
    "v_pu_dr": -92.11,
    "k_p1_0": 8.731,
    "k_p1_dr": -0.6982,
    "k_p2": -0.9178,
    "n_p_0": 0.917,
    "n_p_dr": 0.06193,
    "p_u1_0": 0.3667,
    "p_u1_dr": 25.89,
    "p_u2_0": 0.3375,
    "p_u2_dr": -8.9,
}

DEFAULT_NORMALIZED_DISPLACEMENTS: tuple[float, ...] = (
    0.0001, 0.001, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5,
    0.6, 0.7, 0.8, 0.9, 1.0,
)


def _positive(value: float, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value <= 0:
        raise ValueError(f"{name} must be positive")
    return float(value)


def pisa_conic(x: float, *, x_u: float, n: float, k: float, y_u: float) -> float:
    """Normalised PISA conic resistance at normalised displacement ``x >= 0``.

    Requires 0 <= n < 1 and k > y_u / x_u (initial stiffness above the secant
    to the ultimate point); outside that range the conic is not defined and
    the call is refused rather than replaced by another shape.
    """
    x_u = _positive(x_u, "x_u")
    y_u = _positive(y_u, "y_u")
    if not math.isfinite(x) or x < 0:
        raise ValueError("x must be a finite number >= 0")
    if not (0.0 <= n < 1.0):
        raise ValueError(f"not established: conic curvature n={n} is outside [0, 1)")
    if not (math.isfinite(k) and k > y_u / x_u):
        raise ValueError(
            f"not established: conic needs initial stiffness k={k} > y_u/x_u={y_u / x_u}"
        )
    if x >= x_u:
        return y_u
    a = 1.0 - 2.0 * n
    b = 2.0 * n * x / x_u - (1.0 - n) * (1.0 + x * k / y_u)
    c = x * (k / y_u) * (1.0 - n) - n * (x / x_u) ** 2
    # Smaller root in the form that stays finite at n = 0.5 (a = 0).
    return y_u * 2.0 * c / (-b + math.sqrt(b * b - 4.0 * a * c))


def _curve(v_u: float, n: float, k: float, p_u: float, displacement_scale: float,
           resistance_scale: float, fractions: Sequence[float]) -> Curve:
    if any(not (0 < f <= 1) for f in fractions) or list(fractions) != sorted(set(fractions)):
        raise ValueError("normalized_displacements must be increasing fractions in (0, 1]")
    xs = [0.0] + [f * v_u for f in fractions]
    ys = [0.0] + [pisa_conic(x, x_u=v_u, n=n, k=k, y_u=p_u) for x in xs[1:]]
    return Curve(tuple(x * displacement_scale for x in xs),
                 tuple(y * resistance_scale for y in ys), "kN/m", True)


def pisa_cowden_clay_py(*, depth_m: float, su_kpa: float, g0_kpa: float, diameter_m: float,
                        normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                        ) -> Curve:
    """Cowden-calibrated PISA clay p-y spring at one depth.

    Normalisation: v_bar = v G0 / (su D), p_bar = p / (su D). Points are taken
    at the given fractions of the ultimate normalised displacement v_pu.
    """
    z = depth_m
    if isinstance(z, bool) or not isinstance(z, (int, float)) or not math.isfinite(z) or z < 0:
        raise ValueError("depth_m must be a finite number >= 0")
    su = _positive(su_kpa, "su_kpa")
    g0 = _positive(g0_kpa, "g0_kpa")
    d = _positive(diameter_m, "diameter_m")
    c = COWDEN_CLAY
    zd = z / d
    k = c["k_p1"] + c["k_p2"] * zd
    n = c["n_p1"] + c["n_p2"] * zd
    p_u = c["p_u1"] + c["p_u2"] * math.exp(c["p_u_decay"] * zd)
    if p_u <= 0 or k <= p_u / c["v_pu"]:
        raise ValueError(f"not established: Cowden calibration gives k={k:.4g}, p_u={p_u:.4g} at z/D={zd:.4g}")
    return _curve(c["v_pu"], n, k, p_u, su * d / g0, su * d, normalized_displacements)


def pisa_dunkirk_sand_py(*, depth_m: float, sigma_v_kpa: float, relative_density: float,
                         g0_kpa: float, diameter_m: float, embedded_length_m: float,
                         normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                         ) -> Curve:
    """General Dunkirk Sand Model PISA p-y spring at one depth.

    ``relative_density`` is a fraction in [0, 1] (not a percentage).
    Normalisation: v_bar = v G0 / (sigma'_v D), p_bar = p / (sigma'_v D).
    """
    z = depth_m
    if isinstance(z, bool) or not isinstance(z, (int, float)) or not math.isfinite(z) or z < 0:
        raise ValueError("depth_m must be a finite number >= 0")
    sig = _positive(sigma_v_kpa, "sigma_v_kpa")
    g0 = _positive(g0_kpa, "g0_kpa")
    d = _positive(diameter_m, "diameter_m")
    length = _positive(embedded_length_m, "embedded_length_m")
    if z > length:
        raise ValueError("depth_m is below the embedded length")
    dr = relative_density
    if isinstance(dr, bool) or not isinstance(dr, (int, float)) or not (0.0 <= dr <= 1.0):
        raise ValueError("relative_density must be a fraction in [0, 1]")
    s = DUNKIRK_SAND
    v_u = s["v_pu_0"] + s["v_pu_dr"] * dr
    k = s["k_p1_0"] + s["k_p1_dr"] * dr + s["k_p2"] * z / d
    n = s["n_p_0"] + s["n_p_dr"] * dr
    p_u = s["p_u1_0"] + s["p_u1_dr"] * dr + (s["p_u2_0"] + s["p_u2_dr"] * dr) * z / length
    if p_u <= 0 or k <= p_u / v_u:
        raise ValueError(f"not established: GDSM calibration gives k={k:.4g}, p_u={p_u:.4g} at z/D={z / d:.4g}")
    return _curve(v_u, n, k, p_u, sig * d / g0, sig * d, normalized_displacements)
