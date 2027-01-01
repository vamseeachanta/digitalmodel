# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA soil reaction springs for monopiles (#7317).

The backbone is the PISA four-parameter conic in normalised form (Byrne et al.
2020; Burd et al. 2020), solved here for the normalised resistance:

    -n (p/p_u - v/v_u)**2 + (1 - n) (p/p_u - v k / p_u) (p/p_u - 1) = 0,
    v <= v_u;  p = p_u for v > v_u.

Calibrations, normalisations and depth functions are recorded as numbers only,
cited through OpenPile 1.0.3 (``openpile/utils/py_curves.py``, ``mt_curves.py``,
``Hb_curves.py`` and ``Mb_curves.py``, functions ``cowden_clay`` and
``dunkirk_sand``, and ``bothkennar_clay`` for the Bothkennar clay
calibration of the same clay formulation; ``openpile/core/misc.py``
``conic``).
The Cowden till calibration (p, m, H_B and M_B) was later re-read first-hand
from Byrne et al. (2020), Geotechnique 70(11), 1030-1047,
doi:10.1680/jgeot.18.P.255, Table 4, second-stage column, p. 1040: every
held value matches (``CALIBRATION_SOURCES``). The General Dunkirk Sand Model
(p, m, H_B and M_B) was re-read first-hand from Burd et al. (2020),
Geotechnique 70(11), 1048-1066, doi:10.1680/jgeot.18.P.277, Table 6, p. 1060:
every held value matches. Table 6 is calibrated for 2 <= L/D <= 6,
5 <= h/D <= 15 and 45% <= DR <= 90%. The springs check L/D and DR. Load
height h is not an input and requires a separate check. The Bothkennar
coefficients match Burd et al. (2020), doi:10.1680/jgeot.20.PISA.009,
Table 12, p. 1081. No OpenPile code is copied.

Scope: the four PISA components as springs at one station: distributed lateral
load (p-y), distributed moment (m-theta), base shear (H_b-v) and base moment
(M_b-theta). ``py_curves.solve_lateral_pile`` carries all four. The Dunkirk
sand tests compare C1 and C4 with the marine sand paper's 1D model (Table 7)
and C1 with the layered soils paper's homogeneous 3D baselines (Table 2).
Field-test agreement is not established.

Units: m, rad, kPa, kN/m, kN*m/m, kN, kN*m.
"""

from __future__ import annotations

import math
from bisect import bisect_right
from dataclasses import dataclass
from enum import Enum
from typing import Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.geotechnical.py_curves import Curve

CALIBRATION_SOURCES: dict[str, str] = {
    "cowden_clay": ("Byrne et al. (2020), Geotechnique 70(11), 1030-1047, "
                    "doi:10.1680/jgeot.18.P.255, Table 4, second-stage calibration, p. 1040 "
                    "(read first-hand; matches OpenPile 1.0.3 cowden_clay)"),
    "bothkennar_clay": ("Burd et al. (2020), Geotechnique 70(11), 1067-1082, "
                        "doi:10.1680/jgeot.20.PISA.009, Table 12, p. 1081 "
                        "(Bothkennar clay, matches OpenPile 1.0.3 bothkennar_clay)"),
    "dunkirk_sand": ("Burd et al. (2020), Geotechnique 70(11), 1048-1066, "
                     "doi:10.1680/jgeot.18.P.277, Table 6, GDSM relative density functions, p. 1060, "
                     "calibrated for 2 <= L/D <= 6, 5 <= h/D <= 15, 45% <= DR <= 90% "
                     "(read first-hand; matches OpenPile 1.0.3 dunkirk_sand)"),
}

# Cowden till, Byrne et al. (2020) Table 4 second stage (p. 1040), as in OpenPile 1.0.3.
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

# Bothkennar clay (soft, normally consolidated), Burd et al. (2020) Table 12.
# Same form as Cowden with k, n linear in z/D and
# p_u = p_u1 + p_u2 exp(p_u_decay z/D).
BOTHKENNAR_CLAY: dict[str, float] = {
    "v_pu": 173.8,
    "k_p1": 12.05,
    "k_p2": -1.547,
    "n_p1": 0.7204,
    "n_p2": -0.002679,
    "p_u1": 7.743,
    "p_u2": -3.945,
    "p_u_decay": -0.8456,
}

# General Dunkirk Sand Model, Burd et al. (2020) Table 6 (p. 1060), as in
# OpenPile 1.0.3 dunkirk_sand. Each parameter is "<name>_0 + <name>_dr * Dr", Dr a fraction.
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

# Distributed moment, base shear and base moment calibrations, as in
# OpenPile 1.0.3 mt_curves, Hb_curves and Mb_curves (cowden_clay). The
# distributed moment varies with z/D; the base springs vary with L/D.
COWDEN_CLAY_MT: dict[str, float] = {
    "k_m1": 1.420, "k_m2": -0.09643, "n_m1": 0.0, "n_m2": 0.0,
    "m_u1": 0.2899, "m_u2": -0.04775,
}
COWDEN_CLAY_HB: dict[str, float] = {
    "v_hu1": 235.7, "v_hu2": 0.0, "k_h1": 2.717, "k_h2": -0.3575,
    "n_h1": 0.8793, "n_h2": -0.03150, "h_u1": 0.4038, "h_u2": 0.04812,
}
COWDEN_CLAY_MB: dict[str, float] = {
    "psi_u": 173.1, "k_m1": 0.2146, "k_m2": -0.002132, "n_m1": 1.079,
    "n_m2": -0.1087, "m_u1": 0.8192, "m_u2": -0.08588,
}
# Bothkennar clay moment and base calibrations, as in OpenPile 1.0.3
# mt_curves, Hb_curves and Mb_curves (bothkennar_clay); same forms as Cowden.
BOTHKENNAR_CLAY_MT: dict[str, float] = {
    "k_m1": 1.698, "k_m2": -0.1576, "n_m1": 0.0, "n_m2": 0.0,
    "m_u1": 0.4862, "m_u2": -0.05674,
}
BOTHKENNAR_CLAY_HB: dict[str, float] = {
    "v_hu1": 291.5, "v_hu2": 0.0, "k_h1": 3.008, "k_h2": -0.2701,
    "n_h1": 0.3113, "n_h2": 0.04263, "h_u1": 0.5279, "h_u2": 0.06864,
}
BOTHKENNAR_CLAY_MB: dict[str, float] = {
    "psi_u": 187.0, "k_m1": 0.3409, "k_m2": -0.01995, "n_m1": 0.6990,
    "n_m2": -0.1155, "m_u1": 0.8756, "m_u2": -0.09195,
}
# General Dunkirk Sand Model, as in OpenPile 1.0.3 (dunkirk_sand). A pair
# "<name>_0", "<name>_dr" means "<name>_0 + <name>_dr * Dr", Dr a fraction.
DUNKIRK_SAND_MT: dict[str, float] = {
    "k_m1": 17.00, "k_m2": 0.0, "n_m": 0.0, "m_u1": 0.2605,
    "m_u2_0": -0.1989, "m_u2_dr": 0.2019,
}
DUNKIRK_SAND_HB: dict[str, float] = {
    "v_hu1_0": 0.5150, "v_hu1_dr": 2.883, "v_hu2_0": 0.1695, "v_hu2_dr": -0.7018,
    "k_h1_0": 6.505, "k_h1_dr": -2.985, "k_h2_0": -0.007969, "k_h2_dr": -0.4299,
    "n_h1_0": 0.09978, "n_h1_dr": 0.7974, "n_h2_0": 0.004994, "n_h2_dr": -0.07005,
    "h_u1_0": 0.09952, "h_u1_dr": 0.7996, "h_u2_0": 0.03988, "h_u2_dr": -0.1606,
}
DUNKIRK_SAND_MB: dict[str, float] = {
    "psi_u": 44.89, "k_m1": 0.3515, "k_m2": 0.0, "n_m_0": 0.3, "n_m_dr": 0.4986,
    "m_u1_0": 0.09981, "m_u1_dr": 0.3710, "m_u2_0": 0.01998, "m_u2_dr": -0.09041,
}

DEFAULT_NORMALIZED_DISPLACEMENTS: tuple[float, ...] = (
    0.0001, 0.001, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5,
    0.6, 0.7, 0.8, 0.9, 1.0,
)


class ClayGrid(Enum):
    """Refine the default clay grid only when no explicit fractions were supplied."""

    ADAPTIVE = "adaptive"


def _positive(value: float, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value <= 0:
        raise ValueError(f"{name} must be positive")
    return float(value)


def pisa_conic(x: float, *, x_u: float, n: float, k: float, y_u: float) -> float:
    """Normalised PISA conic resistance at normalised displacement ``x >= 0``.

    All inputs are finite real scalars. Require positive x_u and y_u,
    0 <= n < 1 and positive k at or above the secant y_u / x_u
    within a relative rounding tolerance of 1e-12.
    """
    x = validate.non_negative("x", x)
    x_u = validate.positive("x_u", x_u)
    y_u = validate.positive("y_u", y_u)
    n = validate.in_range("n", n, 0, 1, high_inclusive=False)
    k = validate.positive("k", k)
    # k equal to the secant (within rounding) is the linear-to-ultimate limit.
    if k < (y_u / x_u) * (1.0 - 1e-12):
        raise ValueError(
            f"not established: conic needs initial stiffness k={k} >= y_u/x_u={y_u / x_u}"
        )
    if x >= x_u:
        return y_u
    if math.isclose(k, y_u / x_u, rel_tol=1e-12):
        return y_u * (x / x_u)
    if n == 0.0:
        return min(k * x, y_u)
    a = 1.0 - 2.0 * n
    b = 2.0 * n * x / x_u - (1.0 - n) * (1.0 + x * k / y_u)
    c = x * (k / y_u) * (1.0 - n) - n * (x / x_u) ** 2
    # Choose the form without cancellation. At a = 0, b is nonpositive.
    root = math.sqrt(b * b - 4.0 * a * c)
    if b > 0:
        return y_u * (-b - root) / (2.0 * a)
    return y_u * 2.0 * c / (-b + root)


def _check_fractions(fractions: Sequence[float]) -> tuple[float, ...]:
    """Return the grid of fractions of the ultimate deformation as floats.

    Accepted domain: a non-empty one-dimensional sequence or array of real,
    finite numbers (Python or NumPy integers and floats), strictly increasing,
    each in (0, 1]. ``validate.finite_values`` refuses booleans, NumPy
    booleans, masked entries, NaN, infinities, None, time values, complex
    values and text. An empty grid is refused: it would give a one-point
    spring of zero resistance at every deformation (#7436 after-merge read).
    """
    message = "normalized_displacements must be a non-empty grid of increasing fractions in (0, 1]"
    values = validate.finite_values("normalized_displacements", fractions)
    if values.ndim != 1 or values.size == 0:
        raise ValueError(message)
    if (values <= 0.0).any() or (values > 1.0).any() or (np.diff(values) <= 0.0).any():
        raise ValueError(message)
    return tuple(float(f) for f in values)


def _curve(v_u: float, n: float, k: float, p_u: float, displacement_scale: float,
           resistance_scale: float, fractions: Sequence[float] | ClayGrid) -> Curve:
    """Build a fixed or adaptive spring from positive finite scales and conic parameters.

    Curvature is in [0, 1), fractions increase in (0, 1] and the initial
    stiffness must reach the secant stiffness. Only the default grid can
    be refined. Dunkirk keeps the fixed grid used by its four-component model.
    """
    v_u = validate.positive("v_u", v_u)
    n = validate.in_range("n", n, 0, 1, high_inclusive=False)
    k = validate.positive("k", k)
    p_u = validate.positive("p_u", p_u)
    displacement_scale = validate.positive("displacement_scale", displacement_scale)
    resistance_scale = validate.positive("resistance_scale", resistance_scale)
    adaptive = fractions is ClayGrid.ADAPTIVE
    fractions = _check_fractions(DEFAULT_NORMALIZED_DISPLACEMENTS if adaptive else fractions)
    xs = [0.0] + [f * v_u for f in fractions]
    ys = [0.0] + [pisa_conic(x, x_u=v_u, n=n, k=k, y_u=p_u) for x in xs[1:]]
    if adaptive:
        # Bisect high-curvature intervals until midpoint resistance agrees
        # within 0.1%. A custom grid retains the caller's exact knots.
        i = 1
        while i < len(xs):
            mid = (xs[i - 1] + xs[i]) / 2
            actual = pisa_conic(mid, x_u=v_u, n=n, k=k, y_u=p_u)
            if (xs[i] - xs[i - 1] > 1e-12 * v_u
                    and abs(actual - (ys[i - 1] + ys[i]) / 2) > .001 * actual):
                xs.insert(i, mid)
                ys.insert(i, actual)
            else:
                i += 1
    return Curve(tuple(x * displacement_scale for x in xs),
                 tuple(y * resistance_scale for y in ys), "kN/m", True)


def _clay_py(c: dict[str, float], name: str, depth_m: float, su_kpa: float, g0_kpa: float,
             diameter_m: float, fractions: Sequence[float] | ClayGrid) -> Curve:
    """Use a clay calibration at finite nonnegative depth with positive
    strength, stiffness and diameter and increasing fractions in (0, 1].
    """
    z = validate.non_negative("depth_m", depth_m)
    su = validate.positive("su_kpa", su_kpa)
    g0 = validate.positive("g0_kpa", g0_kpa)
    d = validate.positive("diameter_m", diameter_m)
    zd = z / d
    k = c["k_p1"] + c["k_p2"] * zd
    n = c["n_p1"] + c["n_p2"] * zd
    p_u = c["p_u1"] + c["p_u2"] * math.exp(c["p_u_decay"] * zd)
    if p_u <= 0 or k <= p_u / c["v_pu"]:
        raise ValueError(f"not established: {name} calibration gives k={k:.4g}, p_u={p_u:.4g} at z/D={zd:.4g}")
    return _curve(c["v_pu"], n, k, p_u, su * d / g0, su * d, fractions)


def pisa_cowden_clay_py(*, depth_m: float, su_kpa: float, g0_kpa: float, diameter_m: float,
                        normalized_displacements: Sequence[float] | ClayGrid = ClayGrid.ADAPTIVE,
                        ) -> Curve:
    """Cowden-calibrated PISA clay p-y spring at one depth.

    Normalisation: v_bar = v G0 / (su D), p_bar = p / (su D). Points are taken
    at the given fractions of the ultimate normalised displacement v_pu.
    Depth must be finite and nonnegative. Strength, modulus and diameter
    must be finite and positive. Explicit fractions must be finite and
    increase strictly in (0, 1]. Only an omitted grid adds knots where
    midpoint resistance differs from linear interpolation by more than 0.1%.
    """
    return _clay_py(COWDEN_CLAY, "Cowden", depth_m, su_kpa, g0_kpa, diameter_m,
                    normalized_displacements)


def pisa_bothkennar_clay_py(*, depth_m: float, su_kpa: float, g0_kpa: float, diameter_m: float,
                            normalized_displacements: Sequence[float] | ClayGrid = ClayGrid.ADAPTIVE,
                            ) -> Curve:
    """Bothkennar-calibrated PISA clay p-y spring at one depth (soft clay).

    The input domain, normalisation and grid rules are those of
    :func:`pisa_cowden_clay_py`. The constants are ``BOTHKENNAR_CLAY``.
    """
    return _clay_py(BOTHKENNAR_CLAY, "Bothkennar", depth_m, su_kpa, g0_kpa, diameter_m,
                    normalized_displacements)


def pisa_dunkirk_sand_py(*, depth_m: float, sigma_v_kpa: float, relative_density: float,
                         g0_kpa: float, diameter_m: float, embedded_length_m: float,
                         normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                         ) -> Curve:
    """General Dunkirk Sand Model PISA p-y spring at one depth.

    Calibration requires relative_density in [0.45, 0.90] and L/D in [2, 6].
    Normalisation: v_bar = v G0 / (sigma'_v D), p_bar = p / (sigma'_v D).
    """
    z = depth_m
    if isinstance(z, bool) or not isinstance(z, (int, float)) or not math.isfinite(z) or z < 0:
        raise ValueError("depth_m must be a finite number >= 0")
    sig = _positive(sigma_v_kpa, "sigma_v_kpa")
    g0 = _positive(g0_kpa, "g0_kpa")
    d = _positive(diameter_m, "diameter_m")
    length = _positive(embedded_length_m, "embedded_length_m")
    z = _depth(z, length)
    dr = _dunkirk_density(relative_density, length / d)
    s = DUNKIRK_SAND
    v_u = s["v_pu_0"] + s["v_pu_dr"] * dr
    k = s["k_p1_0"] + s["k_p1_dr"] * dr + s["k_p2"] * z / d
    n = s["n_p_0"] + s["n_p_dr"] * dr
    p_u = s["p_u1_0"] + s["p_u1_dr"] * dr + (s["p_u2_0"] + s["p_u2_dr"] * dr) * z / length
    if p_u <= 0 or k <= p_u / v_u:
        raise ValueError(f"not established: GDSM calibration gives k={k:.4g}, p_u={p_u:.4g} at z/D={z / d:.4g}")
    return _curve(v_u, n, k, p_u, sig * d / g0, sig * d, normalized_displacements)


@dataclass(frozen=True)
class PisaSpring:
    """One PISA reaction backbone; constant at the last value beyond the grid."""

    component: str
    deformations: tuple[float, ...]
    resistances: tuple[float, ...]
    deformation_unit: str
    resistance_unit: str

    def resistance_at(self, deformation: float) -> float:
        """Interpolate the backbone with odd reflection and a constant tail."""
        if isinstance(deformation, bool) or not isinstance(deformation, (int, float)) \
                or not math.isfinite(deformation):
            raise ValueError("deformation must be a finite number")
        x, xs, ys = abs(deformation), self.deformations, self.resistances
        i = bisect_right(xs, x)
        if i == len(xs):
            value = ys[-1]
        else:
            value = ys[i - 1] + (ys[i] - ys[i - 1]) * (x - xs[i - 1]) / (xs[i] - xs[i - 1])
        return math.copysign(value, deformation)


_COMPONENTS = {
    "distributed_moment": ("rad", "kN*m/m"),
    "base_shear": ("m", "kN"),
    "base_moment": ("rad", "kN*m"),
}


def _spring(component: str, x_u: float, n: float, k: float, y_u: float,
            deformation_scale: float, resistance_scale: float,
            fractions: Sequence[float], where: str) -> PisaSpring:
    fractions = _check_fractions(fractions)
    if not (x_u > 0 and y_u > 0 and 0.0 <= n < 1.0 and k >= (y_u / x_u) * (1.0 - 1e-12)):
        raise ValueError(
            f"not established: {component} calibration gives x_u={x_u:.4g}, n={n:.4g}, "
            f"k={k:.4g}, y_u={y_u:.4g} at {where}"
        )
    # The constant tail starts at ultimate deformation, even on a partial grid.
    if fractions[-1] < 1.0:
        fractions += (1.0,)
    xs = [0.0] + [f * x_u for f in fractions]
    ys = [0.0] + [pisa_conic(x, x_u=x_u, n=n, k=k, y_u=y_u) for x in xs[1:]]
    x_unit, y_unit = _COMPONENTS[component]
    return PisaSpring(component, tuple(x * deformation_scale for x in xs),
                      tuple(y * resistance_scale for y in ys), x_unit, y_unit)


def _depth(depth_m: float, length_m: float | None = None) -> float:
    z = depth_m
    if isinstance(z, bool) or not isinstance(z, (int, float)) or not math.isfinite(z) or z < 0:
        raise ValueError("depth_m must be a finite number >= 0")
    if length_m is not None and z > length_m:
        # A depth built from decimal steps (0.1 * 3 * L / 0.3) lands on the base, not below it.
        if not math.isclose(z, length_m, rel_tol=1e-9):
            raise ValueError("depth_m is below the embedded length")
        z = length_m
    return float(z)


def _dunkirk_density(dr: float, ld: float) -> float:
    # One input check for the module (digitalmodel.common.validate): NumPy
    # integers and floats are accepted, booleans, NaN and text refused.
    try:
        dr = validate.in_range("relative_density", dr, 0.0, 1.0)
    except (TypeError, ValueError) as exc:
        raise ValueError("relative_density must be a fraction in [0, 1]") from exc
    if not 0.45 <= dr <= 0.90:
        raise ValueError("not established: Dunkirk relative_density outside [0.45, 0.90]")
    # Burd et al. (2020) Table 6 limits are inclusive; 4.2 / 0.7 is 6.000000000000001,
    # so each end is judged to rounding (within_limit). NaN fails both ends.
    if not (within_limit(2.0, ld) and within_limit(ld, 6.0)):
        raise ValueError("not established: Dunkirk embedded_length_m / diameter_m outside [2, 6]")
    return float(dr)


def _clay_mt(c: dict[str, float], name: str, depth_m: float, su_kpa: float, g0_kpa: float,
             diameter_m: float, fractions: Sequence[float]) -> PisaSpring:
    z = _depth(depth_m)
    su, g0, d = _positive(su_kpa, "su_kpa"), _positive(g0_kpa, "g0_kpa"), _positive(diameter_m, "diameter_m")
    zd = z / d
    k = c["k_m1"] + c["k_m2"] * zd
    n = c["n_m1"] + c["n_m2"] * zd
    m_u = c["m_u1"] + c["m_u2"] * zd
    if k <= 0 or m_u <= 0:
        raise ValueError(f"not established: {name} m-theta gives k={k:.4g}, m_u={m_u:.4g} at z/D={zd:.4g}")
    return _spring("distributed_moment", m_u / k, n, k, m_u, su / g0, su * d * d,
                   fractions, f"z/D={zd:.4g}")


def _clay_hb(c: dict[str, float], su_kpa: float, g0_kpa: float, diameter_m: float,
             embedded_length_m: float, fractions: Sequence[float]) -> PisaSpring:
    su, g0, d = _positive(su_kpa, "su_kpa"), _positive(g0_kpa, "g0_kpa"), _positive(diameter_m, "diameter_m")
    ld = _positive(embedded_length_m, "embedded_length_m") / d
    return _spring("base_shear", c["v_hu1"] + c["v_hu2"] * ld, c["n_h1"] + c["n_h2"] * ld,
                   c["k_h1"] + c["k_h2"] * ld, c["h_u1"] + c["h_u2"] * ld,
                   su * d / g0, su * d * d, fractions, f"L/D={ld:.4g}")


def _clay_mb(c: dict[str, float], su_kpa: float, g0_kpa: float, diameter_m: float,
             embedded_length_m: float, fractions: Sequence[float]) -> PisaSpring:
    su, g0, d = _positive(su_kpa, "su_kpa"), _positive(g0_kpa, "g0_kpa"), _positive(diameter_m, "diameter_m")
    ld = _positive(embedded_length_m, "embedded_length_m") / d
    return _spring("base_moment", c["psi_u"], c["n_m1"] + c["n_m2"] * ld,
                   c["k_m1"] + c["k_m2"] * ld, c["m_u1"] + c["m_u2"] * ld,
                   su / g0, su * d ** 3, fractions, f"L/D={ld:.4g}")


def pisa_cowden_clay_mt(*, depth_m: float, su_kpa: float, g0_kpa: float, diameter_m: float,
                        normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                        ) -> PisaSpring:
    """Cowden PISA distributed moment spring at one depth.

    Normalisation: psi = theta G0 / su, m_bar = m / (su D**2). The calibrated
    curvature is zero, so the backbone is linear to m_u at psi_u = m_u / k.
    """
    return _clay_mt(COWDEN_CLAY_MT, "Cowden", depth_m, su_kpa, g0_kpa, diameter_m,
                    normalized_displacements)


def pisa_cowden_clay_hb(*, su_kpa: float, g0_kpa: float, diameter_m: float, embedded_length_m: float,
                        normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                        ) -> PisaSpring:
    """Cowden PISA base shear spring; ``su_kpa`` and ``g0_kpa`` at the pile base.

    Normalisation: v_bar = v G0 / (su D), H_bar = H_b / (su D**2).
    """
    return _clay_hb(COWDEN_CLAY_HB, su_kpa, g0_kpa, diameter_m, embedded_length_m,
                    normalized_displacements)


def pisa_cowden_clay_mb(*, su_kpa: float, g0_kpa: float, diameter_m: float, embedded_length_m: float,
                        normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                        ) -> PisaSpring:
    """Cowden PISA base moment spring; ``su_kpa`` and ``g0_kpa`` at the pile base.

    Normalisation: psi = theta G0 / su, M_bar = M_b / (su D**3).
    """
    return _clay_mb(COWDEN_CLAY_MB, su_kpa, g0_kpa, diameter_m, embedded_length_m,
                    normalized_displacements)


def pisa_bothkennar_clay_mt(*, depth_m: float, su_kpa: float, g0_kpa: float, diameter_m: float,
                            normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                            ) -> PisaSpring:
    """Bothkennar PISA distributed moment spring; normalisation as Cowden."""
    return _clay_mt(BOTHKENNAR_CLAY_MT, "Bothkennar", depth_m, su_kpa, g0_kpa, diameter_m,
                    normalized_displacements)


def pisa_bothkennar_clay_hb(*, su_kpa: float, g0_kpa: float, diameter_m: float, embedded_length_m: float,
                            normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                            ) -> PisaSpring:
    """Bothkennar PISA base shear spring; su and G0 at the pile base."""
    return _clay_hb(BOTHKENNAR_CLAY_HB, su_kpa, g0_kpa, diameter_m, embedded_length_m,
                    normalized_displacements)


def pisa_bothkennar_clay_mb(*, su_kpa: float, g0_kpa: float, diameter_m: float, embedded_length_m: float,
                            normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                            ) -> PisaSpring:
    """Bothkennar PISA base moment spring; su and G0 at the pile base."""
    return _clay_mb(BOTHKENNAR_CLAY_MB, su_kpa, g0_kpa, diameter_m, embedded_length_m,
                    normalized_displacements)


def pisa_dunkirk_sand_mt(*, depth_m: float, sigma_v_kpa: float, relative_density: float,
                         g0_kpa: float, p_kn_per_m: float, diameter_m: float,
                         embedded_length_m: float,
                         normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                         ) -> PisaSpring:
    """General Dunkirk Sand Model distributed moment spring at one depth.

    Normalisation: psi = theta G0 / sigma'_v, m_bar = m / (|p| D), where
    ``p_kn_per_m`` is the distributed lateral load acting at the same depth
    (from the p-y spring). The moment spring therefore changes with the
    lateral load. A solver must update it in each iteration. Zero load gives zero moment.
    """
    sig, g0, d = _positive(sigma_v_kpa, "sigma_v_kpa"), _positive(g0_kpa, "g0_kpa"), _positive(diameter_m, "diameter_m")
    length = _positive(embedded_length_m, "embedded_length_m")
    z = _depth(depth_m, length)
    dr = _dunkirk_density(relative_density, length / d)
    if isinstance(p_kn_per_m, bool) or not isinstance(p_kn_per_m, (int, float)):
        raise ValueError("p_kn_per_m must be a finite number")
    p = abs(validate.finite("p_kn_per_m", p_kn_per_m))
    c = DUNKIRK_SAND_MT
    k = c["k_m1"] + c["k_m2"] * z / d
    m_u = c["m_u1"] + (c["m_u2_0"] + c["m_u2_dr"] * dr) * z / length
    if k <= 0 or m_u <= 0:
        raise ValueError(f"not established: GDSM m-theta gives k={k:.4g}, m_u={m_u:.4g} at z/L={z / length:.4g}")
    return _spring("distributed_moment", m_u / k, c["n_m"], k, m_u, sig / g0, p * d,
                   normalized_displacements, f"z/L={z / length:.4g}")


def pisa_dunkirk_sand_hb(*, sigma_v_kpa: float, relative_density: float, g0_kpa: float,
                         diameter_m: float, embedded_length_m: float,
                         normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                         ) -> PisaSpring:
    """General Dunkirk Sand Model base shear spring; stress and G0 at the base.

    Normalisation: v_bar = v G0 / (sigma'_v D), H_bar = H_b / (sigma'_v D**2).
    """
    sig, g0, d = _positive(sigma_v_kpa, "sigma_v_kpa"), _positive(g0_kpa, "g0_kpa"), _positive(diameter_m, "diameter_m")
    ld = _positive(embedded_length_m, "embedded_length_m") / d
    dr = _dunkirk_density(relative_density, ld)
    c = DUNKIRK_SAND_HB

    def term(name: str) -> float:
        return (c[f"{name}1_0"] + c[f"{name}1_dr"] * dr) + (c[f"{name}2_0"] + c[f"{name}2_dr"] * dr) * ld

    return _spring("base_shear", term("v_hu"), term("n_h"), term("k_h"), term("h_u"),
                   sig * d / g0, sig * d * d, normalized_displacements, f"L/D={ld:.4g}")


def pisa_dunkirk_sand_mb(*, sigma_v_kpa: float, relative_density: float, g0_kpa: float,
                         diameter_m: float, embedded_length_m: float,
                         normalized_displacements: Sequence[float] = DEFAULT_NORMALIZED_DISPLACEMENTS,
                         ) -> PisaSpring:
    """General Dunkirk Sand Model base moment spring; stress and G0 at the base.

    Normalisation: psi = theta G0 / sigma'_v, M_bar = M_b / (sigma'_v D**3).
    """
    sig, g0, d = _positive(sigma_v_kpa, "sigma_v_kpa"), _positive(g0_kpa, "g0_kpa"), _positive(diameter_m, "diameter_m")
    ld = _positive(embedded_length_m, "embedded_length_m") / d
    dr = _dunkirk_density(relative_density, ld)
    c = DUNKIRK_SAND_MB
    m_u = (c["m_u1_0"] + c["m_u1_dr"] * dr) + (c["m_u2_0"] + c["m_u2_dr"] * dr) * ld
    return _spring("base_moment", c["psi_u"], c["n_m_0"] + c["n_m_dr"] * dr,
                   c["k_m1"] + c["k_m2"] * ld, m_u, sig / g0, sig * d ** 3,
                   normalized_displacements, f"L/D={ld:.4g}")
