"""Undrained mudmat vertical capacity for su increasing linearly with depth (#7319).

``mudmat_bearing_capacity`` (``mudmat.py``) takes one constant su. This module
gives the vertical capacity of a skirted mudmat on clay with
``su(z) = su_base + kappa * z`` below base level, in the API RP 2GEO form::

    q_u = F (su_base Nc + kappa B'/4) K_c,   Q_d = q_u A'
    K_c = 1 + s_c + d_c - i_c
    x   = kappa B' / su_base
    F   = interpolation on roughness r between
          F_smooth = 1.372 + 0.07 x - sqrt((-0.128 + 0.07 x)^2 + 0.342^2)
          F_rough  = 2.56 + 0.457 x - sqrt((0.713 + 0.457 x)^2 + 1.38^2)
    s_c = (0.18 - 0.155 sqrt(x) + 0.021 x) (1 - 2 i_c) B'/L'
    d_c = 0.3 (su_above_base / su_2) arctan(D / B'),  su_2 = F (Nc su_base + kappa B'/4) / Nc
    i_c = 0.5 - 0.5 sqrt(1 - H / (A' su_base))

F is the curve fit of the Davis and Booker (1973) correction for a strength
gradient. Provenance: the equations and coefficients were read from the
open-source groundhog 0.15.0 (``shallowfoundations.capacity.verticalcapacity_undrained_api``,
GPL-3.0; equations only, no code copied), which cites API RP 2GEO (2011). The
API RP 2GEO and ISO 19901-4 clause locators are not established: the standards
could not be opened from this run. Agreement with groundhog is a
second-implementation check, not an independent validation.

Limits: skirted base (no overburden term), level base and seabed, x in [0, 10]
(the s_c fit range; groundhog clamps outside it, this module refuses), and H
within the base sliding resistance A' su_base. No partial factor is applied.
Units: m, kPa, kPa/m, kN.
"""

from __future__ import annotations

import math
from typing import Any

NOT_ESTABLISHED = "not established"
REFERENCE = (
    "API RP 2GEO (2011) undrained capacity for linearly increasing su, F after "
    "Davis and Booker (1973); equations as implemented in groundhog 0.15.0; "
    "clause locators not established"
)
_X_MAX = 10.0


def _number(name: str, value: Any, *, positive: bool = False) -> float:
    if isinstance(value, bool) or value is None:
        raise ValueError(f"{name} must be a number, got {value!r}")
    try:
        v = float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a number, got {value!r}") from exc
    if not math.isfinite(v) or v < 0 or (positive and v == 0):
        raise ValueError(f"{name} must be finite and {'> 0' if positive else '>= 0'}, got {value!r}")
    return v


def undrained_capacity_linear_su(
    *,
    effective_width_m: float,
    effective_length_m: float,
    su_base_kpa: float,
    su_gradient_kpa_per_m: float,
    su_above_base_kpa: float | None,
    base_depth_m: float = 0.0,
    roughness: float = 0.67,
    horizontal_load_kn: float = 0.0,
    bearing_capacity_factor: float = 5.14,
) -> dict[str, Any]:
    """Vertical capacity [kN] of a skirted mudmat on clay with linearly increasing su.

    ``effective_width_m`` and ``effective_length_m`` are B' <= L' after any
    eccentricity reduction. ``su_above_base_kpa`` is the average su between
    seabed and base level, used by the depth factor; it may be None only when
    ``base_depth_m`` is 0. A constant su (gradient 0) belongs to
    ``mudmat_bearing_capacity``.
    """
    b = _number("effective_width_m", effective_width_m, positive=True)
    length = _number("effective_length_m", effective_length_m, positive=True)
    su0 = _number("su_base_kpa", su_base_kpa, positive=True)
    kappa = _number("su_gradient_kpa_per_m", su_gradient_kpa_per_m, positive=True)
    depth = _number("base_depth_m", base_depth_m)
    r = _number("roughness", roughness)
    h = _number("horizontal_load_kn", horizontal_load_kn)
    nc = _number("bearing_capacity_factor", bearing_capacity_factor, positive=True)
    if r > 1.0:
        raise ValueError(f"roughness must be within [0, 1], got {roughness!r}")
    if b > length:
        raise ValueError("effective_width_m must be the shorter dimension (B' <= L')")
    if su_above_base_kpa is None:
        if depth > 0.0:
            raise ValueError("su_above_base_kpa is required when base_depth_m > 0")
        su_above = 0.0
    else:
        su_above = _number("su_above_base_kpa", su_above_base_kpa)

    x = kappa * b / su0
    if x > _X_MAX:
        raise ValueError(
            f"capacity {NOT_ESTABLISHED}: kappa B'/su_base = {x:.4g} is outside the "
            f"fit range [0, {_X_MAX:g}]")
    area = b * length
    if h > area * su0:
        raise ValueError(
            f"horizontal_load_kn {h:g} exceeds the base sliding resistance "
            f"A' su_base = {area * su0:g} kN: the base slides")

    f_smooth = 1.372 + 0.07 * x - math.sqrt((-0.128 + 0.07 * x) ** 2 + 0.342 ** 2)
    f_rough = 2.56 + 0.457 * x - math.sqrt((0.713 + 0.457 * x) ** 2 + 1.38 ** 2)
    f = f_smooth + r * (f_rough - f_smooth)
    i_c = 0.5 - 0.5 * math.sqrt(1.0 - h / (area * su0))
    s_c = (0.18 - 0.155 * math.sqrt(x) + 0.021 * x) * (1.0 - 2.0 * i_c) * (b / length)
    su_2 = f * (nc * su0 + 0.25 * kappa * b) / nc
    d_c = 0.3 * (su_above / su_2) * math.atan(depth / b)
    k_c = 1.0 + s_c + d_c - i_c
    q_u = f * (su0 * nc + 0.25 * kappa * b) * k_c
    return {
        "q_u_kpa": q_u,
        "vertical_capacity_kn": q_u * area,
        "F": f,
        "K_c": k_c,
        "s_c": s_c,
        "d_c": d_c,
        "i_c": i_c,
        "su_2_kpa": su_2,
        "kappa_b_over_su0": x,
        "reference": REFERENCE,
        "notes": ["skirted base, level seabed; no partial factor applied"],
    }
