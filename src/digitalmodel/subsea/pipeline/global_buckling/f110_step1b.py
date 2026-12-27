# ABOUTME: DNV-RP-F110 (October 2007) Sec. 6.3.3 Step 1b: imperfection-triggered lateral buckling (#7299).
# ABOUTME: Hobbs infinite-mode capacity, imperfection radius, radius capacity and the Eq. (9) check.
"""Global lateral buckling activated by imperfection, DNV-RP-F110 (October 2007).

Sec. 6.3.3, p. 25 (after Hobbs, 1984), and p. 26:

- Eq. (11): ``Lbar = [(EI)^3 / ((fL_LB)^2 E As)]^0.125``
- Eq. (10): ``S_inf = 2.29 EI / Lbar^2``, the Hobbs infinite-mode capacity
- Eq. (13): ``R_inf = 2.41 (D - t) sqrt(E t / fL_LB)``, the related imperfection radius
- Eq. (14): ``S_LB = fL_LB R_LB`` for an expected lower bound radius R_LB
- Eq. (9): no buckling when ``S(op) < S_inf(100 yr)`` and ``S(des) < S_inf(1 yr)``

Effective axial forces are entered as compressive magnitudes (positive in
compression), since Eq. (9) compares them directly with the positive capacity
S_inf. fL_LB is the lower bound lateral pipe-soil resistance [N/m], a
caller input: no soil value is held here. Its reduction by hydrodynamic lift
and drag, Eq. (12), is not applied: as printed it subtracts F_D/w
(dimensionless) from a force per unit length, so its grouping is not
established. The caller passes fL_LB already reduced for the return period.
"""

from __future__ import annotations

import math
from typing import Any

SOURCE = "DNV-RP-F110 (October 2007) Sec. 6.3.3"
NOT_ESTABLISHED = "not established"
_GAPS = (
    f"{NOT_ESTABLISHED}: Eq. (12) reduction of fL_LB for hydrodynamic lift and drag; "
    "the printed grouping is dimensionally inconsistent, so fL_LB is a caller input",
    "not made here: the Maybe Buckling limits of Figure 6-6 (capacity times k_mb, an "
    "engineering-judgement factor 'in the order of 1.5', p. 26) and the radius checks "
    "R(op) > R_inf and S(op) < S(R)",
)


def _positive(name: str, value: float) -> float:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value <= 0):
        raise ValueError(f"{name} must be a finite number > 0, got {value!r}")
    return float(value)


def hobbs_infinite_capacity(
    *,
    bending_stiffness_nm2: float,
    e_modulus_pa: float,
    steel_area_m2: float,
    lateral_resistance_lb_n_per_m: float,
) -> dict[str, Any]:
    """Buckle length Lbar [m] (Eq. 11) and capacity S_inf [N] (Eq. 10), F110 p. 25."""
    ei = _positive("bending_stiffness_nm2", bending_stiffness_nm2)
    e = _positive("e_modulus_pa", e_modulus_pa)
    area = _positive("steel_area_m2", steel_area_m2)
    f = _positive("lateral_resistance_lb_n_per_m", lateral_resistance_lb_n_per_m)
    length = (ei**3 / (f**2 * e * area)) ** 0.125
    return {"buckle_length_m": length, "capacity_n": 2.29 * ei / length**2,
            "source": f"{SOURCE}, p. 25, Eq. (10) and Eq. (11)"}


def imperfection_radius(
    *,
    outer_diameter_m: float,
    wall_thickness_m: float,
    e_modulus_pa: float,
    lateral_resistance_lb_n_per_m: float,
) -> dict[str, Any]:
    """Imperfection radius R_inf [m] related to the Hobbs capacity, Eq. (13), F110 p. 25.

    F110 requires this radius to be less than the expected minimum radius of
    the laid pipeline; otherwise :func:`radius_capacity` is used.
    """
    d = _positive("outer_diameter_m", outer_diameter_m)
    t = _positive("wall_thickness_m", wall_thickness_m)
    if 2 * t >= d:
        raise ValueError(f"wall_thickness_m {t} must be less than half of {d} m")
    e = _positive("e_modulus_pa", e_modulus_pa)
    f = _positive("lateral_resistance_lb_n_per_m", lateral_resistance_lb_n_per_m)
    return {"radius_m": 2.41 * (d - t) * math.sqrt(e * t / f),
            "source": f"{SOURCE}, p. 25, Eq. (13)"}


def radius_capacity(
    *, lateral_resistance_lb_n_per_m: float, lower_bound_radius_m: float,
) -> dict[str, Any]:
    """Lower bound capacity S_LB = fL_LB R_LB [N] at an expected radius, Eq. (14), F110 p. 26."""
    f = _positive("lateral_resistance_lb_n_per_m", lateral_resistance_lb_n_per_m)
    r = _positive("lower_bound_radius_m", lower_bound_radius_m)
    return {"capacity_n": f * r, "source": f"{SOURCE}, p. 26, Eq. (14)"}


def no_buckling_check(
    *, s_op_n: float, s_des_n: float, s_inf_100yr_n: float, s_inf_1yr_n: float,
) -> dict[str, Any]:
    """Eq. (9), F110 p. 25: S(op) < S_inf(100 yr) and S(des) < S_inf(1 yr).

    S(op) and S(des) are the operational and design effective axial forces of
    F110 Eq. (7), compression positive; the capacities come from
    :func:`hobbs_infinite_capacity` with fL_LB for the 100-year and 1-year
    conditions. Failing Eq. (9) does not mean the pipe buckles; it leaves the
    Maybe Buckling and Buckling branches of Figure 6-6, which are not made here.
    """
    for name, value in (("s_op_n", s_op_n), ("s_des_n", s_des_n)):
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{name} must be a finite number, got {value!r}")
    cap_100 = _positive("s_inf_100yr_n", s_inf_100yr_n)
    cap_1 = _positive("s_inf_1yr_n", s_inf_1yr_n)
    operating_ok = s_op_n < cap_100
    design_ok = s_des_n < cap_1
    return {"operating_ok": operating_ok, "design_ok": design_ok,
            "no_buckling": operating_ok and design_ok,
            "operating_ratio": s_op_n / cap_100, "design_ratio": s_des_n / cap_1,
            "source": f"{SOURCE}, p. 25, Eq. (9)", "gaps": list(_GAPS)}
