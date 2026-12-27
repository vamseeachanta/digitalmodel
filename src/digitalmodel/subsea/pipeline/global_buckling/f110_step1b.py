# ABOUTME: DNV-RP-F110 (October 2007) Sec. 6.3.3 Step 1b: imperfection-triggered lateral buckling (#7299).
# ABOUTME: Hobbs capacity, imperfection radius, radius capacity, Eq. (9) and the Figure 6-6 flow.
"""Global lateral buckling activated by imperfection, DNV-RP-F110 (October 2007).

Sec. 6.3.3, p. 25 (after Hobbs, 1984), and p. 26:

- Eq. (11): ``Lbar = [(EI)^3 / ((fL_LB)^2 E As)]^0.125``
- Eq. (10): ``S_inf = 2.29 EI / Lbar^2``, the Hobbs infinite-mode capacity
- Eq. (13): ``R_inf = 2.41 (D - t) sqrt(E t / fL_LB)``, the related imperfection radius
- Eq. (14): ``S_LB = fL_LB R_LB`` for an expected lower bound radius R_LB
- Eq. (9): no buckling when ``S(op) < S_inf(100 yr)`` and ``S(des) < S_inf(1 yr)``
- Figure 6-6, p. 25: the design flow from the Step 1a outcome to No Buckling,
  Maybe Buckling (every limit times ``k_mb``, an engineering-judgement factor
  "in the order of 1.5", p. 26) or Engineering Evaluation, which the figure
  joins to Buckling with a dashed line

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
    "caller input: k_mb of Figure 6-6, set by engineering judgement and 'in the order "
    "of 1.5' (p. 26); no value is held here",
    "caller input: R(op) and R(des) of Figure 6-6, the expected minimum radius of the "
    "laid stretch (p. 25 text under Eq. 13); F110 gives no method for it",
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
    rest of Figure 6-6, made by :func:`figure_6_6_outcome`.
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


ENTRIES = ("no_buckling", "maybe_buckling", "buckling")


def _pair(check: str, op: float, op_limit: float, des: float, des_limit: float,
          below: bool) -> dict[str, Any]:
    """One diamond of Figure 6-6: both the operating and the design condition must hold."""
    def one(value: float, limit: float) -> dict[str, Any]:
        ok = value < limit if below else value > limit
        return {"value": value, "limit": limit, "passed": ok}
    o, d = one(op, op_limit), one(des, des_limit)
    return {"check": check, "operating": o, "design": d,
            "passed": o["passed"] and d["passed"]}


def figure_6_6_outcome(
    *,
    entry: str,
    s_op_n: float,
    s_des_n: float,
    s_inf_100yr_n: float,
    s_inf_1yr_n: float,
    r_op_m: float,
    r_des_m: float,
    r_inf_100yr_m: float,
    r_inf_1yr_m: float,
    s_r_100yr_n: float,
    s_r_1yr_n: float,
    k_mb: float | None = None,
) -> dict[str, Any]:
    """Design flow for imperfection-triggered global buckling, Figure 6-6, F110 p. 25.

    ``entry`` is the Step 1a outcome: ``no_buckling``, ``maybe_buckling`` or
    ``buckling``. The No Buckling column checks, for the operating (100-year)
    and design (1-year) conditions together:

    1. ``S < S_inf`` (Eq. 9); failed: go to the Maybe Buckling column;
    2. ``R > R_inf`` (Eq. 13 radius); passed: No Buckling;
    3. ``S < S(R)`` (Eq. 14 capacity); passed: No Buckling, failed: Maybe column.

    The Maybe Buckling column makes the same three checks with every limit
    multiplied by ``k_mb``; a failed first or third check ends in Engineering
    Evaluation, which the figure joins to Buckling with a dashed line.
    ``buckling`` at entry stays Buckling. S values are effective axial forces,
    compression positive [N]; R values are radii [m]. ``k_mb`` is required
    only when the flow reaches the Maybe column; it must be at least 1, since
    p. 26 calls it an increase of the axial capacity.
    """
    if entry not in ENTRIES:
        raise ValueError(f"entry must be one of {ENTRIES}, got {entry!r}")
    for name, value in (("s_op_n", s_op_n), ("s_des_n", s_des_n)):
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{name} must be a finite number, got {value!r}")
    caps = {name: _positive(name, value) for name, value in (
        ("s_inf_100yr_n", s_inf_100yr_n), ("s_inf_1yr_n", s_inf_1yr_n),
        ("r_op_m", r_op_m), ("r_des_m", r_des_m),
        ("r_inf_100yr_m", r_inf_100yr_m), ("r_inf_1yr_m", r_inf_1yr_m),
        ("s_r_100yr_n", s_r_100yr_n), ("s_r_1yr_n", s_r_1yr_n))}
    source = f"{SOURCE}, p. 25, Figure 6-6 (k_mb: p. 26)"
    path: list[dict[str, Any]] = []

    def result(outcome: str) -> dict[str, Any]:
        return {"outcome": outcome, "entry": entry, "k_mb": k_mb, "path": path,
                "source": source, "gaps": list(_GAPS)}

    if entry == "buckling":
        return result("buckling")

    def column(k: float, tag: str) -> str | None:
        """Run one column; return its outcome, or None to move to the Maybe column."""
        path.append(_pair(f"S < {tag}S_inf", s_op_n, k * caps["s_inf_100yr_n"],
                          s_des_n, k * caps["s_inf_1yr_n"], below=True))
        if not path[-1]["passed"]:
            return None
        path.append(_pair(f"R > {tag}R_inf", caps["r_op_m"], k * caps["r_inf_100yr_m"],
                          caps["r_des_m"], k * caps["r_inf_1yr_m"], below=False))
        if path[-1]["passed"]:
            return "pass"
        path.append(_pair(f"S < {tag}S(R)", s_op_n, k * caps["s_r_100yr_n"],
                          s_des_n, k * caps["s_r_1yr_n"], below=True))
        return "pass" if path[-1]["passed"] else None

    if entry == "no_buckling" and column(1.0, "") == "pass":
        return result("no_buckling")
    if k_mb is None:
        raise ValueError("k_mb is required: the flow reaches the Maybe Buckling column "
                         "(F110 p. 26: engineering judgement, in the order of 1.5)")
    k = _positive("k_mb", k_mb)
    if k < 1.0:
        raise ValueError(f"k_mb must be >= 1 (an increase of the axial capacity), got {k_mb!r}")
    if column(k, "k_mb ") == "pass":
        return result("maybe_buckling")
    return result("engineering_evaluation")
