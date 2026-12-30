# ABOUTME: DNV-RP-F110 (October 2007) Sec. 6.3.3 Step 1b: imperfection-triggered lateral buckling (#7299).
# ABOUTME: Hobbs capacity, imperfection radius, radius capacity, Eq. (9) and the Figure 6-6 flow.
"""Global lateral buckling activated by imperfection, DNV-RP-F110 (October 2007).

Sec. 6.3.3, p. 25 (after Hobbs, 1984), and p. 26:

- Eq. (11): ``Lbar = [(EI)^3 / ((fL_LB)^2 E As)]^0.125``
- Eq. (10): ``S_inf = 2.29 EI / Lbar^2``, the Hobbs infinite-mode capacity
- Eq. (13): ``R_inf = 2.41 (D - t) sqrt(E t / fL_LB)``, the related imperfection radius
- Eq. (14): ``S_LB = fL_LB R_LB`` for an expected lower bound radius R_LB
- Assumed Eq. (9) screen only: compare S(op) with S_inf(100 yr) and
  S(des) with S_inf(1 yr). The radius check remains open.
- The Figure 6-6 flow in :func:`figure_6_6_outcome` is an assumed interpretation
  pending verification against the cited edition.

Axial forces are compression positive. Supply the lower bound lateral
pipe-soil resistance fL_LB [N/m] after any hydrodynamic reduction for the
return period. The grouping of Eq. (12) is not established here.
"""

from __future__ import annotations

import math
from typing import Any

SOURCE = "DNV-RP-F110 (October 2007) Sec. 6.3.3"
NOT_ESTABLISHED = "not established"
_GAPS = (
    "assumed pending verification: Eq. (7) force basis and Eq. (9) pairing of "
    "operation with 100 years and design with 1 year",
    f"assumed Eq. (12) hydrodynamic reduction: grouping {NOT_ESTABLISHED}, "
    "supply reduced fL_LB for each return period",
    "assumed pending verification: Figure 6-6 decision logic including k_mb "
    "scaling. Supply expected minimum radii and k_mb when required.",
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

    The assumed flow checks :func:`radius_capacity` if the expected minimum
    radius does not exceed this radius.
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
    """Compare compression-positive forces with infinite-mode capacities [N].

    The Eq. (7) force basis and Eq. (9) return-period pairing are assumed.
    ``eq9_pass`` reports only the two strict force comparisons. The overall
    ``no_buckling`` decision is undetermined without the radius checks in
    :func:`figure_6_6_outcome`.
    """
    for name, value in (("s_op_n", s_op_n), ("s_des_n", s_des_n)):
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{name} must be a finite number, got {value!r}")
    cap_100 = _positive("s_inf_100yr_n", s_inf_100yr_n)
    cap_1 = _positive("s_inf_1yr_n", s_inf_1yr_n)
    operating_ok = s_op_n < cap_100
    design_ok = s_des_n < cap_1
    return {"operating_ok": operating_ok, "design_ok": design_ok,
            "eq9_pass": operating_ok and design_ok, "no_buckling": None,
            "operating_ratio": s_op_n / cap_100, "design_ratio": s_des_n / cap_1,
            "source": f"{SOURCE}, p. 25, Eq. (9) (assumed pairing)", "gaps": list(_GAPS)}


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
    """Assumed interpretation of Figure 6-6, F110 p. 25, pending verification.

    ``entry`` is the Step 1a outcome: ``no_buckling``, ``maybe_buckling`` or
    ``buckling``. The No Buckling column checks, for the operating (100-year)
    and design (1-year) conditions together:

    1. ``S < S_inf`` (Eq. 9); failed: go to the Maybe Buckling column;
    2. ``R > R_inf`` (Eq. 13 radius); passed: No Buckling;
    3. ``S < S(R)`` (Eq. 14 capacity); passed: No Buckling, failed: Maybe column.

    The Maybe Buckling column makes the same three checks with every limit
    multiplied by ``k_mb``; a failed first or third check ends in Engineering
    Evaluation.
    ``buckling`` at entry stays Buckling. S values are effective axial forces,
    compression positive [N]; R values are radii [m]. ``k_mb`` is required
    only when the flow reaches the Maybe column. This model assumes a
    capacity multiplier of at least 1.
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
    source = f"{SOURCE}, p. 25, Figure 6-6 (assumed flow, k_mb p. 26)"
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
        raise ValueError("k_mb is required: the flow reaches the Maybe Buckling column")
    k = _positive("k_mb", k_mb)
    if k < 1.0:
        raise ValueError(f"k_mb must be >= 1 (an increase of the axial capacity), got {k_mb!r}")
    if column(k, "k_mb ") == "pass":
        return result("maybe_buckling")
    return result("engineering_evaluation")
