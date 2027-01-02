"""DNV-ST-F101 extended pressure checks — collapse, propagating buckle, combined loading.

WRK-355: Pipeline and flexibles module — pressure containment checks.

Implements:
- Characteristic collapse pressure (Section 5.4.4)
- External collapse check
- Propagating buckle pressure and check (Section 5.4.6)
- Combined loading check (Section 5.4.3)

All pressures in MPa; all dimensions in metres (SI throughout).
"""
from __future__ import annotations

import math
import numbers

from digitalmodel.common import validate as _v
from digitalmodel.code_checks.dnv_os_f101 import (
    MINIMUM_OVALITY,
    PROPAGATION_D_OVER_T_RANGE,
    local_buckling_lcc,
    plastic_axial_capacity,
    plastic_moment_capacity,
    propagation_d_over_t_in_range,
    propagation_pressure,
)
from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    ALPHA_U,
    GAMMA_SC_BUCKLING,
    GAMMA_M,
    MATERIAL_LIBRARY,
    PipeMaterial,
    _E_STEEL,
    _NU_STEEL,
    _RHO_SW,
    _validate_safety_class,
    api_water_pressure,
)
from digitalmodel.common.limits import within_limit


# DNV-ST-F101 (2021), System collapse: qualification remains unavailable.
# These omissions apply even when the legacy numerical utilization passes.
_COLLAPSE_NOT_EVALUATED = (
    "fabrication_factor",
    "strength_derating",
    "ovality_and_thickness_basis",
    "design_criterion_and_factors",
)


# D/t range of the load-controlled criterion, DNV-OS-F101 (October 2013)
# Sec. 5 D607 (#6369): refused below, flagged above.
_DT_MIN_COMBINED = 15.0
_DT_MAX_COMBINED = 45.0


# ---------------------------------------------------------------------------
# DNV-ST-F101: collapse pressure (characteristic)
# ---------------------------------------------------------------------------

def dnv_collapse_pressure(
    D: float,
    t: float,
    mat: PipeMaterial,
    f_0: float = 0.005,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
    *,
    alpha_fab: float = 1.0,
    temp_derating: float = 0.0,
) -> float:
    """Solve the existing DNV-type collapse interaction equation.

    Public equation source: EPRG, Deeper, Longer and Thicker: Challenges
    for the Design of Subsea Pipelines (June 2022), section 3.1, Eq. (3):
    https://www.eprg.net/docs/EPRG_Position_Paper_2022.pdf#page=7
    Component coefficients and powers: TU Delft, Local Buckling and
    Collapse of Thick Walled pipe (2016), Eqs. (3.9), (3.10):
    https://repository.tudelft.nl/file/File_09e16762-ff32-49eb-bff8-85cffa889063

    The plastic term uses f_y = (SMYS - temp_derating) * alpha_U
    (DNV-OS-F101, October 2013, Sec. 5 C302, Eq. 5.4; Table 5-4,
    alpha_U = ``ALPHA_U`` = 0.96) and the fabrication factor alpha_fab
    (Sec. 5 D402, Eq. 5.13; Table 5-5; default 1.0, seamless), the basis of
    the burst and propagating-buckle routes. SMYS was used before #5792 and
    overstated p_c (3.1 % for D 0.3239 m, t 0.0159 m, X65). Legacy ovality
    and elastic-property defaults are assumed, based on previous experience;
    they are not qualified project inputs. ``f_0`` is used as given,
    including zero; the 0.005 floor (Eq. 5.14) is applied by
    ``dnv_external_collapse_check``. The DNV-OS-F101 clause, equation and
    table numbers above and below are checked against the official October
    2013 PDF (rules.dnv.com); the EPRG and TU Delft equation numbers are
    not part of that check.
    This function alone leaves compliance with
    DNV-ST-F101 (2021), System collapse, NOT_EVALUATED.

    Solved numerically from the cubic interaction equation (Sec. 5 D402,
    Eq. 5.11)::

        (p_c - p_el) * (p_c^2 - p_p^2) = p_c * p_el * p_p * f_0 * (D/t)

    where::
        p_el = 2 * E * (t/D)^3 / (1 - nu^2)      (Eq. 5.12)
        p_p  = f_y * alpha_fab * 2 * t / D       (Eq. 5.13)

    Args:
        D:    Outside diameter [m].
        t:    Wall thickness [m].
        mat:  Pipeline material (SMYS used through f_y).
        f_0:  Initial ovality (D_max - D_min)/D. Default 0.005.
        E:    Young's modulus [MPa]. Default 207000 MPa.
        nu:   Poisson's ratio, -1 < nu <= 0.5. Default 0.3.
        alpha_fab:     Fabrication factor (Table 5-5). Default 1.0.
        temp_derating: Yield strength temperature de-rating f_y,temp [MPa].
                       Default 0; must be >= 0.

    Returns:
        Characteristic collapse pressure p_c [MPa].

    Raises:
        TypeError: An input is not a real scalar (bool, None, text).
        ValueError: Inputs are nonfinite or outside the mathematical domain.
    """
    # Issue #6384: booleans, None and text are refused (TypeError), as in
    # api_external_collapse_check; NaN and inf raise ValueError.
    D = _v.positive("D", D)
    t = _v.positive("t", t)
    smys = _v.positive("SMYS", mat.SMYS)
    E = _v.positive("E", E)
    # Isotropic range of api_elastic_collapse_pressure; only nu**2 enters p_el.
    nu = _v.in_range("nu", nu, -1.0, 0.5, low_inclusive=False)
    f_0 = _v.non_negative("f_0", f_0)
    alpha_fab = _v.finite("alpha_fab", alpha_fab)
    # A negative de-rating would raise f_y above SMYS alpha_U (as dnv_burst_resistance).
    temp_derating = _v.non_negative("temp_derating", temp_derating)
    if not t < D / 2.0:
        raise ValueError("Collapse geometry requires D > 0 and 0 < t < D/2")
    f_y = (smys - temp_derating) * ALPHA_U
    if not 0.0 < alpha_fab <= 1.0 or f_y <= 0.0:
        raise ValueError("Collapse requires 0 < alpha_fab <= 1 and SMYS > temp_derating")

    # Component definitions: TU Delft (2016), Eqs. (3.9), (3.10), cited above.
    p_el = 2.0 * E * (t / D) ** 3 / (1.0 - nu ** 2)
    p_p = f_y * alpha_fab * 2.0 * t / D
    coeff = p_el * p_p * f_0 * (D / t)

    if f_0 == 0.0 or coeff == 0.0:
        return min(p_el, p_p)

    def _g(pc: float) -> float:
        return (pc - p_el) * (pc ** 2 - p_p ** 2) - pc * coeff

    # EPRG (2022), Eq. (3): g(0)>0 and g(min(p_el,p_p))<0 for f_0>0.
    # On this interval (p_el-p)*(p_p**2-p**2)/p decreases strictly,
    # so it contains exactly one root. Larger roots are not collapse onset.
    lo, hi = 0.0, min(p_el, p_p)
    # Numerical budget only: 64 halvings reduce the original bracket by 2**-64,
    # beyond binary64's 53-bit significand. Stop sooner on rounded stagnation.
    for _ in range(64):
        mid = (lo + hi) / 2.0
        if mid == lo or mid == hi:
            return mid
        if _g(mid) > 0:
            lo = mid
        else:
            hi = mid
    return (lo + hi) / 2.0


# ---------------------------------------------------------------------------
# DNV-ST-F101: external collapse check
# ---------------------------------------------------------------------------

def dnv_external_collapse_check(
    depth: float,
    D: float,
    t: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    f_0: float = 0.005,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
    rho_sw: float = _RHO_SW,
    *,
    alpha_fab: float = 1.0,
) -> dict[str, object]:
    """Screen external hydrostatic pressure using the legacy collapse model.

    ``pass`` reports the arithmetic criterion below only. Complete compliance
    with DNV-ST-F101 (2021), System collapse, is NOT_EVALUATED: fabrication,
    strength derating, geometry basis and design factors are not qualified.
    Defaults are assumed, based on previous experience; no standard-qualified
    ovality, elastic properties or seawater density is inferred from them.

    Criterion (DNV-OS-F101, October 2013, Sec. 5 D401, Eq. 5.10)::

        p_water <= p_c / (gamma_m * gamma_sc)

    gamma_sc is the other-limit-states row ``GAMMA_SC_BUCKLING`` (1.04, 1.14,
    1.26), not the pressure containment row. Before #5792 the check also
    divided by gamma_inc (1.1) and used the containment row, and p_c used
    SMYS in place of f_y. Internal pressure is taken as zero (empty pipe).
    Clause, equation and factor values are checked against the official
    October 2013 PDF (rules.dnv.com): Sec. 5 D401, Eq. 5.10; Table 5-2
    (gamma_m 1.15); Table 5-3, row "Other" (gamma_sc).

    ``t`` is used as supplied; for D401 pass the minimum wall t1 (the
    sizing workflow does). ``f_0`` below ``MINIMUM_OVALITY`` (0.005, the
    floor of ``code_checks.dnv_os_f101.collapse_pressure``) is raised to
    0.005 before p_c is solved; the value used is returned as ``f_0``.

    ``alpha_fab`` goes to :func:`dnv_collapse_pressure` (p_p, Sec. 5 D402,
    Eq. 5.13; before #6383 the check always used 1.0). Sec. 5 C307,
    Table 5-5 maximum values: 1.00 seamless, 0.93 UO, TRB and ERW, 0.85 UOE.
    Table 5-5 rows are forming routes. By Sec. 7 A401, HFW pipe is
    electric-resistance welded, so the ERW row (0.93) applies. SAWL pipe
    takes the row of its forming route (UO or TRB 0.93, UOE 0.85). SAWH is
    not named. For SAWH, and for a factor raised by documented heat treatment
    or external cold sizing (C307), the user supplies and documents the
    value. It is used as supplied and not checked against the forming route,
    so ``fabrication_factor`` stays in ``not_evaluated``.

    Args:
        depth:         Water depth [m].
        D:             Outside diameter [m].
        t:             Wall thickness [m].
        mat:           Pipeline material.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        f_0:           Initial ovality. Default 0.005; values below 0.005
                       are raised to 0.005.
        E:             Young's modulus [MPa]. Default 207000 MPa.
        nu:            Poisson's ratio, -1 < nu <= 0.5. Default 0.3.
        rho_sw:        Seawater density [kg/m3]. Default 1025 kg/m3.
        alpha_fab:     Fabrication factor, keyword only: a real number
                       (int, float or NumPy scalar; not bool) with
                       0 < alpha_fab <= 1. Default 1.0 (seamless).

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``p_water``, ``p_c``,
        ``p_allowable``, ``f_0`` (ovality used), ``alpha_fab`` (float used),
        ``standard_compliance`` and ``not_evaluated``.

    Raises:
        TypeError: An input is not a real scalar (bool, None, text).
        ValueError: If f_0 is not finite and nonnegative, alpha_fab is not a
            real number in (0, 1], or another input is invalid.
    """
    _validate_safety_class(safety_class)
    gsc = GAMMA_SC_BUCKLING[safety_class]
    f_0 = max(_v.non_negative("f_0", f_0), MINIMUM_OVALITY)
    if isinstance(alpha_fab, bool) or not isinstance(alpha_fab, numbers.Real):
        raise ValueError("alpha_fab must be a real number, not bool or text")
    alpha_fab = float(alpha_fab)
    if not 0.0 < alpha_fab <= 1.0:  # NaN and inf fail here too
        raise ValueError("alpha_fab must satisfy 0 < alpha_fab <= 1")

    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    p_c = dnv_collapse_pressure(
        D=D, t=t, mat=mat, f_0=f_0, E=E, nu=nu, alpha_fab=alpha_fab
    )
    p_allowable = p_c / (GAMMA_M * gsc)
    utilization = p_water / p_allowable if p_allowable > 0.0 else float("inf")

    return {
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "p_water": p_water,
        "p_c": p_c,
        "p_allowable": p_allowable,
        "f_0": f_0,
        "alpha_fab": alpha_fab,
        "standard_compliance": "NOT_EVALUATED",
        "not_evaluated": _COLLAPSE_NOT_EVALUATED,
    }


def dnv_collapse_required_wall(
    depth: float,
    D: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    t_fab: float = 0.0,
    t_corr: float = 0.0,
    f_0: float = 0.005,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
    rho_sw: float = _RHO_SW,
    *,
    alpha_fab: float = 1.0,
) -> dict[str, object]:
    """Smallest wall that meets :func:`dnv_external_collapse_check` (website #1006).

    Solves ``p_water = p_c(t1) / (gamma_m * gamma_sc)`` for t1 (DNV-OS-F101,
    October 2013, Sec. 5 D401, Eq. 5.10) by bisection on (0, D/2); p_c rises
    with t1, so the root is unique. The nominal wall is
    ``t1 + t_fab + t_corr``: pass ``t_corr = 0`` for a condition without
    corrosion (installation), and the fabrication tolerance as a length (a
    percentage tolerance is the caller's conversion). Inputs have the meaning
    and defaults of :func:`dnv_external_collapse_check`, whose
    ``NOT_EVALUATED`` qualification this result keeps. No rounding to a
    listed wall is done.

    Args:
        depth:  Water depth [m], finite and positive (no pressure, no wall).
        t_fab:  Fabrication tolerance [m], finite and nonnegative.
        t_corr: Corrosion allowance [m], finite and nonnegative.
        Other arguments as in :func:`dnv_external_collapse_check`.

    Returns:
        Dict with ``t1_required``, ``nominal_wall_required``, ``t_fab``,
        ``t_corr`` and the check result at ``t1_required`` (``utilization``,
        ``p_water``, ``p_c``, ``p_allowable``, ``f_0``, ``alpha_fab``,
        ``standard_compliance``, ``not_evaluated``).

    Raises:
        ValueError: depth is not positive, an allowance is negative, another
            input is invalid, or no wall below D/2 meets the criterion.
    """
    depth = _v.positive("depth", depth)
    t_fab = _v.non_negative("t_fab", t_fab)
    t_corr = _v.non_negative("t_corr", t_corr)
    D = _v.positive("D", D)

    def _check(t1: float) -> dict[str, object]:
        return dnv_external_collapse_check(
            depth, D, t1, mat, safety_class=safety_class, f_0=f_0, E=E, nu=nu,
            rho_sw=rho_sw, alpha_fab=alpha_fab,
        )

    lo, hi = 0.0, D / 2.0
    # Largest wall the collapse geometry accepts (t < D/2).
    top = _check(math.nextafter(hi, 0.0))
    if top["utilization"] > 1.0:
        raise ValueError(
            f"no wall below D/2 meets the collapse criterion at depth {depth:g} m: "
            f"p_water {top['p_water']:.6g} MPa exceeds p_allowable "
            f"{top['p_allowable']:.6g} MPa at t1 = D/2"
        )
    # 64 halvings reach binary64 resolution of (0, D/2); stop on stagnation.
    for _ in range(64):
        mid = 0.5 * (lo + hi)
        if mid == lo or mid == hi:
            break
        if _check(mid)["utilization"] > 1.0:
            lo = mid
        else:
            hi = mid
    result = _check(hi)
    result.update({
        "t1_required": hi,
        "nominal_wall_required": hi + t_fab + t_corr,
        "t_fab": t_fab,
        "t_corr": t_corr,
    })
    return result


# ---------------------------------------------------------------------------
# DNV-ST-F101: propagating buckle pressure and check
# ---------------------------------------------------------------------------

def dnv_propagating_buckle_pressure(
    D: float,
    t: float,
    mat: PipeMaterial,
) -> float:
    """Propagating buckle pressure, DNV-OS-F101 (October 2013) Sec. 5 D501, Eq. 5.16.

    p_pr = 35 * f_y * alpha_fab * (t/D)^2.5,  f_y = SMYS * alpha_U

    f_y is the characteristic yield strength of Eq. 5.4 without temperature
    de-rating, with alpha_U = ``ALPHA_U`` (0.96), the basis of
    ``dnv_burst_resistance`` and of ``code_checks.dnv_os_f101``,
    ``DnvStF101Strategy`` and ``RigidPipe``. SMYS was used before and
    overstated p_pr by 1 / 0.96. The material carries no fabrication route, so
    alpha_fab = 1.0 (seamless) is taken. Computed by the shared
    ``code_checks.dnv_os_f101.propagation_pressure``.

    Args:
        D:    Outside diameter [m].
        t:    Wall thickness [m].
        mat:  Pipeline material (SMYS used).

    Returns:
        Propagating buckle pressure p_pr [MPa].
    """
    return propagation_pressure(D, t, mat.SMYS * ALPHA_U, alpha_fab=1.0)


def dnv_propagating_buckle_check(
    depth: float,
    D: float,
    t: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    rho_sw: float = _RHO_SW,
) -> dict[str, object]:
    """Check external pressure against DNV-ST-F101 propagating buckle pressure.

    Criterion::

        p_water <= p_pr / (gamma_m * gamma_sc)

    DNV-OS-F101 (January 2000, amended October 2005) Sec. 5 D510, p. 39, and the
    2013 edition (Sec. 5 D501, Eqs. 5.15-5.16) state the criterion without the
    incidental-pressure factor; before #5704 this check also divided by
    GAMMA_INC (1.1).

    gamma_sc is the buckling row ("Other") of the 2000/2005 Table 5-5,
    ``GAMMA_SC_BUCKLING``: 1.04, 1.14 and 1.26 for low, normal and high. Before
    #5713 the pressure containment row (1.046, 1.138, 1.308) was used.
    Internal pressure is taken as zero (empty pipe).

    Args:
        depth:         Water depth [m].
        D:             Outside diameter [m].
        t:             Wall thickness [m].
        mat:           Pipeline material.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        rho_sw:        Seawater density [kg/m3]. Default 1025 kg/m3.

    Validity (issue #6356): DNV-OS-F101 (2013) Sec. 5 D500 states Eq. 5.16 for
    15 < D/t2 < 45, and its guidance has p_c > p_init > p_pr. The result
    carries ``D_over_t``, ``D_over_t_in_range``, the characteristic collapse
    pressure ``p_c`` (:func:`dnv_collapse_pressure`, f_0 0.005, alpha_fab 1.0,
    the same f_y basis) and ``p_pr_above_collapse`` (p_pr >= p_c). When either
    flag is raised, ``validity`` names it and the verdict rests on an
    extrapolated p_pr; otherwise ``validity`` is ``"in_range"``. Values and
    the verdict are unchanged by the flags.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``p_water``, ``p_pr``,
        ``p_pr_allowable``, ``arrestors_required``, ``D_over_t``,
        ``D_over_t_in_range``, ``p_c``, ``p_pr_above_collapse``, ``validity``.
    """
    _validate_safety_class(safety_class)
    gsc = GAMMA_SC_BUCKLING[safety_class]

    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    p_pr = dnv_propagating_buckle_pressure(D=D, t=t, mat=mat)
    p_pr_allowable = p_pr / (GAMMA_M * gsc)
    utilization = p_water / p_pr_allowable if p_pr_allowable > 0.0 else float("inf")
    check_passes = within_limit(utilization, 1.0)

    d_over_t = D / t
    in_range = propagation_d_over_t_in_range(D, t)
    p_c = dnv_collapse_pressure(D=D, t=t, mat=mat, f_0=MINIMUM_OVALITY)
    above_collapse = p_pr >= p_c
    notes = []
    if not in_range:
        low, high = PROPAGATION_D_OVER_T_RANGE
        notes.append(f"D/t2 = {d_over_t:.4g} outside {low:g} < D/t2 < {high:g} (Eq. 5.16)")
    if above_collapse:
        notes.append(f"p_pr = {p_pr:.6g} MPa >= p_c = {p_c:.6g} MPa (p_c > p_pr required)")

    return {
        "pass": check_passes,
        "utilization": utilization,
        "p_water": p_water,
        "p_pr": p_pr,
        "p_pr_allowable": p_pr_allowable,
        "arrestors_required": not check_passes,
        "D_over_t": d_over_t,
        "D_over_t_in_range": in_range,
        "p_c": p_c,
        "p_pr_above_collapse": above_collapse,
        "validity": "; ".join(notes) + "; p_pr extrapolated" if notes else "in_range",
    }


# ---------------------------------------------------------------------------
# DNV-ST-F101: combined loading check
# ---------------------------------------------------------------------------

def dnv_combined_loading_check(
    D: float,
    t: float,
    mat: PipeMaterial,
    M_Sd: float,
    S_Sd: float,
    p_li: float,
    p_e: float,
    safety_class: str = "normal",
    f_0: float = 0.005,
    *,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
) -> dict[str, object]:
    """Screen combined loading with the external-overpressure criterion.

    ``pass`` reports the arithmetic criterion below only. Standard compliance
    with DNV-ST-F101 (2021), Local buckling, is NOT_EVALUATED: the
    strain-hardening factor, temperature de-rating, fabrication factor and the
    t2 thickness basis are not qualified. Collapse defaults are assumed, based
    on previous experience; supply elastic properties explicitly to use the
    same input basis as the external-collapse screen.

    Criterion: the load-controlled form for external overpressure,
    DNV-OS-F101 (October 2013) Sec. 5 D607, Eq. 5.28 (capacities Eqs. 5.20
    and 5.21 of D605), evaluated by
    ``code_checks.dnv_os_f101.local_buckling_lcc`` (#6368)::

        UF = ( g |M_Sd| / M_p + (g S_Sd / S_p)^2 )^2
             + ( g (p_e - p_li) / p_c )^2  <= 1,     g = gamma_m gamma_SC

    gamma_m = ``GAMMA_M`` (1.15); gamma_SC is the other-limit-states row
    ``GAMMA_SC_BUCKLING`` (1.04, 1.14, 1.26), not the pressure-containment
    row. The plastic capacities use f_y = SMYS alpha_U (Sec. 5 C302,
    alpha_U = ``ALPHA_U`` = 0.96, no temperature de-rating) with alpha_c = 1::

        M_p = f_y [Pa] * (D - t)^2 * t
        S_p = f_y [Pa] * pi * (D - t) * t

    The DNV alpha_c is at least 1 when SMTS >= SMYS and D/t <= 60 (beta >= 0),
    so in the criterion's range alpha_c = 1 fails every cell the DNV form fails. ``utilization`` is UF itself, as in DNV, not its
    square root (before #6368 it was the root of a sum of three squares with
    unfactored pressure and SMYS capacities). ``p_li`` acts as p_min, the
    minimum internal pressure sustained with p_e.

    Refused (ValueError):

    * D/t below 15 (#6369): the criterion is stated for 15 <= D/t <= 45, and
      below D/t 3 the thin-wall M_p falls as t rises. ``d_over_t_in_range`` is
      False above 45, where the result is outside the criterion's range;
    * a load that is NaN, infinite or boolean, or a negative pressure (#6370);
    * net internal overpressure, p_li > p_e (#6371). That case is the
      internal-overpressure criterion (Sec. 5 D605, Eq. 5.19), not computed
      here.

    Args:
        D:             Outside diameter [m].
        t:             Wall thickness [m].
        mat:           Pipeline material (SMYS in MPa).
        M_Sd:          Design bending moment [N·m].
        S_Sd:          Design effective tension [N].
        p_li:          Internal pressure p_min [MPa], absolute; at most p_e.
        p_e:           External (hydrostatic) pressure [MPa], absolute.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        f_0:           Pipe ovality for collapse calculation. Default 0.005.
        E:             Young's modulus [MPa]; legacy assumed default.
        nu:            Poisson's ratio; legacy assumed default.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``M_p``, ``S_p``,
        ``p_c``, ``pressure_ratio``, ``d_over_t``, ``d_over_t_in_range``,
        ``standard_compliance`` and ``not_evaluated``.

    The D/t limits are judged to rounding: within 1e-9 relative of 15 or 45
    counts as on the limit (``common.limits.within_limit``).

    Raises:
        TypeError: ``f_0``, ``E`` or ``nu`` is not a real scalar (bool, None,
            text), from ``dnv_collapse_pressure`` (#6548).
        ValueError: For the refused cases above, or nonfinite or out-of-domain
            geometry, material, ovality or elastic properties.
    """
    _validate_safety_class(safety_class)
    gsc = GAMMA_SC_BUCKLING[safety_class]
    try:
        M_Sd = finite("M_Sd", M_Sd)
        S_Sd = finite("S_Sd", S_Sd)
        p_li = non_negative("p_li", p_li)
        p_e = non_negative("p_e", p_e)
        D = positive("D", D)
        t = positive("t", t)
    except TypeError as exc:  # bool, None, str: refused like a non-finite load
        raise ValueError(str(exc)) from exc
    if p_li > p_e:
        raise ValueError(
            f"net internal overpressure (p_li={p_li} > p_e={p_e} MPa) needs the "
            "internal-overpressure criterion (DNV-OS-F101 Sec. 5 D605, Eq. 5.19), "
            "not computed here"
        )
    d_over_t = D / t
    # Limits judged to rounding (within_limit, 1e-9 relative): an exact
    # 0.1065/0.0071 = 15 gives 14.999999999999998 in floats (#6369).
    if not within_limit(_DT_MIN_COMBINED, d_over_t):
        raise ValueError(
            f"D/t = {d_over_t:.10g} is below {_DT_MIN_COMBINED:g}, the lower limit of "
            "the load-controlled criterion; below D/t 3 the thin-wall M_p falls "
            "as the wall thickens"
        )

    p_c = dnv_collapse_pressure(D=D, t=t, mat=mat, f_0=f_0, E=E, nu=nu)
    pressure_ratio = (p_li - p_e) / p_c

    f_y = mat.SMYS * ALPHA_U
    M_p = plastic_moment_capacity(D, t, f_y * 1.0e6)
    S_p = plastic_axial_capacity(D, t, f_y * 1.0e6)
    utilization = local_buckling_lcc(
        M_Sd, S_Sd, p_li, p_e, M_p, S_p, p_c, gamma_m=GAMMA_M, gamma_sc=gsc,
    ).utilisation

    return {
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "M_p": M_p,
        "S_p": S_p,
        "p_c": p_c,
        "pressure_ratio": pressure_ratio,
        "d_over_t": d_over_t,
        "d_over_t_in_range": within_limit(d_over_t, _DT_MAX_COMBINED),
        "standard_compliance": "NOT_EVALUATED",
        "not_evaluated": _COLLAPSE_NOT_EVALUATED,
    }
