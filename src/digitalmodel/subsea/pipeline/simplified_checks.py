# ABOUTME: Simplified submarine pipeline screening checks with partial safety factors.
# ABOUTME: Covers burst pressure, local buckling, von Mises stress, and buckle arrest.
"""Simplified submarine pipeline screening checks.

The functions cover topics of DNV OS-F101 (2013) Section 5, but the burst and
combined-loading expressions are simplifications that do NOT reproduce the
equations of that standard, and the default factors have not been checked
against it (assetutilities #192). A utilization from this module is a screening number:
engineering acceptance is not evaluated, and a value below 1.0 does not show
compliance with any code.

  - Pressure containment (burst): topic of Section 5 D200, simplified. The
    standard's resistance is D202, Eq. 5.8, and its criterion D201, Eq. 5.6.
  - Local buckling combined loading: topic of Section 5 D600, simplified. The
    standard's load-controlled criterion for internal overpressure is D605,
    Eq. 5.19; external overpressure is D607.
  - Von Mises equivalent stress: plane-stress definition
  - Buckle arrest: topic of Section 5 D502 (buckle arrestor); see the unit
    warning there

Earlier revisions named D300 (local buckling, general), D500 (propagation
buckling) and D800 (fatigue) for these routines; those clauses cover other
checks. Clause titles and equation numbers above were read from the October
2013 edition. Implementations checked against that edition:

  - burst resistance: :func:`digitalmodel.subsea.pipeline.pipeline_pressure.dnv_burst_resistance`
    and :func:`digitalmodel.code_checks.dnv_os_f101.pressure_containment_resistance`
  - containment criterion: :func:`digitalmodel.subsea.pipeline.pipeline_pressure.dnv_pressure_containment_check`
  - combined loading: :func:`digitalmodel.code_checks.dnv_os_f101.local_buckling_lcc`
    with alpha_c (Eq. 5.22) and alpha_p applied to the capacities

``tests/subsea/pipeline/test_simplified_checks_vs_f101.py`` works one case of
each by hand and shows how far the simplified numbers sit from the standard.

All stress values are in Pa, pressure in Pa, dimensions in metres. Diameters,
wall thicknesses, strengths and factors must be positive and finite; other
values raise ValueError.
"""

import math
from fractions import Fraction

from digitalmodel.common import _screening as _checks
from digitalmodel.common._screening import at_limit, decimal_fraction

# ---------------------------------------------------------------------------
# Material strengths are caller inputs (assetutilities #225).
# Every function takes f_y / f_u [Pa] explicitly; take them from your project's
# materials table. The former MATERIAL_GRADES dict is deprecated (see
# __getattr__ at the end of this module) and will be removed in 0.3.0.
# ---------------------------------------------------------------------------

# Default partial safety factors used when not supplied by the caller.
_DEFAULT_GAMMA_M = 1.15  # material resistance factor (normal)
_DEFAULT_GAMMA_SCPC = 1.05  # safety-class factor for pressure containment (medium)
_DEFAULT_ALPHA_FAB = 0.85  # fabrication factor for seam-welded pipe
_DEFAULT_ALPHA_U = 0.96  # material strength factor (supplementary requirement U)


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------


def _require_positive(**values: float) -> None:
    """Reject inputs outside the physical domain, including NaN and infinity."""
    for name, value in values.items():
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be positive and finite, got {value}")


def _require_pipe(D, t, **values):
    _require_positive(D=D, t=t, **values)
    if 2 * float(t) >= float(D):
        raise ValueError("t must be less than D/2")


def _characteristic_strength(f_y: float, f_u: float, alpha_U: float) -> Fraction:
    """Return the characteristic flow stress for pressure containment.

    f_cb = min(f_y * alpha_U, f_u * alpha_U / 1.15)
    """
    return decimal_fraction(alpha_U) * min(
        decimal_fraction(f_y), decimal_fraction(f_u) / Fraction(115, 100)
    )


def _burst_capacity(D, t, f_y, f_u, alpha_U, alpha_fab) -> Fraction:
    """Keep the unrounded resistance for the subsequent pressure comparison."""
    _require_pipe(D=D, t=t, f_y=f_y, f_u=f_u, alpha_U=alpha_U, alpha_fab=alpha_fab)
    f_cb = _characteristic_strength(f_y, f_u, alpha_U)
    return (
        2
        * decimal_fraction(t)
        * f_cb
        * decimal_fraction(alpha_fab)
        / decimal_fraction(D)
    )


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------


def burst_pressure_capacity(
    D: float,
    t: float,
    f_y: float,
    f_u: float,
    alpha_U: float = _DEFAULT_ALPHA_U,
    alpha_fab: float = _DEFAULT_ALPHA_FAB,
) -> float:
    """Simplified burst pressure capacity (not the DNV OS-F101 equation).

    P_b = (2 * t / D) * f_cb * alpha_fab

    Args:
        D: Outer diameter [m].
        t: Nominal wall thickness [m].
        f_y: Specified minimum yield strength [Pa].
        f_u: Specified minimum tensile strength (SMTS) [Pa].
        alpha_U: Material strength factor, dimensionless (default 0.96).
        alpha_fab: Fabrication factor, dimensionless (default 0.85,
            seam-welded pipe).

    Returns:
        Burst pressure capacity P_b [Pa]; (m / m) * Pa.

    Reference: derived here as above, a thin-wall hoop-stress screening
    expression with f_cb = min(f_y * alpha_U, f_u * alpha_U / 1.15); not the
    DNV-OS-F101 (2013) burst equation, and the factors have not been checked
    against it (assetutilities #192).

    DNV-OS-F101 (October 2013) Sec. 5 D202, Eq. 5.8 uses
    p_b = 2 t / (D - t) * f_cb * 2 / sqrt(3) and carries no alpha_fab.
    For the same inputs this function returns that value times
    alpha_fab * (D - t) / D * sqrt(3) / 2 (0.707 for the defaults at
    D/t = 25). Use ``pipeline_pressure.dnv_burst_resistance`` for the
    standard's resistance.
    """
    return float(_burst_capacity(D, t, f_y, f_u, alpha_U, alpha_fab))


def pressure_containment_check(
    P_li: float,
    D: float,
    t: float,
    f_y: float,
    f_u: float,
    gamma_m: float = _DEFAULT_GAMMA_M,
    gamma_SCPC: float = _DEFAULT_GAMMA_SCPC,
    alpha_U: float = _DEFAULT_ALPHA_U,
    alpha_fab: float = _DEFAULT_ALPHA_FAB,
) -> float:
    """Pressure containment (burst) utilization on the simplified capacity.

    Returned utilization = P_li * gamma_m * gamma_SCPC / P_b

    A value <= 1.0 passes this screening check only; see the module docstring.

    Args:
        P_li: Local incidental pressure [Pa], zero or more and finite
            (assetutilities #329).
        D: Outer diameter [m].
        t: Wall thickness [m].
        f_y: Yield strength [Pa].
        f_u: SMTS [Pa].
        gamma_m: Material resistance factor, dimensionless.
        gamma_SCPC: Safety-class resistance factor for pressure containment,
            dimensionless.
        alpha_U: Material strength factor, dimensionless.
        alpha_fab: Fabrication factor, dimensionless.

    Returns:
        Utilization ratio (dimensionless). >1.0 indicates overstress.

    Reference: derived here as P_li / (P_b / (gamma_m * gamma_SCPC)) on the
    simplified capacity of :func:`burst_pressure_capacity` (Pa / Pa). It is
    a screening number, not the DNV-OS-F101 (2013) pressure containment
    check; the default factors have not been checked against that standard
    (assetutilities #192).

    The standard's criterion is Sec. 5 D201, Eq. 5.6, first term:
    p_li - p_e <= p_b(t1) / (gamma_m * gamma_SC,PC), with p_b from Eq. 5.8.
    This screen gives no credit for external pressure and uses the
    simplified capacity. Use ``pipeline_pressure.dnv_pressure_containment_check``
    for the standard's criterion.
    """
    _checks.require_non_negative("P_li", P_li)
    _require_positive(gamma_m=gamma_m, gamma_SCPC=gamma_SCPC)
    capacity = _burst_capacity(D, t, f_y, f_u, alpha_U, alpha_fab)
    demand = (
        decimal_fraction(P_li)
        * decimal_fraction(gamma_m)
        * decimal_fraction(gamma_SCPC)
    )
    return at_limit(demand / capacity)


def local_buckling_combined_loading(
    D: float,
    t: float,
    f_y: float,
    M: float,
    S: float,
    delta_p: float,
    gamma_m: float = _DEFAULT_GAMMA_M,
    gamma_SC: float = 1.138,
) -> float:
    """Local buckling utilization under combined bending, pressure, and tension.

    Simplified interaction, not the DNV OS-F101 combined loading equation:
        U = (M / M_c)^2 + (delta_p / p_c) + (|S| / S_c)

    where the safety factors reduce each thin-wall resistance:
        M_c  = (pi/4) * D^2 * t * f_y / (gamma_m * gamma_SC)  (bending)
        p_c  = 2 * f_y * t / (D * gamma_m * gamma_SC)         (pressure, hoop yield)
        S_c  = pi * D * t * f_y / (gamma_m * gamma_SC)        (axial)

    Net external pressure is outside this screen. Subtracting it could
    hide overload, and the expression has no external collapse term.

    Args:
        D: Outer diameter [m].
        t: Wall thickness [m].
        f_y: Yield strength [Pa].
        M: Applied bending moment [N·m].
        S: Applied effective axial force [N]. Only its magnitude is used.
        delta_p: Net internal overpressure (pi - pe) [Pa], zero or more.
        gamma_m: Material resistance factor, dimensionless.
        gamma_SC: Safety-class resistance factor for local buckling,
            dimensionless.

    Returns:
        Combined utilization ratio (dimensionless). >1.0 fails this screening check.

    Reference: derived here, the thin-wall resistances above (m² * m * Pa =
    N·m, Pa, m * m * Pa = N) in a simplified interaction; not the
    DNV-OS-F101 (2013) combined loading equation (assetutilities #192).

    The standard's load-controlled criterion for internal overpressure is
    Sec. 5 D605, Eq. 5.19. It squares the sum of the moment term and the
    squared axial term, adds the squared pressure term, uses the plastic
    capacities S_p = f_y pi (D - t) t and M_p = f_y (D - t)^2 t, the flow
    stress parameter alpha_c (Eq. 5.22) and the pressure factor alpha_p,
    and applies only where 15 <= D/t2 <= 45, p_i > p_e and
    |S_Sd| / S_p < 0.4. The worked case in
    ``tests/subsea/pipeline/test_simplified_checks_vs_f101.py`` gives 1.003
    here and 0.437 from Eq. 5.19. Use ``code_checks.dnv_os_f101.local_buckling_lcc``
    for the standard's criterion.
    """
    _checks.require_finite("M", M)
    _checks.require_finite("S", S)
    _checks.require_finite("delta_p", delta_p)
    if delta_p < 0:
        raise ValueError(
            f"delta_p must be non-negative, got {delta_p!r}. "
            "Net external pressure requires a separate collapse check."
        )
    _require_pipe(D=D, t=t, f_y=f_y, gamma_m=gamma_m, gamma_SC=gamma_SC)
    # Carry the shared resistance and all three load terms through the
    # addition before converting the utilization to a float.
    diameter = decimal_fraction(D)
    resistance = (
        decimal_fraction(t)
        * decimal_fraction(f_y)
        / (decimal_fraction(gamma_m) * decimal_fraction(gamma_SC))
    )
    S_c = decimal_fraction(math.pi) * diameter * resistance
    M_c = S_c * diameter / 4
    p_c = 2 * resistance / diameter
    term_M = (decimal_fraction(M) / M_c) ** 2
    term_p = decimal_fraction(delta_p) / p_c
    term_S = abs(decimal_fraction(S)) / S_c
    return at_limit(term_M + term_p + term_S)


def von_mises_equivalent_stress(
    sigma_l: float,
    sigma_h: float,
    tau: float,
) -> float:
    """Von Mises equivalent stress for plane stress.

    sigma_eq = sqrt(sigma_l^2 - sigma_l * sigma_h + sigma_h^2 + 3 * tau^2)

    Args:
        sigma_l: Longitudinal (axial) stress component [Pa].
        sigma_h: Hoop (circumferential) stress component [Pa].
        tau: Shear stress component [Pa].

    Returns:
        Von Mises equivalent stress [Pa]. Always non-negative.

    Reference: derived here, the von Mises (maximum distortion energy)
    criterion for plane stress with the radial stress taken as zero.
    """
    sigma_l = _checks.require_finite("sigma_l", sigma_l)
    sigma_h = _checks.require_finite("sigma_h", sigma_h)
    tau = _checks.require_finite("tau", tau)
    return math.sqrt(sigma_l**2 - sigma_l * sigma_h + sigma_h**2 + 3.0 * tau**2)


def buckle_arrest_capacity(
    D: float,
    t: float,
    f_y: float,
    gamma_m: float = _DEFAULT_GAMMA_M,
) -> float:
    """Buckle arrest expression with an unqualified empirical coefficient.

    F_ba = 10.7 * f_y * t^2 * (t / D)^0.4 / gamma_m

    Unit warning: with f_y in Pa and t in m the result is a force in N, not a
    pressure. Do not compare it with a pressure. The coefficient and the form
    are not qualified against a source (assetutilities #192).

    Args:
        D: Outer diameter [m].
        t: Wall thickness [m].
        f_y: Yield strength [Pa].
        gamma_m: Material resistance factor (dimensionless).

    Returns:
        The value of the expression above [N].

    Reference: not established for this force model or its coefficient.
    DNV-OS-F101 (October 2013) Sec. 5 D502 sets the buckle arrestor check as
    a pressure criterion; this force expression is not that check.
    """
    _require_pipe(D=D, t=t, f_y=f_y, gamma_m=gamma_m)
    return 10.7 * f_y * t**2 * (t / D) ** 0.4 / gamma_m
