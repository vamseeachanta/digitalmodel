"""DNV-OS-F101 pipe local-buckling and external-pressure resistance checks.

Generic, standard-based screening calculations for a submarine pipeline per
DNV-OS-F101 (Submarine Pipeline Systems). Three methods are implemented:

1. **Local-buckling — load-controlled condition (LCC)** combined-loading
   utilisation for bending moment + effective tension + net internal/external
   pressure (the installation/operation feasibility check, UF <= 1 passes).
2. **External-pressure collapse** characteristic resistance Pc — the real root
   of the DNV collapse cubic that blends elastic and plastic (yield) collapse
   with the initial ovality.
3. **Propagation-buckling** pressure Pprop and the propagation-arrest /
   initiation check.

All functions are unit-consistent: pass diameters/thicknesses, stresses and
pressures in the same unit system (e.g. mm / MPa / MPa, giving moments in
N.mm and forces in N when areas are mm^2). No internal unit conversion is done.

References
----------
- DNV-OS-F101 (October 2013), Sec.5 D — Local buckling:
    * Load-controlled combined-loading criteria (Sec.5 D605, Eq. 5.19,
      internal overpressure; D607, Eq. 5.28, external overpressure;
      capacities S_p and M_p, Eqs. 5.20 and 5.21).
    * External-pressure collapse Pc (Sec.5 D401, cubic in D402).
    * Propagation buckling Pprop (Sec.5 D501).
  The October 2013 publisher PDF confirms the combined-loading equations
  on pages 76 and 77.
"""

from __future__ import annotations

import math
import warnings
from dataclasses import dataclass

from digitalmodel.common.limits import within_limit

SQRT3 = math.sqrt(3.0)


# ---------------------------------------------------------------------------
# Plastic capacities (used by the load-controlled combined-loading check)
# ---------------------------------------------------------------------------


def plastic_axial_capacity(diameter: float, t: float, f_y: float) -> float:
    """Plastic axial-force capacity ``Sp = fy * pi * (D - t) * t`` [force]."""
    _require_pipe_inputs(diameter, t, f_y=f_y)
    return f_y * math.pi * (diameter - t) * t


def plastic_moment_capacity(diameter: float, t: float, f_y: float) -> float:
    """Plastic moment capacity ``Mp = fy * (D - t)^2 * t`` [moment].

    This is the thin-wall form. Its derivative in t, fy (D - t)(D - 3t), is
    negative for t > D/3, so a thicker wall would lower Mp: such walls
    (D/t < 3, judged to 1e-9 relative so an exact D/t 3 is kept) raise
    ValueError (#6369). DNV-OS-F101 (October 2013) Sec. 5
    D607 states the load-controlled criterion for 15 <= D/t2 <= 45; that
    narrower range is the caller's to apply.
    """
    _require_pipe_inputs(diameter, t, f_y=f_y)
    # Judged to rounding: 3.0 * 0.003 > 0.009 in floats at an exact D/t 3.
    if not within_limit(3.0 * t, diameter):
        raise ValueError(
            "D/t below 3: the thin-wall plastic moment (D - t)^2 t falls as t rises"
        )
    return f_y * (diameter - t) ** 2 * t


def pressure_containment_resistance(
    diameter: float, t: float, f_y: float, f_u: float
) -> float:
    """Burst (pressure-containment) resistance ``Pb = (2 t / (D - t)) * fcb * 2/sqrt(3)``.

    Uses ``fcb = min(fy, fu / 1.15)`` as the characteristic strength.
    """
    _require_pipe_inputs(diameter, t, f_y=f_y, f_u=f_u)
    fcb = min(f_y, f_u / 1.15)
    return (2.0 * t / (diameter - t)) * fcb * (2.0 / SQRT3)


# ---------------------------------------------------------------------------
# 1. Local buckling — load-controlled condition (LCC) combined loading
# ---------------------------------------------------------------------------
#
# DNV-OS-F101 Sec.5 D combined-loading criterion. With characteristic plastic
# capacities Sp (axial) and Mp (moment) and pressure-containment Pb, the
# load-controlled utilisation for the two net-pressure regimes is:
#
# INTERNAL net overpressure (pi > pe), Sec.5 D605 Eq. 5.19:
#   UF = { gamma_m*gamma_SC*(|Md|/Mp) + [(gamma_m*gamma_SC*Sd)/Sp]^2 }^2
#        + [ (pi - pe)/Pb ]^2
#
# EXTERNAL net overpressure (pe > pi), Sec.5 D607 Eq. 5.28:
#   UF = { gamma_m*gamma_SC*(|Md|/Mp) + [(gamma_m*gamma_SC*Sd)/Sp]^2 }^2
#        + [ gamma_m*gamma_SC*(pe - pmin)/Pc ]^2
#
# gamma_m*gamma_SC multiplies the pressure term only in Eq. 5.28 (external
# overpressure, pe - pmin). The pressure term in Eq. 5.19 is unfactored.
# Before #5793 the function applied the factors in both regimes.
# The caller accounts for alpha_c and alpha_p (Eqs. 5.22 to 5.24)
# by supplying Mp, Sp and Pb above as alpha_c*Mp,
# alpha_c*Sp and alpha_c*Pb/alpha_p.
#
# UF <= 1 passes (the bracketed "moment + tension" group is squared, the
# pressure group is added in quadrature). gamma_m and gamma_SC are the material
# and safety-class resistance factors; the load effects Md, Sd are factored
# design values supplied by the caller.


def _require_pipe_inputs(diameter: float, t: float, **positive: float) -> None:
    """Reject geometry, strengths and factors that cannot support a resistance."""
    for name, value in {"diameter": diameter, "t": t, **positive}.items():
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and positive")
    if diameter <= 2.0 * t:
        raise ValueError("diameter must exceed twice the wall thickness")


@dataclass(frozen=True)
class LocalBucklingResult:
    """Result of a DNV-OS-F101 local-buckling load-controlled check."""

    utilisation: float  # combined-loading utilisation factor (UF)
    passes: bool  # True if UF <= 1.0


def local_buckling_lcc(
    design_moment: float,
    design_effective_tension: float,
    pressure_internal: float,
    pressure_external: float,
    moment_capacity: float,
    axial_capacity: float,
    pressure_capacity: float,
    gamma_m: float = 1.15,
    gamma_sc: float = 1.14,
) -> LocalBucklingResult:
    """DNV-OS-F101 local-buckling, load-controlled combined-loading utilisation.

    DNV-OS-F101 (October 2013) Sec. 5 D600. Both regimes share the moment and
    tension group {g |M|/M_cap + (g S/S_cap)^2}^2 with g = gamma_m gamma_sc.
    The pressure term depends on the regime (#5793):

    * internal overpressure, p_i > p_e (D605, Eq. 5.19):
      ((p_i - p_e) / pressure_capacity)^2, with no gamma_m gamma_sc;
    * external overpressure, p_e >= p_i (D607, Eq. 5.28):
      (g (p_e - p_i) / pressure_capacity)^2.

    The code's alpha_c (Eq. 5.22) and alpha_p (Eqs. 5.23, 5.24) are not
    computed here. Pass them through the capacities: alpha_c M_p, alpha_c S_p
    and, for the internal regime, alpha_c p_b / alpha_p.

    Parameters
    ----------
    design_moment : float
        Design bending moment Md (factored) [moment].
    design_effective_tension : float
        Design effective (axial) tension Sd (factored) [force].
    pressure_internal : float
        Internal pressure pi [pressure].
    pressure_external : float
        External pressure pe [pressure]. For the external-pressure regime this
        is the (collapse) pressure acting; ``pressure_capacity`` should then be
        the collapse resistance Pc. For the internal regime it is the minimum
        internal pressure pmin / external pressure, and ``pressure_capacity``
        is the burst term set out below.
    moment_capacity : float
        Plastic moment capacity [moment]. Pass alpha_c M_p (Eq. 5.22); pass
        raw M_p only when alpha_c = 1 is intended.
    axial_capacity : float
        Plastic axial capacity [force]. Pass alpha_c S_p; raw S_p only when
        alpha_c = 1 is intended.
    pressure_capacity : float
        Pressure resistance [pressure]. Internal regime: alpha_c p_b / alpha_p
        (Eqs. 5.22-5.24); raw p_b only when alpha_c = alpha_p = 1 is intended.
        External regime: collapse p_c, no alpha factors.
    gamma_m : float, optional
        Material resistance factor. Default 1.15 (ULS).
    gamma_sc : float, optional
        Safety-class resistance factor. Default 1.14 (normal safety class).

    Returns
    -------
    LocalBucklingResult
        Combined-loading utilisation and pass/fail flag.

    Raises
    ------
    ValueError
        If a load or pressure is non-finite, a capacity or resistance factor
        is not finite and positive, or the derived utilisation is non-finite.
    """
    for name, value in (
        ("design_moment", design_moment),
        ("design_effective_tension", design_effective_tension),
        ("pressure_internal", pressure_internal),
        ("pressure_external", pressure_external),
    ):
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite")
    for name, value in (
        ("moment_capacity", moment_capacity),
        ("axial_capacity", axial_capacity),
        ("pressure_capacity", pressure_capacity),
        ("gamma_m", gamma_m),
        ("gamma_sc", gamma_sc),
    ):
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and positive")

    try:
        g = gamma_m * gamma_sc
        moment_term = g * abs(design_moment) / moment_capacity
        tension_term = (g * design_effective_tension / axial_capacity) ** 2
        group = (moment_term + tension_term) ** 2

        net = pressure_internal - pressure_external
        if net > 0.0:
            # Eq. 5.19: the pressure term carries no gamma_m gamma_sc.
            pressure_term = (net / pressure_capacity) ** 2
        else:
            # Eq. 5.28: external overpressure, factored.
            pressure_term = (g * -net / pressure_capacity) ** 2

        uf = group + pressure_term
    except OverflowError as exc:
        raise ValueError("derived utilisation must be finite") from exc
    if not math.isfinite(uf):
        raise ValueError("derived utilisation must be finite")
    return LocalBucklingResult(utilisation=uf, passes=within_limit(uf, 1.0))


# ---------------------------------------------------------------------------
# 2. External-pressure collapse (the DNV collapse cubic)
# ---------------------------------------------------------------------------
#
# Elastic collapse pressure (thin-shell):
#       Pel = 2 E (t/D)^3 / (1 - nu^2)
# Plastic (yield) collapse pressure:
#       Pp  = fy * alpha_fab * 2 (t/D)
# Characteristic collapse resistance Pc is the solution of the implicit cubic:
#       (Pc - Pel)(Pc^2 - Pp^2) = Pc * Pel * Pp * f0 * D / t
# with initial ovality f0 = (Dmax - Dmin)/D (>= 0.005 per code minimum).
# Pc is taken as the relevant (smallest positive) real root.

# Code minimum initial ovality f0 applied as a floor by collapse_pressure().
MINIMUM_OVALITY = 0.005


def elastic_collapse_pressure(
    diameter: float, t: float, youngs_modulus: float, poisson_ratio: float = 0.3
) -> float:
    """Elastic (thin-shell) collapse pressure ``Pel = 2 E (t/D)^3 / (1 - nu^2)``."""
    _require_pipe_inputs(diameter, t, youngs_modulus=youngs_modulus)
    if not -1.0 < poisson_ratio <= 0.5:
        raise ValueError("poisson_ratio must be above -1 and at most 0.5")
    return 2.0 * youngs_modulus * (t / diameter) ** 3 / (1.0 - poisson_ratio**2)


def plastic_collapse_pressure(
    diameter: float, t: float, f_y: float, alpha_fab: float = 1.0
) -> float:
    """Plastic (yield) collapse pressure ``Pp = fy * alpha_fab * 2 (t/D)``.

    ``alpha_fab`` is the fabrication (manufacturing-process) factor (1.0 for
    seamless, < 1 for welded; supplied by the caller).
    """
    _require_pipe_inputs(diameter, t, f_y=f_y, alpha_fab=alpha_fab)
    return f_y * alpha_fab * 2.0 * (t / diameter)


def collapse_pressure(
    diameter: float,
    t: float,
    f_y: float,
    youngs_modulus: float,
    ovality: float = 0.005,
    poisson_ratio: float = 0.3,
    alpha_fab: float = 1.0,
) -> float:
    """DNV-OS-F101 characteristic external-pressure collapse resistance Pc.

    Solves the collapse cubic

        (Pc - Pel)(Pc^2 - Pp^2) = Pc * Pel * Pp * f0 * (D / t)

    for the smallest positive real root (the governing collapse pressure).

    Parameters
    ----------
    diameter : float
        Outer diameter D [length].
    t : float
        Wall thickness (characteristic / t1) [length].
    f_y : float
        Yield strength [stress].
    youngs_modulus : float
        Young's modulus [stress].
    ovality : float, optional
        Initial ovality f0 = (Dmax - Dmin)/D. Default 0.005 (code minimum).
    poisson_ratio : float, optional
        Poisson's ratio. Default 0.3.
    alpha_fab : float, optional
        Fabrication factor. Default 1.0.

    Returns
    -------
    float
        Characteristic collapse resistance Pc [pressure].

    Raises
    ------
    ValueError
        If geometry, strength, modulus or fabrication factor is not finite and
        positive, the wall fills the section, or ovality or Poisson's ratio is
        not usable.
    """
    if not math.isfinite(ovality) or ovality < 0:
        raise ValueError("ovality must be finite and >= 0")
    if ovality < MINIMUM_OVALITY:
        ovality = MINIMUM_OVALITY  # DNV code minimum imperfection

    pel = elastic_collapse_pressure(diameter, t, youngs_modulus, poisson_ratio)
    pp = plastic_collapse_pressure(diameter, t, f_y, alpha_fab)

    # Expand to a monic cubic in Pc:
    #   Pc^3 - Pel*Pc^2 - (Pp^2 + Pp*Pel*f0*D/t)*Pc + Pel*Pp^2 = 0
    b = -pel
    c = -(pp**2 + pp * pel * ovality * diameter / t)
    d = pel * pp**2

    roots = _real_cubic_roots(1.0, b, c, d)
    positive = [r for r in roots if r > 0.0]
    if not positive:
        raise ValueError("no positive real root for the collapse cubic")
    return min(positive)


def _real_cubic_roots(a: float, b: float, c: float, d: float) -> list[float]:
    """Real roots of ``a x^3 + b x^2 + c x + d = 0`` (a != 0).

    Uses the depressed-cubic / trigonometric method; returns only real roots.
    """
    if a == 0.0:
        raise ValueError("not a cubic: a must be non-zero")
    # Normalise: x^3 + p2 x^2 + p1 x + p0
    p2 = b / a
    p1 = c / a
    p0 = d / a
    # Depress: x = y - p2/3 -> y^3 + p*y + q = 0
    shift = p2 / 3.0
    p = p1 - p2**2 / 3.0
    q = 2.0 * p2**3 / 27.0 - p2 * p1 / 3.0 + p0

    disc = (q / 2.0) ** 2 + (p / 3.0) ** 3
    roots: list[float] = []
    if disc > 0.0:
        # one real root
        sqrt_disc = math.sqrt(disc)
        u = math.cbrt(-q / 2.0 + sqrt_disc)
        v = math.cbrt(-q / 2.0 - sqrt_disc)
        roots.append(u + v - shift)
    else:
        # three real roots (trig method); handle p ~ 0 degenerate case
        if abs(p) < 1e-300:
            roots.append(math.cbrt(-q) - shift)
        else:
            r = math.sqrt(-(p**3) / 27.0)
            cos_arg = max(-1.0, min(1.0, -q / (2.0 * r)))
            phi = math.acos(cos_arg)
            m = 2.0 * math.sqrt(-p / 3.0)
            for k in range(3):
                roots.append(m * math.cos((phi + 2.0 * math.pi * k) / 3.0) - shift)
    return roots


# ---------------------------------------------------------------------------
# 3. Propagation buckling
# ---------------------------------------------------------------------------
#
# Once a local buckle forms, it can propagate along the line if the external
# overpressure exceeds the propagation pressure:
#       Ppr = 35 * fy * alpha_fab * (t/D)^2.5      (DNV-OS-F101 Sec.5 D501)
# Acceptance against propagation (no buckle arrestors): pe - pmin <= Ppr / gamma.
#
# DNV-OS-F101 (October 2013) Sec. 5 D500 states Eq. 5.16 for 15 < D/t2 < 45;
# the October 2010 and August 2012 editions give the same equation with the
# limit D/t2 < 45. Guidance (2005 Sec. 5 D510; 2013 D500 Guidance note 1) has
# p_c > p_init > p_pr. Outside the range the formula is extrapolated: below
# D/t 6.82 (steel, f0 0.005) it returns more than the collapse pressure
# (issue #6356). The value is still returned, flagged, and a
# PropagationValidityWarning is issued.

#: Open D/t2 interval over which DNV-OS-F101 (2013) Sec. 5 D500 states Eq. 5.16.
PROPAGATION_D_OVER_T_RANGE = (15.0, 45.0)


class PropagationValidityWarning(UserWarning):
    """A propagation pressure was evaluated outside its stated validity.

    Issued when D/t2 lies outside the range a standard states for its
    propagation formula, or when the propagation pressure comes out at or
    above the collapse pressure of the same pipe (p_c > p_pr is required).
    """


def propagation_d_over_t_in_range(diameter: float, t: float) -> bool:
    """True when ``15 < D/t2 < 45``, the range of DNV-OS-F101 (2013) Eq. 5.16."""
    low, high = PROPAGATION_D_OVER_T_RANGE
    return low < diameter / t < high


def warn_propagation_d_over_t(diameter: float, t: float, stacklevel: int = 3) -> bool:
    """Warn when D/t2 is outside Eq. 5.16's range; return whether it is inside."""
    in_range = propagation_d_over_t_in_range(diameter, t)
    if not in_range:
        low, high = PROPAGATION_D_OVER_T_RANGE
        warnings.warn(
            f"D/t2 = {diameter / t:.4g} is outside {low:g} < D/t2 < {high:g}, the range "
            "DNV-OS-F101 (2013) Sec. 5 D500 states for Eq. 5.16; the propagation "
            "pressure is extrapolated (issue #6356)",
            PropagationValidityWarning,
            stacklevel=stacklevel,
        )
    return in_range


def propagation_pressure(
    diameter: float, t: float, f_y: float, alpha_fab: float = 1.0
) -> float:
    """Propagation-buckling pressure ``Ppr = 35 * fy * alpha_fab * (t/D)^2.5``.

    Parameters
    ----------
    diameter : float
        Outer diameter D [length].
    t : float
        Wall thickness [length].
    f_y : float
        Yield strength [stress].
    alpha_fab : float, optional
        Fabrication factor. Default 1.0.

    Returns
    -------
    float
        Propagation-buckling pressure [pressure].

    Raises
    ------
    ValueError
        If ``diameter``, ``t``, ``f_y`` or ``alpha_fab`` is not finite and
        positive, or the wall fills the section (``diameter <= 2 t``). The
        message starts with the name of the input. These are domain checks on
        the formula, not limits taken from DNV-OS-F101 or DNV-ST-F101.

    Warns
    -----
    PropagationValidityWarning
        If D/t2 is outside 15 < D/t2 < 45, the range DNV-OS-F101 (2013)
        Sec. 5 D500 states for Eq. 5.16. The value is still returned; use
        :func:`propagation_d_over_t_in_range` to test the range, or
        :func:`propagation_check`, whose result carries the flag.

    Examples
    --------
    Worked case of issue #5057 in metres and MPa (D 0.3239 m, t 15.900 mm,
    fy 450 MPa, seamless):

    >>> round(propagation_pressure(0.3239, 0.0159, 450.0, 1.0), 3)
    8.409
    """
    _require_pipe_inputs(diameter, t, f_y=f_y, alpha_fab=alpha_fab)
    warn_propagation_d_over_t(diameter, t)
    return 35.0 * f_y * alpha_fab * (t / diameter) ** 2.5


@dataclass(frozen=True)
class PropagationCheck:
    """Result of a propagation-buckling acceptance check."""

    net_external_pressure: float  # pe - pmin [pressure]
    propagation_resistance: float  # Ppr / gamma [pressure]
    utilisation: float  # net / resistance [-]
    propagates: bool  # True if a buckle would propagate (utilisation > 1)
    # D/t2 and whether it lies in 15 < D/t2 < 45, the range of Eq. 5.16
    # (DNV-OS-F101 2013 Sec. 5 D500). False: Ppr is extrapolated (#6356).
    d_over_t: float = math.nan
    d_over_t_in_range: bool = True


def propagation_check(
    net_external_pressure: float,
    diameter: float,
    t: float,
    f_y: float,
    alpha_fab: float = 1.0,
    gamma_m: float = 1.15,
    gamma_sc: float = 1.14,
) -> PropagationCheck:
    """Check net external overpressure against the propagation resistance.

    A buckle propagates if ``(pe - pmin) > Ppr / (gamma_m * gamma_SC)``. When it
    would propagate, buckle arrestors (or a thicker wall) are required.

    Parameters
    ----------
    net_external_pressure : float
        Net external overpressure pe - pmin [pressure].
    diameter, t, f_y : float
        Outer diameter, wall thickness and yield strength.
    alpha_fab : float, optional
        Fabrication factor. Default 1.0.
    gamma_m, gamma_sc : float, optional
        Material and safety-class resistance factors. Defaults 1.15 / 1.14.

    Returns
    -------
    PropagationCheck
        Net pressure, factored resistance, utilisation and propagate flag,
        with D/t2 and ``d_over_t_in_range`` (False outside 15 < D/t2 < 45,
        where Eq. 5.16 is extrapolated and the verdict rests on it).

    Raises
    ------
    ValueError
        If the net pressure is not finite, or geometry, strength or a factor is
        not finite and positive, so no propagation decision can be made.
    """
    if not math.isfinite(net_external_pressure):
        raise ValueError("net_external_pressure must be finite")
    _require_pipe_inputs(
        diameter, t, f_y=f_y, alpha_fab=alpha_fab, gamma_m=gamma_m, gamma_sc=gamma_sc
    )
    ppr = propagation_pressure(diameter, t, f_y, alpha_fab)
    resistance = ppr / (gamma_m * gamma_sc)
    if resistance <= 0.0:
        raise ValueError("propagation resistance must be positive")
    util = net_external_pressure / resistance
    return PropagationCheck(
        net_external_pressure=net_external_pressure,
        propagation_resistance=resistance,
        utilisation=util,
        propagates=not within_limit(util, 1.0),
        d_over_t=diameter / t,
        d_over_t_in_range=propagation_d_over_t_in_range(diameter, t),
    )


@dataclass(frozen=True)
class PropagationRequiredWall:
    """Wall at which the propagation check of Eq. 5.16 reaches utilisation 1."""

    t2_required: float  # wall without corrosion allowance, t2 [length]
    nominal_wall_required: float  # t2 + corrosion allowance [length]
    net_external_pressure: float  # pe - pmin [pressure]
    # D/t2 and whether it lies in 15 < D/t2 < 45 (DNV-OS-F101 2013 Sec. 5
    # D500). False: Eq. 5.16 is extrapolated at this wall (#6356).
    d_over_t: float
    d_over_t_in_range: bool


def propagation_required_wall(
    net_external_pressure: float,
    diameter: float,
    f_y: float,
    alpha_fab: float = 1.0,
    gamma_m: float = 1.15,
    gamma_sc: float = 1.14,
    corrosion_allowance: float = 0.0,
) -> PropagationRequiredWall:
    """Smallest wall that stops a propagating buckle (aceengineer-website#1005).

    Inverts :func:`propagation_check` at utilisation 1:
    ``t2 = D ((pe - pmin) gamma_m gamma_SC / (35 fy alpha_fab))^(1 / 2.5)``
    (DNV-OS-F101 2013 Sec. 5 D501, Eq. 5.16 on t2). The nominal wall adds the
    corrosion allowance, since t2 = t - t_corr. No fabrication tolerance enters
    Eq. 5.16, and no rounding to a listed wall is done here.

    Parameters
    ----------
    net_external_pressure : float
        Net external overpressure pe - pmin [pressure], finite and positive.
    diameter, f_y : float
        Outer diameter [length] and yield strength [stress].
    alpha_fab : float, optional
        Fabrication factor. Default 1.0.
    gamma_m, gamma_sc : float, optional
        Material and safety-class resistance factors. Defaults 1.15 / 1.14.
    corrosion_allowance : float, optional
        t_corr [length], finite and not negative. Default 0.

    Returns
    -------
    PropagationRequiredWall
        t2, the nominal wall, D/t2 and ``d_over_t_in_range``.

    Raises
    ------
    ValueError
        If the net pressure is not finite and positive (no propagation demand,
        so no wall to solve for), an input is out of its domain, or the wall
        would reach half the diameter.

    Warns
    -----
    PropagationValidityWarning
        If the required D/t2 is outside 15 < D/t2 < 45; the wall is returned
        with ``d_over_t_in_range`` False.

    Examples
    --------
    D 500 mm, fy 400 MPa, seamless, 10 MPa net, medium safety class:

    >>> round(propagation_required_wall(10.0, 500.0, 400.0).t2_required, 3)
    30.73
    """
    if not math.isfinite(net_external_pressure) or net_external_pressure <= 0.0:
        raise ValueError("net_external_pressure must be finite and positive")
    for name, value in {
        "diameter": diameter, "f_y": f_y, "alpha_fab": alpha_fab,
        "gamma_m": gamma_m, "gamma_sc": gamma_sc,
    }.items():
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and positive")
    if not math.isfinite(corrosion_allowance) or corrosion_allowance < 0.0:
        raise ValueError("corrosion_allowance must be finite and not negative")
    ratio = net_external_pressure * gamma_m * gamma_sc / (35.0 * f_y * alpha_fab)
    t2 = diameter * ratio ** (1.0 / 2.5)
    if diameter <= 2.0 * t2:
        raise ValueError(
            "diameter must exceed twice the wall thickness: the required t2 "
            f"{t2:.6g} is at least half of D {diameter:.6g}"
        )
    in_range = warn_propagation_d_over_t(diameter, t2)
    return PropagationRequiredWall(
        t2_required=t2,
        nominal_wall_required=t2 + corrosion_allowance,
        net_external_pressure=net_external_pressure,
        d_over_t=diameter / t2,
        d_over_t_in_range=in_range,
    )
