# ABOUTME: Deep water drilling riser integrity calculations: tension, collapse, utilization, damage.
# ABOUTME: Each function states its units, valid range and the reference it implements.
"""Screening formulas for a deep water drilling riser.

Units are the caller's, and must be consistent: SI (N, m, Pa) throughout, or lbf with one
length unit. Inputs outside the stated range raise ``ValueError`` naming the argument.

References:

- [ABS] ABS, Guidance Notes on Drilling Riser Analysis, July 2017. Public; its equations
  (3.1) to (3.3) are quoted there from API RP 16Q, 2nd edition, April 2017.
- [WT] Windenburg and Trilling, "Collapse by Instability of Thin Cylindrical Shells under
  External Pressure", US Experimental Model Basin Report 385, 1934, equation [A] (Bresse, Bryan).
- [C203] DNV-RP-C203, Fatigue Design of Offshore Steel Structures: Palmgren-Miner sum.
"""

import math
from collections.abc import Mapping, Sequence
from typing import Dict

from digitalmodel.code_checks.dnv_os_f101 import elastic_collapse_pressure
from digitalmodel.common import validate as _v
from digitalmodel.common._screening import at_limit, damage_sum, decimal_fraction
from digitalmodel.drilling_riser.stackup import effective_tension, top_tension_required


def _real(name: str, value: float) -> float:
    """Return a finite real scalar; booleans and text raise ValueError naming ``name``."""
    try:
        return _v.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def _check(name: str, value: float, *, positive: bool = False) -> float:
    """Refuse a boolean, text, non-finite or negative value, and zero when ``positive``."""
    number = _real(name, value)
    if number < 0 or (positive and number == 0):
        kind = "positive" if positive else "non-negative"
        raise ValueError(f"{name} must be a finite, {kind} number, got {value}")
    return number


def _finite_result(name: str, value: float) -> float:
    if not math.isfinite(value):
        raise ValueError(f"{name} is not finite for these inputs (overflow)")
    return value


def _ratio(name: str, value) -> float:
    """Convert an exact ratio to float; an overflow raises ValueError (F40)."""
    try:
        return _finite_result(name, at_limit(value))
    except OverflowError:
        raise ValueError(f"{name} is not finite for these inputs (overflow)") from None


def riser_effective_tension(t_top: float, w_sub: float, z: float) -> float:
    """Return the riser effective tension at depth z below the top.

    T_eff(z) = T_top - w_sub * z

    A negative result is effective compression: the top tension does not carry the riser
    above that depth.

    Args:
        t_top: Effective tension at the top of the riser (N or lbf), >= 0.
        w_sub: Submerged weight per unit length, contents included (N/m or lbf/ft), >= 0.
        z: Depth below the riser top at which tension is evaluated (m or ft), >= 0.

    Returns:
        Effective tension at depth z (N or lbf).

    Raises:
        ValueError: If an input is negative or not finite.

    Reference: vertical equilibrium of a uniform riser; [ABS] 5/5.5 step iv counts the same
    weights (riser, contents, buoyancy, auxiliary lines).
    """
    t_top = _check("t_top", t_top)
    w_sub = _check("w_sub", w_sub)
    z = _check("z", z)
    return _finite_result("effective tension", effective_tension(t_top, _finite_result("w_sub * z", w_sub * z), 1))


def riser_collapse_pressure(E: float, t: float, D: float, nu: float) -> float:
    """Return the elastic collapse pressure of a long, thin, round pipe.

    P_c = 2 * E * (t / D)^3 / (1 - nu^2)

    Valid for a thin, geometrically perfect pipe that buckles before it yields. It ignores
    yield and ovality, so for a thick pipe it overstates the collapse pressure; check yield
    collapse separately.

    Args:
        E: Young's modulus of the pipe material (Pa or psi), > 0.
        t: Wall thickness (m or in), > 0 and below D / 2.
        D: Pipe diameter (m or in), > 0. The reference uses the diameter to the middle of
            the wall; the outside diameter gives a slightly lower (safe) pressure.
        nu: Poisson's ratio of the pipe material (dimensionless), 0 to 0.5.

    Returns:
        Critical external pressure in the units of E (Pa when E is in Pa, psi
        when E is in psi); (t / D)^3 is dimensionless.

    Raises:
        ValueError: If an input is outside its range.

    Reference: [WT] equation [A].
    """
    E = _check("E", E, positive=True)
    t = _check("t", t, positive=True)
    D = _check("D", D, positive=True)
    if t >= D / 2.0:
        raise ValueError(f"t must be below D / 2 = {D / 2.0}, got {t}")
    nu = _real("nu", nu)
    if not 0.0 <= nu <= 0.5:
        raise ValueError(f"nu must be between 0 and 0.5, got {nu}")
    return _finite_result("collapse pressure", elastic_collapse_pressure(D, t, E, nu))


def minimum_top_tension(
    w_sub: float,
    L: float,
    bop_weight: float,
    safety_factor: float,
) -> float:
    """Return the static top tension that carries a suspended riser and its stack.

    T_min = (w_sub * L + bop_weight) * safety_factor

    Load case: the riser hangs free with ``bop_weight`` on its lower end. [ABS] 6/3 gives two
    such cases: the riser carries the LMRP alone after a disconnect, or the BOP stack while it
    is run or retrieved. Pass the submerged weight of what actually hangs.

    Connected riser: the BOP stack sits on the wellhead, so ``bop_weight`` is 0. This function
    is then still not the code minimum. [ABS] equations (3.1) and (3.2), from API RP 16Q, add
    the mud column, weight and buoyancy tolerances, tensioner efficiency and the loss of a
    tensioner, all of which are left out here.

    Args:
        w_sub: Submerged weight per unit length of the riser (N/m or lbf/ft), >= 0.
        L: Suspended riser length (m or ft), >= 0.
        bop_weight: Submerged weight hanging below the riser (N or lbf), >= 0.
        safety_factor: Factor on the total static load (dimensionless), >= 1. The caller
            takes it from the governing standard; dynamic hang-off load is not included.

    Returns:
        Static top tension (N or lbf).

    Raises:
        ValueError: If an input is outside its range.

    Reference: vertical equilibrium; load cases from [ABS] 6/3. No published source was found
    for the factored sum itself.
    """
    w_sub = _check("w_sub", w_sub)
    L = _check("L", L)
    bop_weight = _check("bop_weight", bop_weight)
    safety_factor = _real("safety_factor", safety_factor)
    if safety_factor < 1.0:
        raise ValueError(
            f"safety_factor must be a finite number >= 1, got {safety_factor}"
        )
    load = _finite_result("w_sub * L + bop_weight", w_sub * L + bop_weight)
    return _finite_result("top tension", top_tension_required(load, safety_factor))


def tensile_utilization(
    t_eff: float, a_steel: float, f_y: float, *,
    internal_pressure: float = 0.0, external_pressure: float = 0.0,
    bore_area: float | None = None,
) -> float:
    """Return the riser joint tensile utilization ratio against yield.

    U_t = T_wall / (A_steel * F_y). Pressure end forces give
    T_wall = T_eff + p_i A_i - p_o (A_i + A_steel), as in landing_string.
    The three-argument case assumes zero pressure.

    1.0 is axial yield of the pipe body. The allowable fraction of yield comes from the
    governing standard and is not applied here.

    Args:
        t_eff: Effective tension at the section of interest (N or lbf), >= 0. Compression is refused:
            a negative ratio would read as acceptable.
        a_steel: Cross-sectional area of the steel pipe wall (m^2 or in^2), > 0.
        f_y: Specified minimum yield strength (Pa or psi), > 0.
        internal_pressure: Internal gauge pressure (Pa or psi), >= 0.
        external_pressure: External gauge pressure (Pa or psi), >= 0.
        bore_area: Internal area (m^2 or in^2), required with pressure.

    Returns:
        Dimensionless tensile utilization ratio.

    Raises:
        ValueError: If an input is outside its range.

    Reference: definition of mean axial stress over yield strength.
    """
    _check("t_eff", t_eff)
    _check("a_steel", a_steel, positive=True)
    _check("f_y", f_y, positive=True)
    resistance = decimal_fraction(a_steel) * decimal_fraction(f_y)
    wall = decimal_fraction(t_eff)
    pi = _check("internal_pressure", internal_pressure)
    po = _check("external_pressure", external_pressure)
    if pi or po:
        _check("bore_area", bore_area, positive=True)
        ai = decimal_fraction(bore_area)
        wall += decimal_fraction(pi) * ai - decimal_fraction(po) * (ai + decimal_fraction(a_steel))
    if wall < 0:
        raise ValueError("wall tension must be non-negative")
    return _ratio("tensile utilization", wall / resistance)


def bending_moment_from_offset(t_eff: float, delta: float) -> float:
    """Return the moment of the tension about a section offset from its line of action.

    M = T_eff * delta

    Valid for a small offset compared with the riser length. Bending stiffness and lateral
    load along the riser are ignored.

    Args:
        t_eff: Effective tension at the section (N or lbf), >= 0.
        delta: Size of the lateral offset (m or ft), >= 0.

    Returns:
        Bending moment at the section (N*m or lbf*ft).

    Raises:
        ValueError: If an input is negative or not finite.

    Reference: statics (force times lever arm).
    """
    t_eff = _check("t_eff", t_eff)
    delta = _check("delta", delta)
    return _finite_result("bending moment", t_eff * delta)


def combined_loading_utilization(
    t_eff: float,
    t_allow: float,
    M: float,
    M_allow: float,
) -> float:
    """Return the combined tension and bending utilization as a linear sum.

    U_combined = T_eff / T_allow + M / M_allow

    The section is acceptable when the sum is at most 1.0. Hoop stress from pressure is not
    included.

    Args:
        t_eff: Applied tension (N or lbf), >= 0.
        t_allow: Allowable tension (N or lbf), > 0.
        M: Size of the applied bending moment (N*m or lbf*ft), >= 0. A negative moment is
            refused because it would reduce the sum.
        M_allow: Allowable bending moment (N*m or lbf*ft), > 0.

    Returns:
        Dimensionless combined utilization ratio.

    Raises:
        ValueError: If an input is outside its range.

    Reference: superposition of axial and bending stress in a linear elastic section.
    """
    _check("t_eff", t_eff)
    _check("t_allow", t_allow, positive=True)
    _check("M", M)
    _check("M_allow", M_allow, positive=True)
    axial = decimal_fraction(t_eff) / decimal_fraction(t_allow)
    bending = decimal_fraction(M) / decimal_fraction(M_allow)
    return _ratio("combined utilization", axial + bending)


def annual_fatigue_damage(
    sea_states: Sequence[Dict[str, float]],
) -> float:
    """Return the Palmgren-Miner annual fatigue damage over all sea states.

    D_annual = sum(n_cycles_i / N_f_i)

    The design fatigue factor is not applied: compare D_annual * design life with
    1 / design fatigue factor from the governing standard.

    Args:
        sea_states: Sequence of dicts, each containing:
            - ``n_cycles``: Stress cycles in the sea state per year (cycles/year), >= 0.
            - ``N_f``: Cycles to failure at the governing stress range, from an S-N curve
              (cycles), > 0. Infinity is accepted for a range below the fatigue limit.

    Returns:
        Annual fatigue damage (fraction of life per year); 0.0 for an empty sequence.

    Raises:
        ValueError: If a key is missing, a value is a boolean, text or outside its range, or
            the damage overflows; the message gives the sea state index.

    Reference: [C203], linear cumulative damage (Palmgren-Miner).
    """
    if not isinstance(sea_states, Sequence) or isinstance(sea_states, (str, bytes, bytearray)):
        raise ValueError("sea_states must be a sequence of mappings")
    fractions = []
    for i, ss in enumerate(sea_states):
        if not isinstance(ss, Mapping):
            raise ValueError(f"sea_states[{i}] must be a mapping")
        for key in ("n_cycles", "N_f"):
            if key not in ss:
                raise ValueError(f"sea_states[{i}] has no '{key}'")
        _check(f"sea_states[{i}]['n_cycles']", ss["n_cycles"])
        name = f"sea_states[{i}]['N_f']"
        try:
            n_f = _v.real(name, ss["N_f"])
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        if not n_f > 0:
            raise ValueError(f"{name} must be positive, got {ss['N_f']}")
        fractions.append(_finite_result(f"sea_states[{i}] damage", ss["n_cycles"] / n_f))
    return _finite_result("annual fatigue damage", damage_sum(fractions))
