# ABOUTME: Deepwater drilling riser analysis calculations from OTC literature.
# ABOUTME: Implements Gardner 1982 tension, pressure-shifted riser frequency, Grant 1977 fairing, Vandiver 1985 lock-in, Miller 1985 mud pressure, Imas SCR.

"""
Deepwater Drilling Riser Analysis
====================================
References:
  - Gardner, T.N., et al, 1982 - Deepwater Drilling in High Currents (OTC)
  - Kim, Y.Y. and Hibbard, H.C., 1975 - OTC 2192 (wave force and particle
    velocity measurements; not established as the source of the pressure screen)
  - Grant, R., 1977 - Riser Fairing for Reduced Drag and Vortex Suppression (OTC)
  - Jacobsen, V., et al, 1996 - Vibration Suppression Devices for Risers (OTC)
  - D'Souza, R., et al, 2002 - The Next Generation Production Drilling Riser (OTC)
  - Vandiver, J.K., 1985 - The Prediction of Lock-in Vibration on Flexible Cylinders (OTC)
  - Miller, J.E., et al, 1985 - Influence of Mud Column Dynamics (OTC)
  - Imas, L., et al - Sensitivity of SCR Response and Fatigue (OTC)
  - Berner, P., et al, 1997 - Production Riser (OTC)
  - Stahl, OTC 3902 - Design Methodology for Offshore Platform Conductors

All forces in lbf, pressures in psi, lengths in ft unless noted.
"""

import math
import numbers
from fractions import Fraction

from digitalmodel.common import _screening as _checks
from digitalmodel.drilling_riser.stackup import effective_tension
from digitalmodel.wind.vortex import critical_speed

# Default Strouhal number for smooth cylinders in turbulent flow
_DEFAULT_STROUHAL: float = 0.2

# Field unit conversion factor: psi = 0.052 * mud_weight_ppg * depth_ft
_MUD_PRESSURE_FACTOR: float = 0.052

# Standard gravity in ft/s^2 (9.80665 m/s^2 / 0.3048 m/ft)
_G_FT_PER_S2: float = 9.80665 / 0.3048

# The same standard gravity as an exact ratio: 9.80665 / 0.3048 = 196133 / 6096
_G_FT_PER_S2_EXACT: Fraction = Fraction(196133, 6096)


def gardner_bottom_tension(
    w_air_lbf_per_ft: float,
    w_buoyancy_lbf_per_ft: float,
    length_ft: float,
    bop_weight_lbf: float,
) -> float:
    """Compute drilling riser bottom tension per Gardner (1982).

    The bottom tension required to maintain positive effective tension
    throughout the riser is governed by the submerged weight minus the BOP:

      T_bottom = (w_air - w_buoyancy) * L - BOP_weight

    A negative result implies the BOP weight dominates and the effective
    tension is compressive at the bottom.

    Args:
        w_air_lbf_per_ft: Riser weight per unit length in air (lbf/ft).
        w_buoyancy_lbf_per_ft: Buoyancy force per unit length (lbf/ft).
        length_ft: Riser length in feet.
        bop_weight_lbf: Blowout preventer weight in lbf.

    Returns:
        Bottom tension in lbf.
    """
    _checks.require_non_negative("w_air_lbf_per_ft", w_air_lbf_per_ft)
    _checks.require_non_negative("w_buoyancy_lbf_per_ft", w_buoyancy_lbf_per_ft)
    _checks.require_non_negative("length_ft", length_ft)
    _checks.require_non_negative("bop_weight_lbf", bop_weight_lbf)
    return (w_air_lbf_per_ft - w_buoyancy_lbf_per_ft) * length_ft - bop_weight_lbf


def gardner_top_tension(
    bottom_tension_lbf: float,
    segment_weights_lbf: list[float],
) -> float:
    """Compute required top tension to maintain positive effective tension.

    Top tension must support the bottom tension plus all riser segment weights:
      T_top = T_bottom + sum(w_segment)

    Args:
        bottom_tension_lbf: Required bottom tension in lbf.
        segment_weights_lbf: List of riser segment submerged weights in lbf.

    Returns:
        Required top tension in lbf.

    Reference: derived here, a static force balance on the riser (lbf + lbf).
    The module header lists Gardner et al. (1982) for the drilling riser
    tension method; this sum has not been checked against that paper.
    """
    _checks.require_finite("bottom_tension_lbf", bottom_tension_lbf)
    # Submerged weight can be negative for buoyant segments.
    for i, weight in enumerate(segment_weights_lbf):
        _checks.require_finite(f"segment_weights_lbf[{i}]", weight)
    return bottom_tension_lbf + sum(segment_weights_lbf)


def kim_natural_frequency_with_pressure(
    fn_vacuum_hz: float,
    internal_pressure_psi: float,
    external_pressure_psi: float,
    pipe_cross_section_in2: float,
    riser_length_ft: float,
    riser_weight_lbf: float,
    mode_number: int = 1,
) -> float:
    """Compute riser natural frequency accounting for internal/external pressure effects.

    Pressure loads modify the effective axial tension in a riser, which in
    turn shifts the natural frequency. The pressure change in effective
    tension is:

      delta_T = (P_ext - P_int) * A_pipe

    This takes one area for both pressures (the bore area). The general wall
    tension balance is P_o * A_o - P_i * A_i, so the result is a screening
    simplification when inner and outer areas differ.

    Model: a taut string fixed at both ends with uniform tension T and mass
    per unit length m = W / (g L). Its mode n has

      f_n = n / (2 L) * sqrt(T / m)

    so the tension that gives ``fn_vac`` in mode n is

      T_0 = 4 * fn_vac**2 * L * W / (g * n**2)

    and, because f_n**2 is proportional to T in the same mode,

      fn_p = fn_vac * sqrt(1 + delta_T / T_0)

    delta_T / T_0 is lbf / lbf, dimensionless, with g = 9.80665 / 0.3048
    ft/s². ``mode_number`` must name the mode of ``fn_vacuum_hz``: T_0 for
    mode 2 is a quarter of T_0 for mode 1. The string derivation above is
    the whole basis. It replaces the earlier normalisation by W / pi**2,
    which had no source and ignored ``riser_length_ft`` (#5895). The module
    header cites Kim and Hibbard (1975), OTC 2192, whose subject is
    wave-force measurement; that paper has not been shown to contain this
    correction. Bending stiffness and end conditions are outside the model,
    so the size of their effect is not established here.

    Args:
        fn_vacuum_hz: Natural frequency in vacuum (no pressure) in Hz,
            positive, of mode ``mode_number``.
        internal_pressure_psi: Internal bore pressure in psi, zero or more.
        external_pressure_psi: External hydrostatic pressure in psi, zero or
            more.
        pipe_cross_section_in2: Pipe cross-sectional bore area, in²
            (square inches, inch²), zero or more.
        riser_length_ft: Riser suspended length in feet, positive.
        riser_weight_lbf: Total riser weight in lbf (mass W / g spread over
            ``riser_length_ft``), positive.
        mode_number: String mode n of ``fn_vacuum_hz``, an integer of 1 or
            more. Defaults to 1, the fundamental.

    Returns:
        Natural frequency in Hz after pressure correction. Exactly 0.0 when
        the net pressure force just cancels T_0.

    Raises:
        ValueError: If an input is missing, NaN, infinite, outside the
            range above or without an exact value, naming it; or if the net
            internal pressure makes 1 + delta_T / T_0 negative. The string
            then has negative tension, which is outside this model; whether
            the real riser buckles is not decided here (assetutilities #325).
        OverflowError: If the frequency itself exceeds the float range.

    The sign of T_0 + delta_T decides zero and negative tension. It is
    evaluated exactly from the inputs and g = 196133 / 6096 ft/s², so
    floating-point rounding cannot turn an overload into zero or zero into a
    small frequency. Each input enters at its exact value (rationals and
    integers through int of their numerator and denominator, other reals
    through as_integer_ratio), so neither fixed-width NumPy overflow nor a
    float conversion can flip that sign. A real with neither, such as an
    mpmath mpf, raises ValueError rather than entering as a rounded float.
    The exact f_p^2 = g n^2 (T_0 + delta_T) / (4 W L) is then scaled by an
    even power of two, converted to float once and square-rooted, so a
    frequency within the float range is returned even where f_p^2 is not.
    """
    positive, non_negative = _checks.require_positive, _checks.require_non_negative
    f_vac = _exact_number("fn_vacuum_hz", fn_vacuum_hz, positive)
    p_int = _exact_number("internal_pressure_psi", internal_pressure_psi, non_negative)
    p_ext = _exact_number("external_pressure_psi", external_pressure_psi, non_negative)
    area = _exact_number("pipe_cross_section_in2", pipe_cross_section_in2, non_negative)
    length = _exact_number("riser_length_ft", riser_length_ft, positive)
    weight = _exact_number("riser_weight_lbf", riser_weight_lbf, positive)
    if (
        isinstance(mode_number, bool)
        or not isinstance(mode_number, int)
        or mode_number < 1
    ):
        raise ValueError(
            f"mode_number must be an integer of 1 or more, got {mode_number!r}"
        )

    # Net pressure force on the single area (psi * in^2 = lbf). External
    # pressure increases effective tension; internal reduces it.
    # Tension that gives fn_vac in string mode n: T_0 = 4 f^2 L W / (g n^2).
    # Every input is an exact Fraction, so the signed balance T_0 + delta_T
    # is exact and its sign decides zero and negative tension.
    reference_tension = (
        4 * weight * length * f_vac**2 / (_G_FT_PER_S2_EXACT * mode_number**2)
    )
    delta_tension = (p_ext - p_int) * area
    net_force = reference_tension + delta_tension
    if net_force < 0:
        raise ValueError(
            "internal_pressure_psi exceeds external_pressure_psi by so much that "
            f"T_0 + delta_T = {_format_lbf(net_force)} lbf is negative "
            f"(delta_T = {_format_lbf(delta_tension)} lbf): the string tension "
            "is negative, outside the taut-string model, which gives no real "
            "natural frequency (assetutilities #325)"
        )
    if net_force == 0:
        return 0.0

    # f_p^2 = f_vac^2 * (T_0 + delta_T) / T_0 = g n^2 (T_0 + delta_T) / (4 W L),
    # exact and positive here.
    return _sqrt_to_float(
        _G_FT_PER_S2_EXACT * mode_number**2 * net_force / (4 * weight * length)
    )


def _exact_number(name: str, raw: object, require) -> Fraction:
    """Validate ``raw`` with ``require`` and return its exact value.

    Rationals, integers included (Python, NumPy, Fraction), use their own
    numerator and denominator through ``int``, so a fixed-width NumPy integer
    cannot wrap inside the Fraction arithmetic. Other reals use their own
    ``as_integer_ratio`` (float, NumPy floats), so Fraction("0.1") stays 1/10
    rather than the float nearest 0.1. A real with neither, such as mpmath's
    mpf, is refused by name: its float may have dropped part of the value
    and flipped the sign of the balance (review of #5902, rounds 3 to 5).
    The exact value must not be negative even where the float the validator
    saw rounded to -0.0.
    """
    require(name, raw)
    if isinstance(raw, numbers.Rational):
        value = Fraction(int(raw.numerator), int(raw.denominator))
    elif hasattr(raw, "as_integer_ratio"):
        num, den = raw.as_integer_ratio()
        value = Fraction(int(num), int(den))
    else:
        raise ValueError(
            f"{name} must be an exact number (an int, float, Fraction or a type "
            f"with as_integer_ratio), got {type(raw).__name__} {raw!r}"
        )
    if value < 0:
        raise ValueError(f"{name} must be non-negative, got {raw!r}")
    return value


def _sqrt_to_float(square: Fraction) -> float:
    """Square root of a positive exact number, without overflow or underflow.

    Scale by an even power of two so the float conversion is near 1, take the
    root, then restore half the exponent with ``math.ldexp``. The conversion
    and the root each round once; ``ldexp`` is exact unless the result is
    subnormal. A root beyond the float range raises OverflowError.
    """
    exponent = square.numerator.bit_length() - square.denominator.bit_length()
    exponent -= exponent % 2
    scaled = square / 2**exponent if exponent >= 0 else square * 2**-exponent
    return math.ldexp(math.sqrt(float(scaled)), exponent // 2)


def _format_lbf(force: Fraction) -> str:
    """Format a force for an error message without overflowing a float."""
    try:
        return f"{float(force):.6g}"
    except OverflowError:
        return "-inf" if force < 0 else "inf"


def grant_faired_drag_coefficient(
    cd_bare: float,
    reduction_factor: float = 0.7,
) -> float:
    """Compute faired riser drag coefficient per Grant (1977).

    Fairings reduce drag by streamlining the cylinder:
      Cd_faired = reduction_factor * Cd_bare

    Grant (1977) reports approximately 30% drag reduction for straked
    or faired risers (reduction_factor = 0.7).

    Args:
        cd_bare: Drag coefficient for a bare (unfaired) cylinder
            (dimensionless).
        reduction_factor: Fraction of bare Cd retained after fairing.
            Must be in (0, 1]. Defaults to 0.7.

    Returns:
        Drag coefficient for the faired riser (dimensionless).

    Raises:
        ValueError: If cd_bare < 0 or reduction_factor is outside (0, 1].
    """
    _checks.require_non_negative("cd_bare", cd_bare)
    if not 0.0 < reduction_factor <= 1.0:
        raise ValueError(f"reduction_factor must be in (0, 1], got {reduction_factor}")
    return reduction_factor * cd_bare


def jacobsen_suppression_damage_ratio(
    unsuppressed_damage: float,
    suppression_effectiveness: float,
) -> float:
    """Compute fatigue damage ratio after VIV suppression per Jacobsen (1996).

    The residual damage fraction after applying a suppression device is:
      damage_ratio = unsuppressed_damage * (1.0 - suppression_effectiveness)

    where suppression_effectiveness is in [0, 1]:
      0.0 → no suppression (ratio = unsuppressed_damage)
      1.0 → full suppression (ratio = 0)

    Args:
        unsuppressed_damage: Baseline accumulated fatigue damage without
            suppression, a dimensionless Miner sum, zero or more.
        suppression_effectiveness: Fractional reduction in damage, a
            dimensionless fraction in [0, 1].

    Returns:
        Residual fatigue damage after suppression, a dimensionless Miner sum.

    Raises:
        ValueError: If unsuppressed_damage is negative or suppression_effectiveness
            is outside [0, 1], or either is NaN, infinite or missing
            (assetutilities #324); the message names the argument.
    """
    _checks.require_non_negative("unsuppressed_damage", unsuppressed_damage)
    _checks.require_in_range(
        "suppression_effectiveness", suppression_effectiveness, 0.0, 1.0
    )
    return unsuppressed_damage * (1.0 - suppression_effectiveness)


def dsouza_flex_riser_effective_weight(
    weight_in_air_lbf_per_ft: float,
    displaced_fluid_weight_lbf_per_ft: float,
) -> float:
    """Compute unbonded flexible riser effective (submerged) weight per D'Souza (2002).

    The effective weight governs tension distribution and catenary shape:
      w_eff = w_air - w_displaced_fluid

    Args:
        weight_in_air_lbf_per_ft: Riser weight per foot in air (lbf/ft).
        displaced_fluid_weight_lbf_per_ft: Buoyancy per foot from displaced fluid (lbf/ft).

    Returns:
        Effective submerged weight per foot (lbf/ft).
    """
    _checks.require_non_negative("weight_in_air_lbf_per_ft", weight_in_air_lbf_per_ft)
    _checks.require_non_negative(
        "displaced_fluid_weight_lbf_per_ft", displaced_fluid_weight_lbf_per_ft
    )
    return weight_in_air_lbf_per_ft - displaced_fluid_weight_lbf_per_ft


def vandiver_lock_in_velocity(
    natural_frequency_hz: float,
    diameter_ft: float,
    strouhal_number: float = _DEFAULT_STROUHAL,
) -> float:
    """Compute critical current velocity for VIV lock-in per Vandiver (1985).

    Lock-in occurs when the vortex shedding frequency equals the structural
    natural frequency:
      Vc = f_n * D / St

    Args:
        natural_frequency_hz: Structural natural frequency in Hz.
        diameter_ft: Riser outer diameter in feet.
        strouhal_number: Strouhal number (dimensionless). Defaults to 0.2.

    Returns:
        Critical current velocity for lock-in onset in ft/s.

    Raises:
        ValueError: If the frequency, diameter or Strouhal number is not positive and finite.
    """
    _checks.require_positive("natural_frequency_hz", natural_frequency_hz)
    _checks.require_positive("diameter_ft", diameter_ft)
    _checks.require_positive("strouhal_number", strouhal_number)
    return critical_speed(natural_frequency_hz, diameter_ft, strouhal_number)


def miller_mud_column_pressure(
    mud_weight_ppg: float,
    depth_ft: float,
) -> float:
    """Compute mud column hydrostatic pressure per Miller (1985) field unit formula.

    The standard oilfield pressure gradient formula:
      P_psi = 0.052 * mud_weight_ppg * depth_ft

    Miller (1985) investigates this pressure's dynamic effect on riser tension
    during storm hang-off, noting that treating mud as rigid underestimates
    dynamic loads for risers exceeding 2000 ft.

    The factor 0.052 psi/(ppg·ft) is 12 / 231 = 0.051948 (12 in per ft, 231
    in³ per US gallon) rounded up, as in oilfield practice; the rounding adds
    0.1 % to the pressure.

    Args:
        mud_weight_ppg: Drilling mud weight in ppg (pounds per US gallon).
        depth_ft: Depth below surface in feet. Must be non-negative.

    Returns:
        Hydrostatic pressure in psi.

    Raises:
        ValueError: If mud_weight_ppg < 0 or depth_ft < 0.
    """
    _checks.require_non_negative("mud_weight_ppg", mud_weight_ppg)
    _checks.require_non_negative("depth_ft", depth_ft)
    return _MUD_PRESSURE_FACTOR * mud_weight_ppg * depth_ft


def imas_scr_response_amplification(
    current_velocity: float,
    A: float,
    B: float,
) -> float:
    """Compute SCR (Steel Catenary Riser) VIV response amplification per Imas et al.

    The empirical power-law model for SCR response in current:
      response_amplification = A * U^B

    where U is the current velocity, A is a scale coefficient, and B is
    the velocity sensitivity exponent.

    Args:
        current_velocity: Ambient current velocity (ft/s or m/s, consistent with A).
            Must be non-negative.
        A: Empirical amplitude coefficient, in (unit of current_velocity)
            raised to the power -B (for example (m/s)^-B), so that the result
            is dimensionless.
        B: Velocity exponent (sensitivity), dimensionless.

    Returns:
        Response amplification factor, dimensionless.

    Raises:
        ValueError: If any input is non-finite, speed or A is negative, or B is negative at zero speed.

    Reference: Imas et al., "Sensitivity of SCR Response and Fatigue" (OTC),
    as listed in the module header without a year; A and B are the caller's
    fitted coefficients, and the power-law form has not been checked against
    the paper.
    """
    _checks.require_non_negative("current_velocity", current_velocity)
    _checks.require_non_negative("A", A)
    _checks.require_finite("B", B)
    if current_velocity == 0 and B < 0:
        raise ValueError(f"B must be non-negative at zero current_velocity, got {B!r}")
    return A * current_velocity**B


def berner_riser_effective_tension(
    top_tension_lbf: float,
    submerged_weight_lbf_per_ft: float,
    riser_length_ft: float,
    vessel_offset_tension_delta_lbf: float = 0.0,
) -> float:
    """Compute drilling riser effective tension per Berner (1997) method.

    Combines the Stahl (OTC 3902) offshore platform conductor design methodology
    with vessel offset correction for deepwater production risers:

      T_eff = T_top - (w_submerged * L) + delta_tension_from_vessel_offset

    Args:
        top_tension_lbf: Applied top tension at the tensioner in lbf.
        submerged_weight_lbf_per_ft: Riser submerged weight per foot (lbf/ft).
        riser_length_ft: Riser suspended length in feet.
        vessel_offset_tension_delta_lbf: Tension change from vessel offset (lbf).
            Positive = increases effective tension. Defaults to 0.

    Returns:
        Effective tension in lbf at the base of the riser.
    """
    _checks.require_non_negative("top_tension_lbf", top_tension_lbf)
    _checks.require_non_negative("riser_length_ft", riser_length_ft)
    _checks.require_finite("submerged_weight_lbf_per_ft", submerged_weight_lbf_per_ft)
    _checks.require_finite(
        "vessel_offset_tension_delta_lbf", vessel_offset_tension_delta_lbf
    )
    weight = submerged_weight_lbf_per_ft * riser_length_ft
    return (
        effective_tension(top_tension_lbf, weight, 1) + vessel_offset_tension_delta_lbf
    )
