# ABOUTME: Riser dynamics calculations covering tow-out, VIV, damping, and residual strength.
# ABOUTME: Implements methods from Huse, Norton, Vandiver and Smith.

import math
import numbers
from typing import NoReturn

from digitalmodel.common import _screening as _checks
from digitalmodel.subsea.viv_analysis.models import ADDED_MASS_COEFFICIENTS


def _is_positive_finite(value: object) -> bool:
    """True for a real, finite number above zero (bool and None are not)."""
    return (
        isinstance(value, numbers.Real)
        and not isinstance(value, bool)
        and math.isfinite(value)
        and value > 0.0
    )


def tow_out_catenary_tension(
    submerged_weight: float,
    water_depth: float,
    angle_from_horizontal_deg: float,
) -> float:
    """Horizontal tension of a riser hanging as a catenary from a vessel.

    Inextensible catenary with no bending stiffness, uniform submerged weight
    w, touching down tangentially on a flat seabed a vertical distance d
    below the hang-off, at angle theta from the horizontal at the hang-off:

        T_H = w * d * cos(theta) / (1 - cos(theta))

    Reference: derived here. With the origin at the touchdown point the line is
    y = a (cosh(x / a) - 1), a = T_H / w. At the hang-off the slope is
    tan(theta) = sinh(x / a), so cosh(x / a) = 1 / cos(theta) and
    d = a (1 / cos(theta) - 1). Solving for T_H = w a gives the expression
    above. Units: N/m * m = N.

    The suspended length is s = a tan(theta) = d sin(theta) / (1 - cos(theta)),
    and the vertical tension at the hang-off is T_V = w s = T_H tan(theta).

    Args:
        submerged_weight: Submerged weight per unit length w [N/m].
            Positive and finite.
        water_depth: Vertical distance d from touchdown to hang-off [m].
            Positive and finite.
        angle_from_horizontal_deg: Riser angle from horizontal at the
            hang-off [deg], in (0, 90]. 90 is a vertical hang (T_H = 0).

    Returns:
        Horizontal tension component T_H [N], the same at every point of
        the catenary.

    Raises:
        ValueError: If an input is missing, not finite or out of range; the
            message names the argument.
    """
    if not _is_positive_finite(submerged_weight):
        raise ValueError(
            f"submerged_weight must be positive and finite, got {submerged_weight!r}"
        )
    if not _is_positive_finite(water_depth):
        raise ValueError(
            f"water_depth must be positive and finite, got {water_depth!r}"
        )
    if not (
        _is_positive_finite(angle_from_horizontal_deg)
        and angle_from_horizontal_deg <= 90.0
    ):
        raise ValueError(
            "angle_from_horizontal_deg must be in range (0, 90], "
            f"got {angle_from_horizontal_deg!r}"
        )
    if angle_from_horizontal_deg == 90.0:
        return 0.0
    theta = math.radians(angle_from_horizontal_deg)
    # 1 - cos(theta) rounds to zero at small but nonzero hang-off angles.
    denominator = 2.0 * math.sin(theta / 2.0) ** 2
    return float(submerged_weight * water_depth * math.cos(theta) / denominator)


def hydrodynamic_damping_ratio(
    drag_coefficient: float,
    fluid_density: float,
    diameter: float,
    current_velocity: float,
    mass_per_unit_length: float,
    natural_frequency: float,
) -> float:
    """Compute hydrodynamic damping ratio for a riser in current (Vandiver 1987).

    Formula:
        zeta_h = C_d * rho * D * U / (4 * pi * m * f_n)

    Args:
        drag_coefficient: Drag coefficient C_d (dimensionless).
        fluid_density: Fluid density rho (kg/m^3).
        diameter: Riser outer diameter D (m).
        current_velocity: Far-field current velocity U (m/s).
        mass_per_unit_length: Riser mass per unit length m (kg/m),
            including structural and internal fluid mass.
        natural_frequency: Natural frequency of the mode f_n (Hz).

    Returns:
        Hydrodynamic damping ratio zeta_h (dimensionless).

    Raises:
        ValueError: If any input is non-finite, drag or speed is negative,
            or mass, frequency, density or diameter is not positive.
    """
    _checks.require_positive("mass_per_unit_length", mass_per_unit_length)
    _checks.require_positive("natural_frequency", natural_frequency)
    _checks.require_positive("fluid_density", fluid_density)
    _checks.require_positive("diameter", diameter)
    _checks.require_non_negative("drag_coefficient", drag_coefficient)
    _checks.require_non_negative("current_velocity", current_velocity)
    return (
        drag_coefficient
        * fluid_density
        * diameter
        * current_velocity
        / (4.0 * math.pi * mass_per_unit_length * natural_frequency)
    )


def viv_fatigue_correction_factor(
    correlation_length: float,
    span_length: float,
) -> float:
    """Compute the Huse VIV fatigue correction for short correlation length.

    When the VIV correlation length L_c is shorter than the riser span L,
    the fatigue damage is overestimated by full-span analysis. The Huse
    correction factor eta reduces the effective fatigue damage:
        eta = min(L_c / L, 1.0)

    Args:
        correlation_length: VIV correlation length L_c (m).
        span_length: Riser span (or mode half-wavelength) L (m).

    Returns:
        Correction factor eta, dimensionless (0 < eta <= 1.0).

    Raises:
        ValueError: If either length is not positive.

    Reference: derived here, eta = min(L_c / L, 1) (m / m). The module header
    attributes the correction to Huse, but no paper or year is given in the
    repository, so it is not cited.
    """
    _checks.require_positive("correlation_length", correlation_length)
    _checks.require_positive("span_length", span_length)
    return min(correlation_length / span_length, 1.0)


def norton_drag_coefficient(reynolds_number: float) -> float:
    """Return drag coefficient for a marine riser per Norton (1981) wind tunnel data.

    Norton et al. (1981) wind tunnel tests on inclined cylinders established
    the following empirical drag coefficient values as a function of Reynolds
    number, with a smooth transition through the critical regime:
        Re < 2e5  : C_d = 1.2  (subcritical)
        Re > 5e5  : C_d = 0.5  (supercritical)
        Transition: linear interpolation between the two regimes.

    Args:
        reynolds_number: Reynolds number Re = rho * U * D / mu (dimensionless).

    Returns:
        Drag coefficient C_d (dimensionless).

    Raises:
        ValueError: If reynolds_number is not positive.
    """
    _checks.require_positive("reynolds_number", reynolds_number)
    RE_SUBCRITICAL = 2.0e5
    RE_SUPERCRITICAL = 5.0e5
    CD_SUBCRITICAL = 1.2
    CD_SUPERCRITICAL = 0.5
    if reynolds_number < RE_SUBCRITICAL:
        return CD_SUBCRITICAL
    if reynolds_number > RE_SUPERCRITICAL:
        return CD_SUPERCRITICAL
    fraction = (reynolds_number - RE_SUBCRITICAL) / (RE_SUPERCRITICAL - RE_SUBCRITICAL)
    return CD_SUBCRITICAL + fraction * (CD_SUPERCRITICAL - CD_SUBCRITICAL)


def vandiver_added_mass_coefficient(
    shape: str = "circular",
    kc_number: float = None,
) -> float:
    """Return added mass coefficient for a riser in oscillatory flow (Vandiver 1987).

    Vandiver (1987) established that for circular cylinders in oscillatory
    flow the added mass coefficient is Ca = 1.0, consistent with potential
    flow theory. The KC number and shape arguments are provided for
    extensibility but do not change the result for circular sections.

    Args:
        shape: Cross-section shape; only "circular" is supported, and any
            other value raises ValueError (assetutilities #322).
        kc_number: Keulegan-Carpenter number, dimensionless (optional; does
            not change the result). When given it must be zero or positive
            and finite.

    Returns:
        Added mass coefficient Ca = 1.0 (dimensionless) for circular cylinders.

    Raises:
        ValueError: If shape is not "circular", or kc_number is negative,
            NaN or infinite (assetutilities #322); the message names the argument.
    """
    if shape != "circular":
        raise ValueError(
            f'shape must be "circular" (the only section supported), got {shape!r}'
        )
    if kc_number is not None:
        _checks.require_non_negative("kc_number", kc_number)
    return ADDED_MASS_COEFFICIENTS["infinite_fluid"]


def smith_residual_collapse_factor(ovality: float, k: float = 2.0) -> float:
    """Compute residual collapse pressure reduction factor per Smith (1981).

    Smith et al. (1981) provide an empirical relationship between pipe ovality
    (due to local buckling) and the reduction in collapse pressure capacity:
        eta_r = max(0.0, 1 - k * ovality)
    where ovality = (D_max - D_min) / D_nominal and k ≈ 2.0 from experiments.

    Args:
        ovality: Normalised pipe ovality (D_max - D_min) / D_nominal (dimensionless,
            must be >= 0).
        k: Empirical reduction coefficient, dimensionless (default 2.0 per
            Smith 1981). Zero or positive and finite (assetutilities #323).

    Returns:
        Residual collapse pressure factor eta_r in [0, 1], dimensionless.

    Raises:
        ValueError: If ovality or k is negative, NaN, infinite or missing
            (issues assetutilities #319, assetutilities #323); the message names the argument.
    """
    _checks.require_non_negative("ovality", ovality)
    _checks.require_non_negative("k", k)
    return max(0.0, 1.0 - k * ovality)


def crossflow_psd_amplitude(
    lift_coefficient: float,
    fluid_density: float,
    diameter: float,
    current_velocity: float,
    total_mass_per_unit_length: float,
    natural_frequency: float,
) -> NoReturn:
    """Refused: the cross-flow amplitude expression has no established form.

    Until assetutilities #318 this function returned
    C_L * rho * D * U**2 / (2 * m_total * omega_n) and called it an RMS
    displacement in m. Its units are kg/m^3 * m * m^2/s^2 / (kg/m * 1/s)
    = m/s, a velocity, and no source was named ("PSD-based formulation").
    A displacement needs a further 1/omega_n and a damping term (for a
    resonant single-degree-of-freedom response, F0 / (2 zeta m omega_n^2)),
    and an RMS from a spectrum also needs the lift spectrum; neither is an
    input, so the intended formula cannot be recovered from the code.

    The function now refuses every call rather than return a number in the
    wrong unit. The signature is kept so that callers get this message.

    Args:
        lift_coefficient: Lift coefficient C_L (dimensionless).
        fluid_density: Fluid density rho_f [kg/m^3].
        diameter: Riser outer diameter D [m].
        current_velocity: Current velocity U [m/s].
        total_mass_per_unit_length: Total mass per unit length m_total [kg/m].
        natural_frequency: Natural frequency f_n [Hz].

    Returns:
        Nothing; the function always raises.

    Raises:
        NotImplementedError: Always (assetutilities #318).

    Reference: not established. no source for the former expression was found (assetutilities #318).
    """
    raise NotImplementedError(
        "crossflow_psd_amplitude is withdrawn (assetutilities #318): the former "
        "expression C_L*rho*D*U**2/(2*m_total*omega_n) is a velocity in m/s, not a "
        "displacement, and no source establishes the intended formula. A resonant "
        "amplitude needs a damping ratio, which this function does not take."
    )
