"""Wind-induced vibration screening of slender cables, stays and slings.

Screening relations for a single taut cable or a group of cables in wind,
following the definitions of FHWA-HRT-05-083, *Wind-Induced Vibration of
Stay Cables* (Kumarasena et al., 2007):

* cable Scruton number (mass-damping parameter) ``Sc = m zeta / (rho D**2)``
  with ``zeta`` the damping ratio. Note the absence of the factor ``2 delta``
  or ``4 pi`` used in other codes (compare
  :func:`digitalmodel.wind.vortex.scruton_number`);
* the FHWA mass-damping criterion (Ch. 4): ``Sc > 10`` in general, and
  ``Sc > 5`` only for regularly spaced single cables with an effective
  surface treatment against rain-wind vibration. Closely spaced parallel
  stays, cable groups and unusual geometry need separate evaluation; the
  reduced criterion does not apply to them. :func:`fhwa_mass_damping_category` maps a Scruton
  number to three labels; those labels are a workbook screening heuristic,
  not FHWA probability classes (limits are arguments);
* critical speed of dry inclined galloping or wake galloping,
  ``U_crit = c f D sqrt(Sc)``, with ``c`` about 40 for dry inclined galloping
  (Saito et al.) and, for wake galloping of cable groups, 25 or 80 depending
  on the cable spacing (FHWA Ch. 3); ``c`` is an argument;
* reduced velocity ``U / (f D)`` and Reynolds number ``U D / nu``;
* the vortex-resonance amplitude of a taut cable vibrating in a sine mode,
  ``y0 / D = c (C_L / Sc) (1 / St)**2``. Equating the modal lift work
  ``0.5 rho U**2 D C_L`` (uniform over the span, modal factor ``4 / pi``) to
  the damping ``2 zeta k`` at lock-in ``U = f D / St`` gives
  ``c = (4 / pi) / (16 pi**2) = 1 / (4 pi**3) = 0.00806``; Blevins,
  *Flow-Induced Vibration* (1990), Ch. 3, sinusoidal-lift model. The
  default is the exact value; give ``coefficient`` to use a rounded one;
* effective inclination of a cable from its inclinations seen in two
  orthogonal vertical planes and the ellipticity ``1 / sin(theta)`` of its
  horizontal section.

The lock-in wind speed ``U = f D / St`` is
:func:`digitalmodel.wind.vortex.critical_speed`; taut-cable frequencies are in
:mod:`digitalmodel.subsea.viv_analysis.tensioned_beam_modes`.
"""

from __future__ import annotations

import math

__all__ = [
    "VORTEX_AMPLITUDE_COEFFICIENT",
    "cable_scruton_number",
    "fhwa_mass_damping_category",
    "galloping_critical_speed",
    "reduced_velocity",
    "reynolds_number",
    "vortex_resonance_amplitude",
    "effective_inclination_deg",
    "horizontal_section_ellipticity",
]

VORTEX_AMPLITUDE_COEFFICIENT = 1.0 / (4.0 * math.pi**3)


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def _positive(name: str, value: float) -> float:
    value = _finite(name, value)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return value


def _non_negative(name: str, value: float) -> float:
    value = _finite(name, value)
    if value < 0.0:
        raise ValueError(f"{name} must be non-negative, got {value!r}")
    return value


def cable_scruton_number(mass_per_length: float, damping_ratio: float, air_density: float, diameter: float) -> float:
    """Cable Scruton number ``m zeta / (rho D**2)`` (FHWA-HRT-05-083 definition)."""
    return (
        _positive("mass_per_length", mass_per_length)
        * _non_negative("damping_ratio", damping_ratio)
        / (_positive("air_density", air_density) * _positive("diameter", diameter) ** 2)
    )


def fhwa_mass_damping_category(scruton: float, upper: float = 10.0, lower: float = 5.0) -> str:
    """Screening label for a cable Scruton number (a heuristic, not an FHWA category).

    Returns ``"unlikely"`` above ``upper``, ``"possible"`` above ``lower`` and
    ``"probable"`` otherwise (large-amplitude vibration of inclined cables).
    The FHWA guide (Ch. 4) states ``Sc > 10`` as the general criterion and
    ``Sc > 5`` only for regularly spaced single cables with an effective
    surface treatment against rain-wind vibration; closely spaced parallel
    stays, cable groups and unusual geometry need separate evaluation, and the
    default ``lower = 5`` boundary does not apply to them. The three labels
    between and beyond those values are a workbook screening convention, not
    probability classes from the guide.
    """
    sc = _non_negative("scruton", scruton)
    if sc > upper:
        return "unlikely"
    if sc > lower:
        return "possible"
    return "probable"


def galloping_critical_speed(constant: float, frequency: float, diameter: float, scruton: float) -> float:
    """Critical speed of dry inclined or wake galloping, ``U = c f D sqrt(Sc)``."""
    return (
        _positive("constant", constant)
        * _positive("frequency", frequency)
        * _positive("diameter", diameter)
        * math.sqrt(_non_negative("scruton", scruton))
    )


def reduced_velocity(speed: float, frequency: float, diameter: float) -> float:
    """Reduced velocity ``U / (f D)``."""
    return _finite("speed", speed) / (_positive("frequency", frequency) * _positive("diameter", diameter))


def reynolds_number(speed: float, diameter: float, kinematic_viscosity: float) -> float:
    """Reynolds number ``U D / nu``."""
    return _finite("speed", speed) * _positive("diameter", diameter) / _positive("kinematic_viscosity", kinematic_viscosity)


def vortex_resonance_amplitude(
    diameter: float,
    lift_coefficient: float,
    scruton: float,
    strouhal: float,
    coefficient: float = VORTEX_AMPLITUDE_COEFFICIENT,
) -> float:
    """Vortex-resonance amplitude of a taut cable, ``y0 = c D (C_L / Sc) (1 / St)**2``.

    Same length unit as ``diameter``.
    """
    return (
        _positive("coefficient", coefficient)
        * _positive("diameter", diameter)
        * _non_negative("lift_coefficient", lift_coefficient)
        / _positive("scruton", scruton)
        * (1.0 / _positive("strouhal", strouhal)) ** 2
    )


def effective_inclination_deg(inclination_a_deg: float, inclination_b_deg: float) -> float:
    """Inclination to the horizontal of a line seen at two angles in orthogonal vertical planes.

    A line rising at ``a`` in one vertical plane and at ``b`` in the
    perpendicular vertical plane has direction ``(cot a, cot b, 1)``, so
    ``tan(theta) = 1 / sqrt(cot(a)**2 + cot(b)**2)``.
    """
    a = math.radians(_finite("inclination_a_deg", inclination_a_deg))
    b = math.radians(_finite("inclination_b_deg", inclination_b_deg))
    if not (0.0 < a <= math.pi / 2 and 0.0 < b <= math.pi / 2):
        raise ValueError("inclinations must be in (0, 90] degrees")
    s = math.sqrt(math.tan(a) ** -2 + math.tan(b) ** -2)
    return math.degrees(math.atan(1.0 / s)) if s > 0.0 else 90.0


def horizontal_section_ellipticity(inclination_deg: float) -> float:
    """Ratio of major axis to diameter of the horizontal section of an inclined cylinder, ``1 / sin(theta)``."""
    theta = math.radians(_finite("inclination_deg", inclination_deg))
    if not (0.0 < theta <= math.pi / 2):
        raise ValueError("inclination must be in (0, 90] degrees")
    return 1.0 / math.sin(theta)
