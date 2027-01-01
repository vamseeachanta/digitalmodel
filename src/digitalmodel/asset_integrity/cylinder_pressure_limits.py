"""Cylinder pressure limits and algebraic inverse thickness/stress demands.

Basis: a legacy engineering workbook, API 579, ``Eqn 2C.9`` through
``Eqn 2C.20``. The edition is not stated. API RP 16Q is also named:
clause not stated in source. These are equation calculations, not a complete
fitness-for-service assessment or a service decision.

Inputs and results use metres, pascals and dimensionless ratios. The existing
ASMEThicknessCalc owns rational hoop thickness/capacity. Its mm/MPa boundary
uses digitalmodel.units.ureg. No alternative unit converter is implemented.

Let r = inner radius, t = available wall, u = supplemental thickness,
h = t-u, p = pressure, S = allowable stress, E = joint efficiency, and k =
caller-supplied longitudinal pressure coefficient. The pressure equations are:

* rational hoop: p = S*E*t/(r + c*t), via the existing implementation;
* logarithmic hoop: p = S*E*ln(1+t/r), ``Eqn 2C.13``;
* rational longitudinal: p = 2*S*E*h/(r-k*h), ``Eqn 2C.16``;
* thick longitudinal: p = S*E*((1+h/r)**2-1), ``Eqn 2C.19``.

Thickness and stress demands are algebraic inverses of those equations.
``Eqn 2C.12`` / ``Eqn 2C.18`` label the thick thickness demands;
``Eqn 2C.11``, ``Eqn 2C.14``, ``Eqn 2C.17``, ``Eqn 2C.20`` label
stress demands. In the source, two hoop stress formulas use allowable stress
as the pressure numerator; the rational longitudinal thickness uses allowable
stress instead of pressure. Those inconsistent references are not reproduced.
The well-formed local pressure branches select rational at equality. The
malformed general thickness IF expressions are not used.

Input gaps: edition and governing applicability; qualified material stress,
joint efficiency and supplemental-load thickness; longitudinal coefficient
and branch transition ratios; API RP 16Q clause. All such numerical inputs
are required, without defaults. Governing citations must be qualified and
wired upstream by the caller; no verified standards constants are supplied.

Limits: positive radius/wall/stress, nonnegative pressure/supplement, E in
(0,1], h>0, positive rational denominators. No temperature correction,
external pressure, fatigue, fracture, flaw interaction, section properties
or combined-load acceptance is established. Both equation families are
reported for auditing; branch selection is explicit and caller controlled.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from decimal import Decimal
from fractions import Fraction

import numpy as np

from digitalmodel.ansys.pressure_vessel import ASMEThicknessCalc
from digitalmodel.common.validate import real
from digitalmodel.units import ureg


def _finite(name: str, value: float, *, positive: bool) -> float:
    try:
        number = real(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f'{name} must be a finite number') from exc
    if not math.isfinite(number) or number < 0 or (positive and number == 0):
        raise ValueError(f'{name} must be finite and ' + ('positive' if positive else 'nonnegative'))
    return number


@dataclass(frozen=True)
class CylinderPressureInputs:
    """Finite real SI scalars, positive except for nonnegative pressure and supplement.

    Efficiency is at most one. The supplement must leave a positive wall
    representable as a float. Thicknesses must supply an integer ratio
    (int, float, Decimal, Fraction, NumPy integer or float, or numeric
    zero-dimensional array). Both are stored as fractions if either loses
    precision as a float. Nonzero Decimal thicknesses must be at least
    1e-20000 m in magnitude to bound expansion of tiny exponents.
    """

    inner_radius_m: float
    wall_thickness_m: float | Fraction
    pressure_pa: float
    allowable_stress_pa: float
    joint_efficiency_ratio: float
    supplemental_thickness_m: float | Fraction
    longitudinal_pressure_coefficient_ratio: float

    def __post_init__(self) -> None:
        for name in ('inner_radius_m', 'allowable_stress_pa',
                     'joint_efficiency_ratio', 'longitudinal_pressure_coefficient_ratio'):
            object.__setattr__(self, name, _finite(name, getattr(self, name), positive=True))
        object.__setattr__(self, 'pressure_pa', _finite('pressure_pa', self.pressure_pa, positive=False))
        if self.joint_efficiency_ratio > 1:
            raise ValueError('joint_efficiency_ratio must not exceed 1')

        # Keep both operands exact across dataclasses.replace, even when only
        # one loses precision. Mixing a Fraction with a float rounds too soon.
        thicknesses = []
        for name in ('wall_thickness_m', 'supplemental_thickness_m'):
            value = getattr(self, name)
            number = _finite(name, value, positive=name == 'wall_thickness_m')
            if isinstance(value, Decimal) and value and value.adjusted() < -20_000:
                raise ValueError(f'{name} is below the supported decimal range')
            scalar = value.item() if isinstance(value, (np.generic, np.ndarray)) else value
            if not hasattr(scalar, 'as_integer_ratio'):
                raise ValueError(f'{name} must have an exact integer ratio')
            numerator, denominator = scalar.as_integer_ratio()
            thicknesses.append(Fraction(int(numerator), int(denominator)))
            object.__setattr__(self, name, number)
        wall, supplement = thicknesses
        if supplement < 0:
            raise ValueError('supplemental_thickness_m must be nonnegative')
        if supplement >= wall:
            raise ValueError('supplemental thickness consumes the available wall')
        if float(wall - supplement) == 0:
            raise ValueError('remaining wall is below the float range')
        if wall != self.wall_thickness_m or supplement != self.supplemental_thickness_m:
            object.__setattr__(self, 'wall_thickness_m', wall)
            object.__setattr__(self, 'supplemental_thickness_m', supplement)
        if self.allowable_stress_pa * self.joint_efficiency_ratio == 0:
            raise ValueError('factored allowable stress underflows to zero')


@dataclass(frozen=True)
class PressureEquationResult:
    """Capacity at available wall and demands at the specified pressure."""

    rational_required_thickness_m: float
    rational_pressure_limit_pa: float
    rational_required_allowable_stress_pa: float
    thick_required_thickness_m: float
    thick_pressure_limit_pa: float
    thick_required_allowable_stress_pa: float

    def __post_init__(self) -> None:
        if any(not math.isfinite(value) or value < 0 for value in self.__dict__.values()):
            raise ValueError('pressure equation result is nonfinite or negative')


@dataclass(frozen=True)
class SelectedPressureLimits:
    """Selected directional capacities; no acceptance decision is supplied."""

    hoop_pressure_limit_pa: float
    longitudinal_pressure_limit_pa: float


def hoop_pressure_limits(inputs: CylinderPressureInputs) -> PressureEquationResult:
    """Calculate the hoop family, API 579 ``Eqn 2C.9``–``Eqn 2C.14``.

    Use the full wall of validated cylinder inputs, rounded to float.
    Rational thickness/capacity delegate to ASMEThicknessCalc. The required
    stress scales S by p/capacity because capacity is linear in S. Logarithmic
    thickness is r*expm1(p/(S*E)); stress is p/(E*log1p(t/r)).
    """
    if not isinstance(inputs, CylinderPressureInputs):
        raise ValueError('inputs must be CylinderPressureInputs')
    x = inputs
    # Conversion to MPa can round a zero denominator to a positive value.
    factored_stress = x.allowable_stress_pa * x.joint_efficiency_ratio
    if factored_stress <= 0.6 * x.pressure_pa:
        raise ValueError('nonpositive rational hoop denominator')
    r_mm = ureg.Quantity(x.inner_radius_m, 'm').to('mm').magnitude
    wall = float(x.wall_thickness_m)
    t_mm = ureg.Quantity(wall, 'm').to('mm').magnitude
    p_mpa = ureg.Quantity(x.pressure_pa, 'Pa').to('MPa').magnitude
    s_mpa = ureg.Quantity(x.allowable_stress_pa, 'Pa').to('MPa').magnitude
    calc = ASMEThicknessCalc()
    # The existing API has no denominator guard; check its result before use.
    try:
        thickness_mm = calc.ug27_cylindrical_shell(
            p_mpa, r_mm, s_mpa, x.joint_efficiency_ratio, 0.0,
        )['t_required_mm']
    except ZeroDivisionError as exc:
        raise ValueError('nonpositive rational hoop denominator') from exc
    if thickness_mm < 0 or not math.isfinite(thickness_mm):
        raise ValueError('nonpositive rational hoop denominator')
    capacity_mpa = calc.calculate_mawp(t_mm, r_mm, s_mpa, x.joint_efficiency_ratio, 0.0)
    capacity_pa = ureg.Quantity(capacity_mpa, 'MPa').to('Pa').magnitude
    logarithm = math.log1p(wall / x.inner_radius_m)
    return PressureEquationResult(
        rational_required_thickness_m=ureg.Quantity(thickness_mm, 'mm').to('m').magnitude,
        rational_pressure_limit_pa=capacity_pa,
        rational_required_allowable_stress_pa=x.allowable_stress_pa * x.pressure_pa / capacity_pa,
        thick_required_thickness_m=x.inner_radius_m * math.expm1(x.pressure_pa / factored_stress),
        thick_pressure_limit_pa=factored_stress * logarithm,
        thick_required_allowable_stress_pa=x.pressure_pa / (x.joint_efficiency_ratio * logarithm),
    )


def longitudinal_pressure_limits(inputs: CylinderPressureInputs) -> PressureEquationResult:
    """Calculate API 579 ``Eqn 2C.15``–``Eqn 2C.20`` by pressure inversion.

    Eqn 2C.16 is inverted to t = p*r/(2*S*E+k*p)+u. This resolves the
    inconsistent numerator reference in the source thickness expression.
    The thick inverse uses q/(sqrt(1+q)+1) to retain small-pressure accuracy.
    For validated cylinder inputs, round the remaining wall once after
    subtraction. Its radius ratio must remain positive and r must exceed
    k*h beyond a relative tolerance of 1e-9. Both stress denominators
    must remain positive after rounding.
    """
    if not isinstance(inputs, CylinderPressureInputs):
        raise ValueError('inputs must be CylinderPressureInputs')
    x = inputs
    r = x.inner_radius_m
    h = float(x.wall_thickness_m - x.supplemental_thickness_m)
    k = x.longitudinal_pressure_coefficient_ratio
    denominator = r - k * h
    if math.isclose(r, k * h, rel_tol=1e-9) or denominator <= 0:
        raise ValueError('nonpositive rational longitudinal denominator')
    se = x.allowable_stress_pa * x.joint_efficiency_ratio
    q = x.pressure_pa / se
    thickness_ratio = h / r
    if thickness_ratio == 0:
        raise ValueError('longitudinal wall ratio is below the float range')
    thick_factor = thickness_ratio * (2 + thickness_ratio)
    rational_divisor = 2 * x.joint_efficiency_ratio * h
    thick_divisor = x.joint_efficiency_ratio * thick_factor
    if rational_divisor == 0 or thick_divisor == 0:
        raise ValueError('longitudinal stress denominator underflows to zero')
    return PressureEquationResult(
        rational_required_thickness_m=x.pressure_pa * r / (2 * se + k * x.pressure_pa) + x.supplemental_thickness_m,
        rational_pressure_limit_pa=2 * se * h / denominator,
        rational_required_allowable_stress_pa=x.pressure_pa * denominator / rational_divisor,
        thick_required_thickness_m=r * q / (math.sqrt(1 + q) + 1) + x.supplemental_thickness_m,
        thick_pressure_limit_pa=se * thick_factor,
        thick_required_allowable_stress_pa=x.pressure_pa / thick_divisor,
    )


def select_pressure_limits(
    inputs: CylinderPressureInputs, *,
    hoop_transition_ratio: float,
    longitudinal_transition_ratio: float,
) -> SelectedPressureLimits:
    """Select rational at p/(S*E) <= transition, otherwise the thick family.

    Source: a legacy engineering workbook, API 579; clause not stated in
    source for these branch expressions. Transition ratios are required
    caller inputs. Family functions require positive rational denominators
    even when a thick branch is selected, because both families are evaluated.
    """
    hoop_transition_ratio = _finite('hoop_transition_ratio', hoop_transition_ratio, positive=True)
    longitudinal_transition_ratio = _finite(
        'longitudinal_transition_ratio', longitudinal_transition_ratio, positive=True,
    )
    hoop = hoop_pressure_limits(inputs)
    longitudinal = longitudinal_pressure_limits(inputs)
    # Compare in pressure units to preserve equality at a supplied threshold.
    se = inputs.allowable_stress_pa * inputs.joint_efficiency_ratio
    return SelectedPressureLimits(
        hoop.rational_pressure_limit_pa if inputs.pressure_pa <= hoop_transition_ratio * se else hoop.thick_pressure_limit_pa,
        longitudinal.rational_pressure_limit_pa if inputs.pressure_pa <= longitudinal_transition_ratio * se else longitudinal.thick_pressure_limit_pa,
    )
