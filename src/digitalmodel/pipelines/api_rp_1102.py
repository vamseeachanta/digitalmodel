"""API RP 1102 crossing stresses: effective-stress and hoop-stress checks only.

Basis: API RP 1102, 7th edition (December 2007), with Errata 5. Later
reaffirmation years are not checked. Part of #4670.

NOT a full RP 1102 crossing check. This module evaluates two of the
standard's checks, the effective (von Mises) stress and the internal-pressure
hoop stress. It does not evaluate the girth-weld fatigue check (dS_L) or the
longitudinal-weld fatigue check (dS_H) against their endurance limits, so a
crossing that passes here can still fail RP 1102. The result's verdict is
named ``stress_checks_pass`` for that reason.

It also does not compute the earth load stress S_He or the cyclic live-load
stresses dS_H and dS_L, because those need the stiffening and geometry
factors read from the standard's figures; the caller supplies them.

The equation forms below are the ones commonly published for API RP 1102
Section 4.8 (assumed; not checked against the standard's text):

* internal pressure hoop stress (mean diameter), used in S1 and S2:
  S_Hi = p (D - t_w) / (2 t_w)
* Barlow hoop stress (outside diameter), used in the hoop check:
  S_Hb = p D / (2 t_w)
* S1 = S_He + dS_H + S_Hi                        (circumferential)
* S2 = dS_L - E_s alpha_T (T2 - T1) + nu_s (S_He + S_Hi)   (longitudinal)
* S3 = -p                                        (radial)
* S_eff = sqrt(((S1 - S2)^2 + (S2 - S3)^2 + (S3 - S1)^2) / 2) <= F * SMYS
* Barlow hoop check: S_Hb = p D / (2 t_w) <= F * E * T * SMYS, with E the
  longitudinal joint factor and T the temperature derating factor (both
  default 1.0). This is the form of the design-pressure formula in 49 CFR
  192.105(a), P = (2 S t / D) F E T, and 195.106(a), P = (2 S t / D) E F,
  with D the nominal outside diameter. That RP 1102 itself uses this form
  and applies E and T is assumed, not checked against the standard's text.

Units: any consistent stress unit (psi or MPa) and any consistent length
unit. Every input must be a real, finite scalar (Python or NumPy, including
NumPy integers and 0-d arrays); booleans, NaN, None, complex, masked,
datetime, timedelta, text and 1-element or larger arrays are refused. Inputs
whose results overflow a float raise ValueError. The effective stress is
computed scaled, so finite principal stresses of any size neither overflow
nor underflow in it.
"""

from dataclasses import dataclass
from math import isfinite, sqrt

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit


def _finite_result(name: str, value: float) -> float:
    if not isfinite(value):
        raise ValueError(f"{name} is not finite ({value}); the inputs are out of the float range")
    return value + 0.0  # turn -0.0 into 0.0


def _pipe(pressure, outside_diameter, wall_thickness):
    p = validate.non_negative("pressure", pressure)
    d = validate.positive("outside_diameter", outside_diameter)
    t = validate.in_range("wall_thickness", wall_thickness, 0.0, d / 2,
                          low_inclusive=False, high_inclusive=False)
    return p, d, t


def mean_diameter_hoop_stress(pressure, outside_diameter, wall_thickness) -> float:
    """Return S_Hi = p (D - t_w) / (2 t_w), the hoop term of S1 and S2.

    Domain: pressure >= 0, outside_diameter > 0, 0 < wall_thickness < D / 2,
    and a finite result.
    """
    p, d, t = _pipe(pressure, outside_diameter, wall_thickness)
    return _finite_result("hoop_pressure_stress", p * (d - t) / (2.0 * t))


def barlow_hoop_stress(pressure, outside_diameter, wall_thickness) -> float:
    """Return the Barlow hoop stress S_Hb = p D / (2 t_w), with D the outside diameter.

    Domain as in ``mean_diameter_hoop_stress``.
    """
    p, d, t = _pipe(pressure, outside_diameter, wall_thickness)
    return _finite_result("barlow_hoop_stress", p * d / (2.0 * t))


def _von_mises(s1: float, s2: float, s3: float) -> float:
    # Scale by the largest difference so that the squares neither overflow
    # nor underflow for any finite principal stresses.
    a, b, c = s1 - s2, s2 - s3, s3 - s1
    m = max(abs(a), abs(b), abs(c))
    if m == 0.0:
        return 0.0
    return m * sqrt(((a / m) ** 2 + (b / m) ** 2 + (c / m) ** 2) / 2.0)


@dataclass(frozen=True)
class CrossingStressResult:
    """Effective- and hoop-stress results. Fatigue checks are not evaluated.

    ``hoop_pressure_stress`` is the mean-diameter S_Hi used in S1 and S2;
    ``barlow_hoop_stress`` is p D / (2 t_w), the stress the hoop check uses;
    ``hoop_allowable_stress`` is F * E * T * SMYS.
    """

    hoop_pressure_stress: float
    barlow_hoop_stress: float
    s1: float
    s2: float
    s3: float
    effective_stress: float
    allowable_stress: float
    hoop_allowable_stress: float
    effective_utilisation: float
    hoop_utilisation: float

    @property
    def stress_checks_pass(self) -> bool:
        """True when S_eff <= F * SMYS and p D / (2 t_w) <= F * E * T * SMYS.

        This is NOT an RP 1102 crossing pass: the girth-weld (dS_L) and
        longitudinal-weld (dS_H) fatigue checks are not evaluated. Each stress
        is compared with its allowable by ``within_limit``: equality is judged
        to 1e-9 relative, so a pipe at exactly its design pressure passes
        although rounding can make the utilisation read 1.0000000000000002.
        """
        return (within_limit(self.effective_stress, self.allowable_stress)
                and within_limit(self.barlow_hoop_stress, self.hoop_allowable_stress))


def crossing_stress_check(
    *, outside_diameter, wall_thickness, pressure, earth_load_stress,
    cyclic_hoop_stress, cyclic_longitudinal_stress, smys, design_factor,
    thermal_stress=0.0, poisson_ratio=0.3, joint_factor=1.0,
    temperature_factor=1.0,
) -> CrossingStressResult:
    """Combine the crossing stresses; check S_eff <= F*SMYS and pD/(2t_w) <= F*E*T*SMYS.

    The fatigue checks are not evaluated (see the module docstring).

    Domain: earth_load_stress, cyclic_hoop_stress and
    cyclic_longitudinal_stress >= 0; smys > 0; 0 < design_factor <= 1;
    0 < joint_factor <= 1; 0 < temperature_factor <= 1; thermal_stress = E_s alpha_T (T2 - T1), any finite
    value (positive for a temperature rise); 0 <= poisson_ratio < 0.5; F * SMYS
    and F * E * T * SMYS must be greater than zero as floats, and every result
    finite. Pipe and pressure domains as in ``mean_diameter_hoop_stress``.
    """
    s_hi = mean_diameter_hoop_stress(pressure, outside_diameter, wall_thickness)
    s_hb = barlow_hoop_stress(pressure, outside_diameter, wall_thickness)
    p = validate.non_negative("pressure", pressure)
    s_he = validate.non_negative("earth_load_stress", earth_load_stress)
    ds_h = validate.non_negative("cyclic_hoop_stress", cyclic_hoop_stress)
    ds_l = validate.non_negative("cyclic_longitudinal_stress", cyclic_longitudinal_stress)
    yield_strength = validate.positive("smys", smys)
    factor = validate.in_range("design_factor", design_factor, 0.0, 1.0, low_inclusive=False)
    thermal = validate.finite("thermal_stress", thermal_stress)
    nu = validate.in_range("poisson_ratio", poisson_ratio, 0.0, 0.5, high_inclusive=False)
    joint = validate.in_range("joint_factor", joint_factor, 0.0, 1.0, low_inclusive=False)
    temp = validate.in_range("temperature_factor", temperature_factor, 0.0, 1.0,
                             low_inclusive=False)

    allowable = factor * yield_strength
    hoop_allowable = factor * joint * temp * yield_strength
    if allowable <= 0.0 or hoop_allowable <= 0.0:
        raise ValueError(
            f"design_factor * joint_factor * temperature_factor * smys underflows to zero "
            f"(F={factor}, E={joint}, T={temp}, SMYS={yield_strength})")

    s1 = _finite_result("s1", s_he + ds_h + s_hi)
    s2 = _finite_result("s2", ds_l - thermal + nu * (s_he + s_hi))
    s3 = 0.0 - p
    s_eff = _finite_result("effective_stress", _von_mises(s1, s2, s3))
    return CrossingStressResult(
        hoop_pressure_stress=s_hi, barlow_hoop_stress=s_hb, s1=s1, s2=s2, s3=s3, effective_stress=s_eff,
        allowable_stress=allowable, hoop_allowable_stress=hoop_allowable,
        effective_utilisation=s_eff / allowable,
        hoop_utilisation=s_hb / hoop_allowable,
    )
