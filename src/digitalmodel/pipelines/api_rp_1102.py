"""API RP 1102 (2017) crossing check: stress combination and allowable checks.

Part of #4670. This module combines stress components that the caller
supplies; it does not yet compute the earth load stress S_He or the cyclic
live-load stresses dS_H and dS_L, because those need the stiffening and
geometry factors read from the standard's figures. The equation forms below
are the ones commonly published for API RP 1102 Section 4.8 (assumed; not
checked against the 2017 edition text):

* internal pressure hoop stress (mean-diameter Barlow): S_Hi = p (D - t_w) / (2 t_w)
* S1 = S_He + dS_H + S_Hi                        (circumferential)
* S2 = dS_L - E_s alpha_T (T2 - T1) + nu_s (S_He + S_Hi)   (longitudinal)
* S3 = -p                                        (radial)
* S_eff = sqrt(((S1 - S2)^2 + (S2 - S3)^2 + (S3 - S1)^2) / 2) <= F * SMYS
* S_Hi <= F * SMYS

Units: any consistent stress unit (psi or MPa) and any consistent length
unit. Every input must be a real, finite scalar (Python or NumPy); booleans,
NaN, None, complex, masked, datetime, timedelta and text are refused.
"""

from dataclasses import dataclass
from math import sqrt

from digitalmodel.common import validate


def barlow_hoop_stress(pressure, outside_diameter, wall_thickness) -> float:
    """Return S_Hi = p (D - t_w) / (2 t_w).

    Domain: pressure >= 0, outside_diameter > 0, 0 < wall_thickness < D / 2.
    """
    p = validate.non_negative("pressure", pressure)
    d = validate.positive("outside_diameter", outside_diameter)
    t = validate.in_range("wall_thickness", wall_thickness, 0.0, d / 2,
                          low_inclusive=False, high_inclusive=False)
    return p * (d - t) / (2.0 * t)


@dataclass(frozen=True)
class CrossingStressResult:
    hoop_pressure_stress: float
    s1: float
    s2: float
    s3: float
    effective_stress: float
    allowable_stress: float
    effective_utilisation: float
    hoop_utilisation: float

    @property
    def passes(self) -> bool:
        return self.effective_utilisation <= 1.0 and self.hoop_utilisation <= 1.0


def crossing_stress_check(
    *, outside_diameter, wall_thickness, pressure, earth_load_stress,
    cyclic_hoop_stress, cyclic_longitudinal_stress, smys, design_factor,
    thermal_stress=0.0, poisson_ratio=0.3,
) -> CrossingStressResult:
    """Combine the crossing stresses and check them against F * SMYS.

    Domain: earth_load_stress, cyclic_hoop_stress and
    cyclic_longitudinal_stress >= 0; smys > 0; 0 < design_factor <= 1;
    thermal_stress = E_s alpha_T (T2 - T1), any finite value (positive for a
    temperature rise); 0 <= poisson_ratio < 0.5. Pipe and pressure domains as
    in ``barlow_hoop_stress``.
    """
    s_hi = barlow_hoop_stress(pressure, outside_diameter, wall_thickness)
    p = validate.non_negative("pressure", pressure)
    s_he = validate.non_negative("earth_load_stress", earth_load_stress)
    ds_h = validate.non_negative("cyclic_hoop_stress", cyclic_hoop_stress)
    ds_l = validate.non_negative("cyclic_longitudinal_stress", cyclic_longitudinal_stress)
    yield_strength = validate.positive("smys", smys)
    factor = validate.in_range("design_factor", design_factor, 0.0, 1.0, low_inclusive=False)
    thermal = validate.finite("thermal_stress", thermal_stress)
    nu = validate.in_range("poisson_ratio", poisson_ratio, 0.0, 0.5, high_inclusive=False)

    s1 = s_he + ds_h + s_hi
    s2 = ds_l - thermal + nu * (s_he + s_hi)
    s3 = -p
    s_eff = sqrt(((s1 - s2) ** 2 + (s2 - s3) ** 2 + (s3 - s1) ** 2) / 2.0)
    allowable = factor * yield_strength
    return CrossingStressResult(
        hoop_pressure_stress=s_hi, s1=s1, s2=s2, s3=s3, effective_stress=s_eff,
        allowable_stress=allowable, effective_utilisation=s_eff / allowable,
        hoop_utilisation=s_hi / allowable,
    )
