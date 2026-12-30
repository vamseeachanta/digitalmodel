"""Simplified laying criteria for the overbend and the sagbend.

Limits are those DNV-OS-F101 (2012), now DNV-ST-F101, gives for simplified
laying checks, as reproduced in an open-access paper: Yu, Choi, Lee, Do and
Kim (2013), "An optimum design of on-bottom stability of offshore pipelines on
soft clay", Int. J. Naval Archit. Ocean Eng. 5:598-613, Table 5 and the text
above it, doi:10.2478/IJNAOE-2013-0156.

* Overbend: strain limit per steel grade, one for static and one for dynamic
  analysis.
* Sagbend: equivalent stress below 87 % of SMYS, static and dynamic analysis.

The licensed standard was not consulted. Confirm the limits, and that the
simplified criteria may be used at all, against the edition that governs.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from scipy.optimize import brentq

from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v

SOURCE = "https://doi.org/10.2478/IJNAOE-2013-0156"
SOURCE_LOCATOR = "Table 5 and the paragraph above it, p. 605"
# Strain as a fraction: grade -> (static analysis, dynamic analysis).
OVERBEND_STRAIN_LIMITS: dict[str, tuple[float, float]] = {
    "X52": (0.00205, 0.00260),
    "X60": (0.00230, 0.00290),
    "X65": (0.00250, 0.00305),
    "X70": (0.00270, 0.00325),
}
# API 5L PSL2 specified minimum yield strength, MPa.
GRADE_SMYS_PA = {"X52": 360e6, "X60": 415e6, "X65": 450e6, "X70": 485e6}
SAGBEND_STRESS_FRACTION = 0.87
SEAWATER_WEIGHT_N_PER_M3 = 1025.0 * 9.80665


@dataclass(frozen=True)
class Check:
    name: str
    demand: float
    limit: float
    unit: str

    @property
    def utilisation(self) -> float:
        return self.demand / self.limit

    @property
    def passes(self) -> bool:
        return within_limit(self.utilisation, 1)

    def as_dict(self) -> dict:
        return {"name": self.name, "demand": self.demand, "limit": self.limit,
                "unit": self.unit, "utilisation": self.utilisation, "passes": self.passes}


def overbend_check(name: str, *, bending_strain: float, tension_n: float,
                   section: PipeSection, grade: str, analysis: str,
                   dynamic_factor: float = 1.0) -> Check:
    """Bending plus axial strain, times the dynamic factor, against the grade limit.

    ``analysis`` is ``static`` or ``dynamic``. The stinger is taken as near the
    surface, so the wall force equals the lay tension.
    """
    _v.non_negative("bending_strain", bending_strain)
    _v.non_negative("tension_n", tension_n)
    _v.positive("dynamic_factor", dynamic_factor)
    if grade not in OVERBEND_STRAIN_LIMITS:
        raise ValueError(f"grade must be one of {', '.join(OVERBEND_STRAIN_LIMITS)}")
    if section.smys_pa != GRADE_SMYS_PA[grade]:
        raise ValueError(f"Section SMYS does not match grade {grade}")
    if analysis not in ("static", "dynamic"):
        raise ValueError("analysis must be static or dynamic")
    strain = bending_strain + tension_n / section.axial_stiffness_n
    limit = OVERBEND_STRAIN_LIMITS[grade][analysis == "dynamic"]
    return Check(name, strain * dynamic_factor, limit, "strain")


def sagbend_stress(*, bending_strain: float, effective_tension_n: float, depth_m: float,
                   section: PipeSection, seawater_weight_n_per_m3: float = SEAWATER_WEIGHT_N_PER_M3
                   ) -> float:
    """Largest von Mises stress at the outer fibres of an empty pipe, Pa.

    Wall force is the effective tension less the external pressure on the outer
    area; hoop stress is -p*D/(2t). The section stress for a strain follows the
    steel curve of ``section``.
    """
    _v.non_negative("bending_strain", bending_strain)
    _v.finite("effective_tension_n", effective_tension_n)
    _v.non_negative("depth_m", depth_m)
    d, t = section.outer_diameter_m, section.wall_thickness_m
    pressure = _v.positive("seawater_weight_n_per_m3", seawater_weight_n_per_m3) * depth_m
    axial = (effective_tension_n - pressure * math.pi / 4 * d**2) / section.steel_area_m2
    hoop = -pressure * d / (2 * t)
    bending = float(section.stress(bending_strain)[0])
    return max(math.sqrt(s * s + hoop * hoop - s * hoop)
               for s in (axial + bending, axial - bending))


def sagbend_check(name: str, *, bending_strain: float, effective_tension_n: float,
                  depth_m: float, section: PipeSection, dynamic_factor: float = 1.0,
                  seawater_weight_n_per_m3: float = SEAWATER_WEIGHT_N_PER_M3) -> Check:
    """Equivalent stress against 87 % of SMYS.

    ``dynamic_factor`` multiplies the bending strain. As in
    :func:`overbend_check` it must be a finite real scalar above zero; 0, a
    negative value, NaN, infinity, None, a boolean or text is refused.
    """
    _v.non_negative("bending_strain", bending_strain)
    _v.positive("dynamic_factor", dynamic_factor)
    stress = sagbend_stress(bending_strain=bending_strain * dynamic_factor,
                            effective_tension_n=effective_tension_n, depth_m=depth_m,
                            section=section, seawater_weight_n_per_m3=seawater_weight_n_per_m3)
    return Check(name, stress / 1e6, SAGBEND_STRESS_FRACTION * section.smys_pa / 1e6, "MPa")


def sagbend_strain_limit(*, effective_tension_n: float, depth_m: float,
                         section: PipeSection) -> float:
    """Bending strain at which the equivalent stress reaches the limit; 0 if none is left."""
    _v.finite("effective_tension_n", effective_tension_n)
    _v.non_negative("depth_m", depth_m)
    limit = SAGBEND_STRESS_FRACTION * section.smys_pa

    def excess(strain: float) -> float:
        return sagbend_stress(bending_strain=strain, effective_tension_n=effective_tension_n,
                              depth_m=depth_m, section=section) - limit

    if excess(0.0) >= 0:
        return 0.0
    return float(brentq(excess, 0.0, 0.05))
