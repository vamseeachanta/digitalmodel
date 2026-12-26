"""Arc-flash incident energy and boundary by the Ralph Lee method (screening).

Engine of the planned Deckhand MCP tool ``arc_flash_incident_energy``
(issue #8056). This module holds only the Ralph Lee theoretical method, the
stated fallback above the IEEE 1584 empirical voltage range.

Method
------
- Incident energy ``E = 2.142e6 V I_bf t / D^2`` [J/cm2], with ``V`` the
  system line-to-line voltage [kV], ``I_bf`` the three-phase bolted fault
  current [kA], ``t`` the arcing (clearing) time [s] and ``D`` the distance
  from the arc to the person [mm]. In cal/cm2 the constant is 5.12e5
  (1 cal = 4.184 J).
- Arc-flash boundary ``D_B = sqrt(2.142e6 V I_bf t / E_B)`` [mm], with the
  boundary energy ``E_B`` 1.2 cal/cm2 (5.0208 J/cm2) unless the caller sets it.

Sources: R. H. Lee, "The Other Electrical Hazard: Electric Arc Blast Burns",
IEEE Trans. Industry Applications IA-18(3), 1982 (the original derivation);
C. Inshaw and R. A. Wilson, "Arc Flash Hazard Analysis and Mitigation",
2004, eqs (9) and (11), which state the cal/cm2 form used above 15 kV
under IEEE 1584-2002 (free ABB library PDF, the comparator in the tests).

Not established by this module
-----------------------------
- The IEEE 1584-2018 empirical model (arcing current, enclosure correction,
  electrode configuration), which governs 0.208 kV to 15 kV: its coefficients
  are not held here. Inside that range the Lee value is reported with a
  warning; published comparisons find it higher than the empirical model.
- The PPE category: NFPA 70E assigns arc-flash PPE categories by its table
  method, not by incident energy, so ``ppe_category`` is ``None``.

Every result is a screening value from the caller's own data. It is not an
arc-flash study. The review block is left empty for a person to complete.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Any

from digitalmodel.common import validate

__all__ = [
    "LEE_CONSTANT_J",
    "CAL_PER_CM2_IN_J",
    "ArcFlashResult",
    "arc_flash_incident_energy_lee",
    "as_dict",
]

LEE_CONSTANT_J = 2.142e6
"""Lee constant for E in J/cm2 with V in kV, I_bf in kA, t in s and D in mm."""
CAL_PER_CM2_IN_J = 4.184
"""Thermochemical calorie [J]."""
IEEE_1584_MIN_KV = 0.208
"""Bottom of the IEEE 1584-2018 empirical model voltage range [kV]."""
IEEE_1584_MAX_KV = 15.0
"""Top of the IEEE 1584-2018 empirical model voltage range [kV]."""

EQUATION_SET = "Ralph Lee (1982): E = 2.142e6 V I_bf t / D^2 [J/cm2]"
REFERENCES = (
    'R. H. Lee, "The Other Electrical Hazard: Electric Arc Blast Burns", '
    "IEEE Trans. Industry Applications IA-18(3), 1982",
    'C. Inshaw and R. A. Wilson, "Arc Flash Hazard Analysis and Mitigation", 2004, '
    "eqs (9) and (11): E = 5.12e5 V I_bf t / D^2 [cal/cm2]; D_B at E_B = 1.2 cal/cm2",
    "IEEE 1584-2018: empirical model for 0.208 kV to 15 kV (not implemented here)",
)
SCREENING_NOTICE = "Screening result. Verify with a qualified engineer before use."


@dataclass(frozen=True)
class ArcFlashResult:
    """Lee-method screening result. Energy in J/cm2 and cal/cm2, distance in mm."""

    incident_energy_j_per_cm2: float
    incident_energy_cal_per_cm2: float
    arc_flash_boundary_mm: float
    boundary_energy_j_per_cm2: float
    within_ieee_1584_voltage_range: bool
    equation_set: str = EQUATION_SET
    ppe_category: int | None = None
    references: tuple[str, ...] = REFERENCES
    warnings: tuple[str, ...] = ()
    review: dict[str, Any] = field(default_factory=dict)


def arc_flash_incident_energy_lee(
    *,
    system_voltage_kv: float,
    bolted_fault_current_ka: float,
    clearing_time_s: float,
    working_distance_mm: float,
    boundary_energy_cal_per_cm2: float = 1.2,
) -> ArcFlashResult:
    """Incident energy at the working distance and the arc-flash boundary.

    Accepted domain: every input is a real, finite scalar greater than zero
    (Python or NumPy number, Decimal or a 0-d numeric array). Booleans, None,
    NaN, infinities, complex, text, dates, timedeltas, masked values and
    arrays are refused, and so is a result that overflows or underflows a float.
    """
    volts = validate.positive("system_voltage_kv", system_voltage_kv)
    amps = validate.positive("bolted_fault_current_ka", bolted_fault_current_ka)
    time = validate.positive("clearing_time_s", clearing_time_s)
    distance = validate.positive("working_distance_mm", working_distance_mm)
    boundary_cal = validate.positive(
        "boundary_energy_cal_per_cm2", boundary_energy_cal_per_cm2
    )

    numerator = validate.positive(
        "2.142e6 V I_bf t", LEE_CONSTANT_J * volts * amps * time
    )
    energy_j = validate.positive("incident energy", numerator / distance / distance)
    boundary_j = boundary_cal * CAL_PER_CM2_IN_J
    boundary_mm = validate.positive(
        "arc-flash boundary", math.sqrt(numerator / boundary_j)
    )

    below = volts < IEEE_1584_MIN_KV and not math.isclose(
        volts, IEEE_1584_MIN_KV, rel_tol=1e-9
    )
    above = volts > IEEE_1584_MAX_KV and not math.isclose(
        volts, IEEE_1584_MAX_KV, rel_tol=1e-9
    )
    within = not below and not above
    warnings = []
    if below:
        warnings.append(
            "system voltage is below the IEEE 1584-2018 empirical range (0.208 kV to 15 kV); "
            "the Lee value is reported, and its accuracy at this voltage is not established "
            "by this module"
        )
    if within:
        warnings.append(
            "system voltage is within the IEEE 1584-2018 empirical range (0.208 kV to 15 kV), "
            "which governs there and is not implemented here; the Lee value is a fallback and "
            "published comparisons find it higher than the empirical model"
        )
    warnings.append(
        "PPE category not established: NFPA 70E assigns categories by its table method, "
        "not by incident energy"
    )
    warnings.append(
        "screening value from the caller's data; the arcing time is the caller's clearing "
        "time and no arcing-current reduction is applied; this is not an arc-flash study. "
        + SCREENING_NOTICE
    )
    return ArcFlashResult(
        incident_energy_j_per_cm2=energy_j,
        incident_energy_cal_per_cm2=energy_j / CAL_PER_CM2_IN_J,
        arc_flash_boundary_mm=boundary_mm,
        boundary_energy_j_per_cm2=boundary_j,
        within_ieee_1584_voltage_range=within,
        warnings=tuple(warnings),
    )


def as_dict(result: ArcFlashResult) -> dict[str, Any]:
    """JSON-serialisable form of a result, for a Deckhand tool port."""
    return {
        "incident_energy_j_per_cm2": result.incident_energy_j_per_cm2,
        "incident_energy_cal_per_cm2": result.incident_energy_cal_per_cm2,
        "arc_flash_boundary_mm": result.arc_flash_boundary_mm,
        "boundary_energy_j_per_cm2": result.boundary_energy_j_per_cm2,
        "within_ieee_1584_voltage_range": result.within_ieee_1584_voltage_range,
        "equation_set": result.equation_set,
        "ppe_category": result.ppe_category,
        "references": list(result.references),
        "warnings": list(result.warnings),
        "review": dict(result.review),
    }
