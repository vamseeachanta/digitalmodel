"""Arc-flash screening for #8056.

Use arc_flash_incident_energy for IEEE 1584-2018 VCB, VOA or HOA, or the
open-air Lee fallback above 15 kV. The separate Lee-only interface remains available
for parity with its existing Deckhand tool. Its voltage flag alone does
not establish applicability of the empirical model.

Lee method
----------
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

Every result is a screening value from the caller's own data. It is not an
arc-flash study. The review block is left empty for a person to complete.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from sys import float_info
from typing import Any

from digitalmodel.common import validate

from ._ieee1584 import OPEN_AIR, arc_case, enclosure_factor

__all__ = [
    "LEE_CONSTANT_J",
    "CAL_PER_CM2_IN_J",
    "ArcFlashResult",
    "arc_flash_incident_energy",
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
    "IEEE 1584-2018: empirical model for 0.208 kV to 15 kV (voltage check only in the Lee screen)",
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

    The voltage flag checks only voltage. Full model applicability depends
    on other inputs including fault current, gap and electrode configuration.

    Each input must convert to a finite, positive float from a real Python
    or NumPy scalar, Decimal or zero-dimensional real numeric array. Booleans,
    None, text, complex numbers, dates, timedeltas, masked entries and
    higher-dimensional arrays are refused. A result that overflows or rounds
    to zero in any reported unit, including cal/cm², raises ValueError.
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
    energy_cal = validate.positive(
        "incident_energy_cal_per_cm2", energy_j / CAL_PER_CM2_IN_J
    )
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
            "System voltage is within the IEEE 1584-2018 voltage range (0.208 to 15 kV). "
            "Full model applicability is not established by the Lee screen. Check fault "
            "current, gap, electrode configuration and working distance separately."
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
        incident_energy_cal_per_cm2=energy_cal,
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


def _quantity(name: str, value: object) -> float:
    """Accept positive JSON numbers only, without string or boolean coercion."""
    if type(value) not in (float, int):
        raise ValueError(f"{name} requires a positive number")
    return validate.in_range(name, value, float_info.min, float_info.max)


def _on_edge(value: float, *edges: float) -> float:
    """Return the edge a value lies on within rel 1e-9, else the value."""
    return next((e for e in edges if math.isclose(value, e, rel_tol=1e-9)), value)


def arc_flash_incident_energy(
    bolted_fault_current_ka: float,
    system_voltage_kv: float,
    gap_mm: float,
    electrode_config: str,
    working_distance_mm: float,
    clearing_time_s: float | dict[str, float],
    enclosure_size_mm: list[float] | tuple[float, float, float] | None = None,
) -> dict[str, Any]:
    """Screening result. Verify with a qualified engineer before use.

    Three-phase AC, line-to-line kV and symmetrical rms kA. For 0.208–15 kV
    use VCB (vertical conductors in a box) with [width, height, depth] in mm,
    or open-air VOA or HOA with no enclosure (correction factor 1).
    Supply clearing_time_s as {"normal": seconds, "reduced": seconds} from
    the protective-device curve, or one time assumed for both currents.
    The reported arcing current belongs to the higher energy case. The
    boundary is the larger of the two independently calculated distances.

    Above 15 kV use VOA or HOA (open air), one time and no enclosure.
    The Lee fallback uses bolted current and does not predict arcing current.
    """
    volts = _quantity("system_voltage_kv", system_voltage_kv)
    fault = _quantity("bolted_fault_current_ka", bolted_fault_current_ka)
    gap = _quantity("gap_mm", gap_mm)
    distance = _on_edge(_quantity("working_distance_mm", working_distance_mm), 305)
    volts = _on_edge(volts, IEEE_1584_MIN_KV, 0.6, IEEE_1584_MAX_KV)
    if volts < IEEE_1584_MIN_KV:
        raise ValueError("system_voltage_kv is below 0.208 kV")
    if distance < 305:
        raise ValueError("working_distance_mm must be at least 305 mm")
    if not isinstance(electrode_config, str):
        raise ValueError("electrode_config requires a supported code")

    assumptions = ["Three-phase 50 or 60 Hz AC assumed. Verify device clearing times."]
    ppe = "NFPA 70E-2024 §130.5(F)–(G) (locator assumed). PPE category not established by energy."
    if volts > IEEE_1584_MAX_KV:
        if electrode_config not in ("VOA", "HOA") or enclosure_size_mm is not None:
            raise ValueError(
                "Lee requires open-air electrode_config VOA or HOA and no enclosure_size_mm"
            )
        seconds = _quantity("clearing_time_s", clearing_time_s)
        lee = arc_flash_incident_energy_lee(
            system_voltage_kv=volts,
            bolted_fault_current_ka=fault,
            working_distance_mm=distance,
            clearing_time_s=seconds,
        )
        # Keep the standalone Lee tool's rounding tolerance out of this dispatcher.
        if lee.within_ieee_1584_voltage_range:
            raise ValueError(
                "system_voltage_kv is indistinguishable from 15 kV for Lee"
            )
        _quantity("incident_energy_cal_per_cm2", lee.incident_energy_cal_per_cm2)
        return {
            **as_dict(lee),
            "arcing_current_ka": None,
            "assumptions": assumptions + ["Open air assumed. Gap does not enter Lee."],
            "references": [*REFERENCES[:2], "IEEE 1584-2018 §4.2 (voltage range)", ppe],
            "warnings": [
                *lee.warnings,
                "Lee fallback. Arcing current not established.",
            ],
        }

    if electrode_config not in ("VCB", *OPEN_AIR):
        raise ValueError(
            "electrode_config must be VCB, VOA or HOA for this IEEE 1584-2018 screen"
        )
    low_voltage = volts <= 0.6
    current_limits = (0.5, 106) if low_voltage else (0.2, 65)
    gap_limits = (6.35, 76.2) if low_voltage else (19.05, 254)
    fault = _on_edge(fault, *current_limits)
    gap = _on_edge(gap, *gap_limits)
    validate.in_range("bolted_fault_current_ka", fault, *current_limits)
    validate.in_range("gap_mm", gap, *gap_limits)
    if electrode_config in OPEN_AIR:
        if enclosure_size_mm is not None:
            raise ValueError("enclosure_size_mm must be None for open-air VOA or HOA")
        assumptions.append(
            f"{electrode_config} open air assumed. No enclosure correction."
        )
        correction = 1.0
    else:
        if (
            not isinstance(enclosure_size_mm, (tuple, list))
            or len(enclosure_size_mm) != 3
        ):
            raise ValueError(
                "enclosure_size_mm requires [width, height, depth] for VCB"
            )
        width, height, depth = (
            _quantity(f"enclosure_size_mm[{idx}]", item)
            for idx, item in enumerate(enclosure_size_mm)
        )
        if width < 4 * gap or max(width, height) > 1244.6:
            raise ValueError(
                "enclosure_size_mm requires width >= 4 gaps and width, height <= 1244.6 mm"
            )
        assumptions.append(
            "VCB assumed. Screen limited to width and height up to 1244.6 mm."
        )
        correction = enclosure_factor(volts, width, height, depth)

    warnings = [SCREENING_NOTICE, ppe]
    if isinstance(clearing_time_s, dict):
        if set(clearing_time_s) != {"normal", "reduced"}:
            raise ValueError("clearing_time_s requires normal and reduced times")
        times = {
            k: _quantity(f"clearing_time_s.{k}", clearing_time_s[k])
            for k in ("normal", "reduced")
        }
    else:
        seconds = _quantity("clearing_time_s", clearing_time_s)
        times = {"normal": seconds, "reduced": seconds}
        assumptions.append("Equal clearing time assumed for both currents.")
        warnings.append(
            "A longer reduced-current clearing time can increase exposure. Check both times."
        )

    try:
        cases = {
            name: arc_case(
                volts,
                fault,
                gap,
                distance,
                time,
                correction,
                config=electrode_config,
                reduced=name == "reduced",
            )
            for name, time in times.items()
        }
    except OverflowError as exc:
        raise ValueError(
            "working_distance_mm or clearing_time_s exceeds calculation range"
        ) from exc
    governing = max(cases, key=lambda name: cases[name]["incident_energy_j_per_cm2"])
    boundary = max(cases, key=lambda name: cases[name]["arc_flash_boundary_mm"])
    energy = cases[governing]["incident_energy_j_per_cm2"]
    if cases[boundary]["arc_flash_boundary_mm"] < 305:
        warnings.append(
            "Boundary below 305 mm. Exposure at closer working distances is not established."
        )
    return {
        "incident_energy_j_per_cm2": energy,
        "incident_energy_cal_per_cm2": _quantity(
            "incident_energy_cal_per_cm2", energy / CAL_PER_CM2_IN_J
        ),
        "arc_flash_boundary_mm": cases[boundary]["arc_flash_boundary_mm"],
        "boundary_energy_j_per_cm2": 1.2 * CAL_PER_CM2_IN_J,
        "arcing_current_ka": cases[governing]["arcing_current_ka"],
        "governing_energy_case": governing,
        "governing_boundary_case": boundary,
        "cases": cases,
        "enclosure_correction_factor": correction,
        "within_ieee_1584_voltage_range": True,
        "equation_set": f"IEEE 1584-2018 {electrode_config} "
        + (
            (
                "Eqs. (1), (2), (6), (10), (25)"
                if low_voltage
                else "Eqs. (1)–(5), (7)–(9), (16)–(24)"
            )
            if electrode_config in OPEN_AIR
            else (
                "Eqs. (1), (2), (6), (10)–(15), (25)"
                if low_voltage
                else "Eqs. (1)–(5), (7)–(9), (11)–(24)"
            )
        ),
        "ppe_category": None,
        "references": [
            "IEEE 1584-2018 §4.2 and Annex D.1–D.2 (clause attribution assumed from public examples)",
            "https://github.com/LiaungYip/arcflash/tree/2a4bd82c6cbbef533f6d7e8f120e212e91a4f7cf/arcflash/ieee_1584",
            ppe,
        ],
        "assumptions": assumptions,
        "warnings": warnings,
        "review": {},
    }
