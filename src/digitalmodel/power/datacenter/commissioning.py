"""Commissioning script and energization readiness (issue #8066).

Two read-only generators shaped for a Deckhand MCP tool. They assemble a test
script and a readiness verdict from the published commissioning process
structure; they are never a sign-off, and every generated item names the source
it came from.

Process sources, cited by document and section name:

* ASHRAE Guideline 0, The Commissioning Process: the phase structure (pre-design,
  design, construction, occupancy and operations), the Owner's Project
  Requirements, the commissioning plan, construction checklists and the systems
  manual. Title, phase structure and content are assumed: no ASHRAE table of
  contents or scope page was confirmed in this run.
* ASHRAE Guideline 1.1, HVAC&R Technical Requirements for the Commissioning
  Process: the technical content of HVAC&R construction checklists and
  functional performance tests. Title and content are assumed: no ASHRAE table
  of contents or scope page was confirmed in this run.
* ANSI/NETA ATS, Standard for Acceptance Testing Specifications for Electrical
  Power Equipment and Systems (title as on the NETA standard page): field
  acceptance tests and inspections. The grouping of each device's tests into
  visual and mechanical inspection and electrical tests is assumed: the NETA
  page does not name these categories and its table of contents was not
  confirmed.
* Factory witness tests are held at the maker's works under the product standard
  and the purchase specification, not under ATS; they are credited to an
  assumed project purchase specification.
* NFPA 70E, Standard for Electrical Safety in the Workplace, informs the
  assumed project screening rule for enclosure work.

Locators are given to document and section-name level. Section, clause and
table numbers were not checked against the standards in this run, so they are
not cited; the caller should add them from the governing edition. No standard
text, checklist table or test form is reproduced.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence

import numpy as np

from digitalmodel.common import validate

ASHRAE_0 = (
    "ASHRAE Guideline 0, The Commissioning Process (phase structure and construction "
    "checklists; title and structure assumed, table of contents not confirmed)"
)
ASHRAE_11 = (
    "ASHRAE Guideline 1.1, HVAC&R Technical Requirements for the Commissioning Process "
    "(title and content assumed, table of contents not confirmed)"
)
NETA_ATS = (
    "ANSI/NETA ATS, Standard for Acceptance Testing Specifications for Electrical Power "
    "Equipment and Systems (field acceptance tests; the visual and mechanical inspection "
    "and electrical test categories are assumed, table of contents not confirmed)"
)
FACTORY_WITNESS_SOURCE = (
    "project purchase specification (assumed): factory witness tests are held at the "
    "maker's works under the product standard and the purchase specification"
)
NFPA_70E = (
    "assumed project screening rule informed by NFPA 70E, Standard for Electrical "
    "Safety in the Workplace (electrically safe work condition, approach boundaries)"
)

SCREENING_NOTICE = (
    "Generated checklist for screening and planning. It is not a sign-off, not a "
    "commissioning authority's approval and not a substitute for the project "
    "commissioning plan. A qualified commissioning authority shall confirm the "
    "scope, the acceptance criteria and the governing edition before use."
)

PHASES = ("predesign", "design", "construction", "occupancy_operations")

#: Equipment type -> (discipline, pre-functional items, functional test items).
#: Each item is (description, pass criterion).
_EQUIPMENT: dict[str, dict] = {
    "chiller": {
        "discipline": "mechanical",
        "prefunctional": [
            ("installation, anchorage and service clearance complete against the approved submittal",
             "installed arrangement matches the submittal; no open deficiency"),
            ("refrigerant charge, oil level and factory leak-test record present",
             "factory records present for this serial number"),
            ("chilled-water and condenser-water isolation, flow measurement and relief devices installed",
             "every device installed, labelled and accessible"),
            ("power feed, disconnect and control wiring terminated and labelled",
             "terminations complete; labels match the one-line diagram"),
        ],
        "functional": [
            ("start, stage and shut down through the plant control sequence of operation",
             "the unit follows the written sequence at each step with no alarm"),
            ("capacity control over the stated load steps with stable leaving water temperature",
             "leaving water temperature holds its set point within the project tolerance at each step"),
            ("safety and interlock trips: flow loss, low evaporator temperature and emergency stop",
             "each trip operates and annunciates; the unit stops and latches"),
            ("loss of normal power and restoration",
             "the unit restarts per the sequence after the stated delay"),
        ],
    },
    "pump": {
        "discipline": "mechanical",
        "prefunctional": [
            ("alignment, grouting, suction and discharge piping and strainer installed",
             "alignment record present; strainer clean and accessible"),
            ("motor nameplate, rotation and overload setting recorded",
             "rotation correct; overload set to the nameplate full-load amperes"),
        ],
        "functional": [
            ("speed control across the stated range against the differential-pressure set point",
             "the controlled variable holds its set point across the range"),
            ("standby pump change-over on lead-pump failure",
             "the standby pump starts and the flow is restored within the stated time"),
        ],
    },
    "cooling_tower": {
        "discipline": "mechanical",
        "prefunctional": [
            ("basin, make-up, overflow, bleed and water-treatment connections complete",
             "every connection complete and the basin clean"),
            ("fan, drive and vibration cut-out installed and set",
             "cut-out set and its record present"),
        ],
        "functional": [
            ("fan staging and speed control against the condenser-water set point",
             "the condenser-water temperature holds its set point as the load changes"),
            ("basin heater and freeze-protection sequence",
             "the heater operates at the stated ambient and annunciates on failure"),
        ],
    },
    "air_handling_unit": {
        "discipline": "mechanical",
        "prefunctional": [
            ("filters, coils, dampers and drain traps installed; casing leakage test record present",
             "no bypass around the filter bank; trap sized for the fan static"),
            ("airflow measurement and test-and-balance report received",
             "the balance report covers every terminal in the scope"),
        ],
        "functional": [
            ("supply-air temperature and static-pressure control through the sequence of operation",
             "each controlled variable holds its set point through the sequence"),
            ("smoke detection and shutdown interlock",
             "the unit stops and annunciates on the interlock"),
        ],
    },
    "crah": {
        "discipline": "mechanical",
        "prefunctional": [
            ("unit set, piped and the condensate and leak-detection connections complete",
             "leak detection installed and mapped to the monitoring system"),
            ("filters and airflow path clear; containment interfaces complete",
             "no open bypass between supply and return"),
        ],
        "functional": [
            ("supply-air temperature control and fan speed against the containment set point",
             "the set point is held through the stated load range"),
            ("loss-of-cooling response and unit change-over",
             "the standby unit carries the load within the stated time"),
        ],
    },
    "switchgear": {
        "discipline": "electrical",
        "prefunctional": [
            ("visual and mechanical inspection of the lineup: anchorage, bus bracing, torque records and labelling",
             "inspection complete; torque records present for every connection in the scope"),
            ("insulation-resistance and contact-resistance tests on the bus and each device",
             "each measurement is recorded and meets the device manufacturer's published limits"),
            ("protective-device settings applied from the approved coordination study",
             "each applied setting matches the stamped study"),
        ],
        "functional": [
            ("protective-device function test, including trip and close through the relay",
             "each device trips and closes on command and annunciates correctly"),
            ("interlock and transfer scheme operation across the lineup",
             "the scheme follows the written sequence with no unintended parallel"),
        ],
        "safety": [
            ("electrically safe work condition established before any work inside the lineup, and the approach boundaries posted",
             "lock-out, test-for-absence-of-voltage and boundary posting complete before entry"),
        ],
    },
    "transformer": {
        "discipline": "electrical",
        "prefunctional": [
            ("visual and mechanical inspection: anchorage, grounding, tap position and liquid level or dry-type cleanliness",
             "tap position set to the design value and recorded"),
            ("insulation-resistance, turns-ratio and, where applicable, insulating-liquid tests",
             "each measurement is recorded and meets the manufacturer's published limits"),
        ],
        "functional": [
            ("energization at no load, then staged load with temperature and sound observation",
             "no abnormal temperature rise, sound or alarm at each load step"),
        ],
        "safety": [
            ("electrically safe work condition and approach boundaries before any primary-side work",
             "lock-out and test-for-absence-of-voltage complete before entry"),
        ],
    },
    "ups": {
        "discipline": "electrical",
        "prefunctional": [
            ("visual and mechanical inspection of the module, cabinet and battery string; torque and ventilation records",
             "inspection complete; battery room ventilation and spill provisions in place"),
            ("battery acceptance: terminal-connection resistance and open-circuit cell voltages recorded",
             "each measurement is recorded and meets the battery manufacturer's published limits"),
        ],
        "functional": [
            ("transfer to battery, return to normal, and bypass transfer in both directions",
             "the critical bus holds within its voltage window through every transfer"),
            ("battery discharge test at the rated load to the stated autonomy",
             "the measured autonomy meets or exceeds the design autonomy at the rated load"),
        ],
        "safety": [
            ("electrically safe work condition on the input and output, and the battery string isolated, before any work",
             "stored-energy hazard addressed before entry; boundaries posted"),
        ],
    },
    "generator": {
        "discipline": "electrical",
        "prefunctional": [
            ("visual and mechanical inspection: mounting, fuel and cooling connections, grounding and exhaust",
             "inspection complete; fuel supply and exhaust routing per the approved drawings"),
            ("protective-device settings and generator control set from the approved study",
             "each applied setting matches the stamped study"),
        ],
        "functional": [
            ("start on loss of normal power, block load acceptance and voltage and frequency recovery",
             "voltage and frequency recover within the limits of the design block-load criterion"),
            ("extended run at load with cooling, fuel consumption and exhaust temperature observed",
             "no alarm and no derating observed over the stated run duration"),
        ],
        "safety": [
            ("electrically safe work condition at the generator breaker before any work; exhaust and fuel hazards addressed",
             "lock-out and test-for-absence-of-voltage complete before entry"),
        ],
    },
    "automatic_transfer_switch": {
        "discipline": "electrical",
        "prefunctional": [
            ("visual and mechanical inspection: anchorage, torque records, labelling and control wiring",
             "inspection complete and the labels match the one-line diagram"),
            ("insulation-resistance and contact-resistance tests, and the time-delay settings applied",
             "each measurement is recorded and meets its applicable limit, "
             "and each applied delay matches its approved setting and is recorded"),
        ],
        "functional": [
            ("transfer and re-transfer on simulated source failure, with the time delays observed",
             "transfer and re-transfer occur within the stated delays with no unintended parallel"),
        ],
        "safety": [
            ("electrically safe work condition on both sources before any work inside the enclosure",
             "both sources locked out and tested for absence of voltage before entry"),
        ],
    },
}

#: System type -> (equipment disciplines accepted, trend log points, hold points).
SYSTEM_TYPES: dict[str, dict] = {
    "chilled_water_plant": {
        "discipline": "mechanical",
        "trend_logs": [
            "chilled water supply temperature",
            "chilled water differential pressure",
            "condenser water supply temperature",
            "plant electrical power",
            "chiller stage and status",
        ],
        "holds": [
            ("piping pressure test, flush and cleanliness accepted", "fill and chemical treatment"),
            ("pre-functional checklists complete and deficiencies closed", "functional performance testing"),
        ],
    },
    "air_system": {
        "discipline": "mechanical",
        "trend_logs": [
            "supply air temperature",
            "duct static pressure",
            "outside air fraction",
            "fan power",
        ],
        "holds": [
            ("duct leakage test accepted", "insulation and ceiling close-in"),
            ("test and balance report accepted", "functional performance testing"),
        ],
    },
    "electrical_distribution": {
        "discipline": "electrical",
        "trend_logs": [
            "bus voltage",
            "load current per feeder",
            "power factor",
            "breaker and transfer status",
        ],
        "holds": [
            ("visual and mechanical inspection and electrical tests accepted; electrically safe work condition released",
             "first energization"),
            ("protective-device settings verified against the stamped coordination study",
             "load transfer onto the lineup"),
        ],
    },
    "critical_power": {
        "discipline": "electrical",
        "trend_logs": [
            "critical bus voltage",
            "UPS load and battery state",
            "generator output and frequency",
            "transfer events",
        ],
        "holds": [
            ("battery acceptance records and generator pre-functional checks accepted", "first energization"),
            ("individual system tests accepted", "integrated systems testing"),
        ],
    },
}

_DESIGN_DELIVERABLES = [
    ("Owner's Project Requirements recorded and current", ASHRAE_0),
    ("Basis of Design traced to the Owner's Project Requirements", ASHRAE_0),
    ("commissioning plan with the scope, team roles and the testing approach", ASHRAE_0),
    ("commissioning specifications issued in the construction documents", ASHRAE_0),
    ("acceptance criteria and the systems-manual outline agreed", ASHRAE_0),
]

_PREDESIGN_DELIVERABLES = [
    ("commissioning authority engaged and the process scope agreed", ASHRAE_0),
    ("initial Owner's Project Requirements workshop held and documented", ASHRAE_0),
]

#: Equipment type -> the acceptance records the energization gate requires.
_REQUIRED_RECORDS: dict[str, tuple[str, ...]] = {
    "switchgear": ("visual_and_mechanical_inspection", "insulation_resistance",
                   "contact_resistance", "protective_device_test", "ground_resistance"),
    "transformer": ("visual_and_mechanical_inspection", "insulation_resistance",
                    "turns_ratio", "ground_resistance"),
    "ups": ("visual_and_mechanical_inspection", "insulation_resistance",
            "battery_acceptance", "ground_resistance"),
    "generator": ("visual_and_mechanical_inspection", "insulation_resistance",
                  "protective_device_test", "ground_resistance"),
    "automatic_transfer_switch": ("visual_and_mechanical_inspection", "insulation_resistance",
                                  "contact_resistance", "ground_resistance"),
    "chiller": ("visual_and_mechanical_inspection", "motor_insulation_resistance",
                "rotation_check", "safety_interlock_test"),
    "pump": ("visual_and_mechanical_inspection", "motor_insulation_resistance", "rotation_check"),
    "cooling_tower": ("visual_and_mechanical_inspection", "motor_insulation_resistance",
                      "rotation_check", "safety_interlock_test"),
    "air_handling_unit": ("visual_and_mechanical_inspection", "motor_insulation_resistance",
                          "rotation_check", "safety_interlock_test"),
    "crah": ("visual_and_mechanical_inspection", "motor_insulation_resistance", "rotation_check"),
}

_KNOWN_RECORDS = frozenset(r for rs in _REQUIRED_RECORDS.values() for r in rs)

#: Assumed screening limit pending confirmation of the governing project limit.
GROUND_RESISTANCE_THRESHOLD_OHM = 5.0


def _tags(entry: Mapping, index: int) -> list[str]:
    if not isinstance(entry, Mapping):
        raise ValueError(f"equipment_list[{index}] must be a mapping with tag and type")
    tag = entry.get("tag")
    if not isinstance(tag, str) or not tag.strip():
        raise ValueError(f"equipment_list[{index}] must have a non-empty string tag")
    etype = entry.get("type")
    if not isinstance(etype, str) or etype not in _EQUIPMENT:
        raise ValueError(
            f"equipment_list[{index}] type {etype!r} is unknown; use one of "
            f"{', '.join(sorted(_EQUIPMENT))}"
        )
    raw = entry.get("quantity", 1)
    name = f"equipment_list[{index}] quantity"
    try:
        # validate refuses booleans, NumPy booleans, timedelta and datetime
        # (NumPy kinds m and M), complex, masked, text, None and non-finite values.
        number = validate.positive(name, raw)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be an integer >= 1: {exc}") from None
    if not isinstance(raw, (int, np.integer)) or number < 1:
        raise ValueError(f"{name} must be an integer >= 1, got {raw!r}")
    quantity = int(raw)
    if quantity == 1:
        return [tag]
    return [f"{tag}-{n}" for n in range(1, quantity + 1)]


def commissioning_script_generator(
    equipment_list: Sequence[Mapping],
    system_type: str,
    phase: str,
) -> dict:
    """Build a commissioning script for one system at one process phase.

    Parameters
    ----------
    equipment_list:
        Equipment in the system, each ``{"tag": str, "type": str,
        "quantity": int (optional, default 1)}``. Accepted quantity: a
        Python or NumPy integer >= 1, checked with ``validate.positive``;
        booleans, floats, text, timedelta, datetime, complex, masked and
        non-finite values are refused. A quantity above 1 is
        expanded to ``<tag>-1 ... <tag>-n``. Accepted types are the keys of
        the module's equipment table.
    system_type:
        One of :data:`SYSTEM_TYPES` (text); anything else is refused.
    phase:
        One of :data:`PHASES` (text); anything else is refused. ``predesign`` and ``design`` return process
        deliverables only; ``construction`` returns the pre-functional
        checklist and the functional tests; ``occupancy_operations`` returns
        the deferred and seasonal testing and the systems-manual items.

    The result lists, for each item, the equipment tag, the step, the pass
    criterion and the source document. Nothing in it is a sign-off.
    """
    if not isinstance(phase, str) or phase not in PHASES:
        raise ValueError(f"phase must be one of {', '.join(PHASES)}")
    if not isinstance(system_type, str) or system_type not in SYSTEM_TYPES:
        raise ValueError(f"system_type must be one of {', '.join(sorted(SYSTEM_TYPES))}")
    if not isinstance(equipment_list, Sequence) or isinstance(equipment_list, (str, bytes)):
        raise ValueError("equipment_list must be a sequence of mappings")
    if not equipment_list:
        raise ValueError("equipment_list must not be empty")

    system = SYSTEM_TYPES[system_type]
    expanded: list[tuple[str, str]] = []
    for index, entry in enumerate(equipment_list):
        etype = entry.get("type") if isinstance(entry, Mapping) else None
        for tag in _tags(entry, index):
            expanded.append((tag, etype))

    warnings: list[str] = []
    mismatch = sorted({
        t for _, t in expanded if _EQUIPMENT[t]["discipline"] != system["discipline"]
    })
    if mismatch:
        warnings.append(
            f"equipment of another discipline in a {system_type} script: "
            f"{', '.join(mismatch)}; confirm the system boundary"
        )

    prefunctional: list[dict] = []
    functional: list[dict] = []
    sources = {ASHRAE_0}

    if phase == "construction":
        for tag, etype in expanded:
            spec = _EQUIPMENT[etype]
            mech = spec["discipline"] == "mechanical"
            pre_source = ASHRAE_11 if mech else NETA_ATS
            fun_source = ASHRAE_11 if mech else NETA_ATS
            sources.add(pre_source)
            for step, criterion in spec.get("safety", []):
                sources.add(NFPA_70E)
                prefunctional.append({
                    "equipment_tag": tag,
                    "equipment_type": etype,
                    "step": step,
                    "pass_criteria": criterion,
                    "source": NFPA_70E,
                })
            for step, criterion in spec["prefunctional"]:
                prefunctional.append({
                    "equipment_tag": tag,
                    "equipment_type": etype,
                    "step": step,
                    "pass_criteria": criterion,
                    "source": pre_source,
                })
            for step, criterion in spec["functional"]:
                sources.add(fun_source)
                functional.append({
                    "equipment_tag": tag,
                    "equipment_type": etype,
                    "step": step,
                    "pass_criteria": criterion,
                    "source": fun_source,
                })

    deliverables: list[dict] = []
    if phase in ("predesign", "design"):
        items = _PREDESIGN_DELIVERABLES if phase == "predesign" else _DESIGN_DELIVERABLES
        deliverables = [{"deliverable": d, "source": s} for d, s in items]

    deferred: list[dict] = []
    if phase == "occupancy_operations":
        deferred = [
            {"item": "seasonal and deferred testing at the opposite load condition",
             "pass_criteria": "each deferred test closed with its record in the systems manual",
             "source": ASHRAE_0},
            {"item": "systems manual, training records and warranty-period review complete",
             "pass_criteria": "systems manual issued and training records accepted by the owner",
             "source": ASHRAE_0},
            {"item": "ongoing trend review against the Owner's Project Requirements",
             "pass_criteria": "each trended point reviewed against its design intent",
             "source": ASHRAE_11 if system["discipline"] == "mechanical" else ASHRAE_0},
        ]
        sources.add(deferred[-1]["source"])

    hold_points = [
        {"hold": hold, "before": before, "source": ASHRAE_0}
        for hold, before in system["holds"]
    ]
    if system["discipline"] == "electrical":
        hold_points.append({
            "hold": "electrically safe work condition released and approach boundaries posted",
            "before": "first energization of the lineup",
            "source": NFPA_70E,
        })
        sources.add(NFPA_70E)

    witness_points = [
        {"witness": "owner", "activity": "functional performance testing of each system",
         "source": ASHRAE_0},
        {"witness": "commissioning authority",
         "activity": "pre-functional checklist verification by sample", "source": ASHRAE_0},
    ]
    if system["discipline"] == "electrical":
        witness_points.append({
            "witness": "engineer of record",
            "activity": "protective-device settings verification",
            "source": NETA_ATS,
        })
        witness_points.append({
            "witness": "engineer of record",
            "activity": "factory witness test",
            "source": FACTORY_WITNESS_SOURCE,
        })
        sources.update((NETA_ATS, FACTORY_WITNESS_SOURCE))

    trend_logs = [
        {"point": point, "minimum_duration_hours": 24,
         "source": "assumed planning duration pending project confirmation"}
        for point in system["trend_logs"]
    ]
    for t in trend_logs:
        sources.add(t["source"])

    return {
        "inputs": {
            "system_type": system_type,
            "phase": phase,
            "equipment": [{"tag": t, "type": y} for t, y in expanded],
        },
        "discipline": system["discipline"],
        "predesign_deliverables": deliverables if phase == "predesign" else [],
        "design_phase_deliverables": deliverables if phase == "design" else [],
        "prefunctional_checklist": prefunctional,
        "functional_tests": functional,
        "deferred_and_operations_items": deferred,
        "hold_points": hold_points,
        "witness_points": witness_points,
        "trend_logs": trend_logs,
        "is_signoff": False,
        "warnings": warnings,
        "not_established": [
            "section, clause and table numbers of the cited standards: not checked "
            "in this run; add them from the governing edition",
            "project-specific acceptance tolerances and load steps: not established; "
            "take them from the Owner's Project Requirements and the specification",
        ],
        "method_references": sorted(sources),
        "screening_notice": SCREENING_NOTICE,
        "review": {},
    }


def _ohm_text(value: float) -> str:
    """Shortest text that reads back as exactly ``value`` (``repr``), without a
    trailing ``.0``: 1.0 -> "1", 0.9999999 -> "0.9999999". The ``:g`` format
    keeps only six significant digits and can print two different values alike.
    ``value`` is a float already accepted by ``validate``."""
    text = repr(float(value))
    return text[:-2] if text.endswith(".0") else text


def energization_readiness_check(
    equipment_type: str,
    test_records_present: Sequence[str],
    grounding_resistance_ohm: float | None,
    protection_settings_set: bool,
    as_builts: bool,
    ground_resistance_limit_ohm: float | None = None,
    safe_work_condition_confirmed: bool = False,
) -> dict:
    """Screen one piece of equipment for energization readiness.

    Returns ``ready`` and, when it is false, a gap list naming each missing
    record or unmet gate with the source it comes from. A ready verdict is a
    screening result, not a release to energize.

    Parameters
    ----------
    equipment_type:
        One of the module's equipment types (text); anything else is refused.
    test_records_present:
        Records of passed acceptance tests, by name. Unknown names are refused so a
        misspelled record cannot pass as present.
    grounding_resistance_ohm:
        Measured ground-electrode resistance [ohm], or ``None`` when no
        measurement exists. Where the equipment type requires a ground
        resistance record, ``None`` leaves the screen unevaluated and the
        verdict is not ready. For a type whose record set has no
        ground_resistance record the value is recorded in ``inputs`` and a
        warning says it was not screened; it does not change the verdict.
        Accepted: a finite real scalar >= 0 (Python or NumPy), checked with
        ``validate.non_negative``; booleans, NumPy booleans, text, complex,
        timedelta, datetime, masked and non-finite values are refused.
    protection_settings_set:
        Protective-device settings applied from the approved coordination
        study (electrical equipment) or safety and interlock set points
        applied (mechanical equipment).
    as_builts:
        As-built drawings and the one-line diagram issued for the scope.
    ground_resistance_limit_ohm:
        Project ground-resistance limit [ohm] from the specification or the
        authority having jurisdiction. Accepted: a finite real scalar > 0
        (Python or NumPy), checked with ``validate.positive``; booleans, NumPy
        booleans, text, complex, timedelta, datetime, masked and non-finite
        values are refused. The result names its basis ``caller-supplied
        limit``, since the call does not say which document set it.
        ``None`` screens against ``GROUND_RESISTANCE_THRESHOLD_OHM`` and the
        result names that default as its basis. A reading equal to the limit
        (within a relative 1e-9) passes.
    safe_work_condition_confirmed:
        Electrical equipment only: the caller confirms the assumed project rule
        returned as ``energized_work_gate`` (an electrically safe work
        condition established and the approach boundaries posted before any
        work inside the enclosure). The default ``False`` is not confirmed,
        and electrical equipment is then not ready. For a mechanical type the
        gate does not apply (``safe_work_gate_applies`` is false) and the flag
        does not change the verdict. Accepted: ``True`` or ``False``.
    """
    if not isinstance(equipment_type, str) or equipment_type not in _REQUIRED_RECORDS:
        raise ValueError(
            f"equipment_type must be one of {', '.join(sorted(_REQUIRED_RECORDS))}"
        )
    if isinstance(test_records_present, (str, bytes)) or not isinstance(
        test_records_present, Sequence
    ):
        raise ValueError("test_records_present must be a sequence of record names")
    if any(not isinstance(record, str) for record in test_records_present):
        raise ValueError("test_records_present must contain only record names")
    unknown = sorted(set(test_records_present) - _KNOWN_RECORDS)
    if unknown:
        raise ValueError(
            f"test_records_present has unknown record names: {', '.join(unknown)}"
        )
    for name, flag in (("protection_settings_set", protection_settings_set),
                       ("as_builts", as_builts),
                       ("safe_work_condition_confirmed", safe_work_condition_confirmed)):
        if not isinstance(flag, bool):
            raise ValueError(f"{name} must be true or false")
    try:
        r_ground = (None if grounding_resistance_ohm is None else
                    validate.non_negative("grounding_resistance_ohm", grounding_resistance_ohm))
        if ground_resistance_limit_ohm is None:
            limit = GROUND_RESISTANCE_THRESHOLD_OHM
            limit_basis = "screening default: assumed pending project confirmation"
        else:
            limit = validate.positive("ground_resistance_limit_ohm", ground_resistance_limit_ohm)
            limit_basis = "caller-supplied limit"
    except TypeError as exc:
        raise ValueError(str(exc)) from None

    required = _REQUIRED_RECORDS[equipment_type]
    electrical = _EQUIPMENT[equipment_type]["discipline"] == "electrical"
    record_source = NETA_ATS if electrical else ASHRAE_11
    gaps: list[dict] = []
    warnings: list[str] = []
    sources = {record_source, ASHRAE_0}
    screens_ground = "ground_resistance" in required

    present = set(test_records_present)
    for record in required:
        if record in present:
            continue
        if record == "ground_resistance":
            gaps.append({
                "gap": "ground_resistance: no ground resistance measurement record for this equipment",
                "source": limit_basis,
            })
            sources.add(limit_basis)
        else:
            gaps.append({
                "gap": f"{record}: acceptance record not present",
                "source": record_source,
            })

    if not screens_ground:
        if r_ground is not None:
            # The record set of this type has no ground resistance record, so the
            # electrical grounding screen does not apply: record the value only.
            warnings.append(
                f"measured ground resistance {_ohm_text(r_ground)} ohm recorded but not screened: "
                f"the {equipment_type} record set has no ground_resistance record"
            )
    elif r_ground is None and "ground_resistance" in present:
        # The record name alone leaves the criterion unevaluated: without the
        # measured value the verdict cannot be ready. When the record itself is
        # absent the missing-record gap above already says so.
        gaps.append({
            "gap": (
                "ground_resistance: no measured ground resistance value given, so the "
                f"{_ohm_text(limit)} ohm screen cannot be evaluated"
            ),
            "source": limit_basis,
        })
        sources.add(limit_basis)
    elif (r_ground is not None and r_ground > limit
          and not math.isclose(r_ground, limit, rel_tol=1e-9)):
        gaps.append({
            "gap": (
                f"measured ground resistance {_ohm_text(r_ground)} ohm exceeds the screening "
                f"limit of {_ohm_text(limit)} ohm ({limit_basis})"
            ),
            "source": limit_basis,
        })
        sources.add(limit_basis)

    if not protection_settings_set:
        gaps.append({
            "gap": (
                "protective-device settings not applied from the approved coordination study"
                if electrical else
                "safety and interlock set points not applied"
            ),
            "source": record_source,
        })
    if not as_builts:
        gaps.append({
            "gap": "as-built drawings and the one-line diagram not issued for this scope",
            "source": ASHRAE_0,
        })

    energized_work_gate = (
        "assumed project screening rule: establish an electrically safe work "
        "condition and post the approach boundaries before any work inside the enclosure"
        if electrical else
        "stored energy shall be isolated and the equipment locked out before any "
        "work inside the enclosure"
    )
    if electrical and not safe_work_condition_confirmed:
        gaps.append({
            "gap": f"safe_work_condition: not confirmed: {energized_work_gate}",
            "source": NFPA_70E,
        })

    if electrical:
        sources.add(NFPA_70E)

    not_established = []
    if r_ground is None:
        not_established.append(
            "measured ground resistance value: not given, so the resistance screen "
            "was not performed"
        )
    if ground_resistance_limit_ohm is None:
        not_established.append(
            "project ground-resistance limit: not established. The assumed "
            f"{_ohm_text(limit)} ohm default needs confirmation against the project specification "
            "and the requirements of the authority having jurisdiction. A supporting "
            "standard edition and clause are not established."
        )
    not_established += [
        "section, clause and table numbers of the cited standards: not checked in "
        "this run; add them from the governing edition",
    ]

    return {
        "inputs": {
            "equipment_type": equipment_type,
            "test_records_present": sorted(present),
            "grounding_resistance_ohm": r_ground,
            "protection_settings_set": protection_settings_set,
            "as_builts": as_builts,
            "ground_resistance_limit_ohm": None if ground_resistance_limit_ohm is None else limit,
            "safe_work_condition_confirmed": safe_work_condition_confirmed,
        },
        "discipline": _EQUIPMENT[equipment_type]["discipline"],
        "required_records": list(required),
        "missing_records": [r for r in required if r not in present],
        "ground_resistance_threshold_ohm": limit,
        "ground_resistance_limit_basis": limit_basis,
        "ready": not gaps,
        "gaps": gaps,
        "warnings": warnings,
        "energized_work_gate": energized_work_gate,
        "safe_work_gate_applies": electrical,
        "is_signoff": False,
        "not_established": not_established,
        "method_references": sorted(sources),
        "screening_notice": SCREENING_NOTICE,
        "review": {},
    }
