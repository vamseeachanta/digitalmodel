"""Commissioning script and energization readiness screens (screening).

Engine of the planned Deckhand tools ``commissioning_script_generator`` and
``energization_readiness_check`` (issue #8066).

What this module produces
------------------------
A commissioning test script: a pre-functional readiness checklist, functional
test steps and integrated-systems test steps, each item with its pass criterion,
its witness and hold points and the trend logs it needs, and each item traced to
the public process source it comes from. It also produces an energization
readiness verdict with an explicit gap list.

Method basis (process structure only; no standard text is reproduced)
---------------------------------------------------------------------
- ASHRAE Guideline 0, commissioning-process structure, cited by phase name
  (Construction Phase: prefunctional checklists, functional performance testing,
  issues log, systems manual, training; Occupancy and Operations Phase:
  deferred and seasonal testing). Clause numbers are edition dependent and are
  not held here; the items below name the phase and activity, not a clause.
- ASHRAE Guideline 1.1, HVAC&R technical requirements for the commissioning
  process, cited by title for the mechanical checklist and functional test
  content (static checks before start-up, then performance under load).
- NETA Acceptance Testing Specification, categories cited **by name**, as the
  issue requires: visual and mechanical inspection; electrical tests
  (insulation resistance, contact resistance, protective-device settings,
  grounding-system resistance); system function tests.
- NFPA 70E, energized-work boundary and electrically-safe-work-condition
  concepts for the safety gates, cited by concept name. Clause numbers are not
  held here.

Limits
------
- The checklist is a generator, never a sign-off: ``generated_not_signed_off``
  is always ``True``. A commissioning authority, the specification and the
  manufacturer's requirements govern the executed script.
- No acceptance **values** are built in. Insulation-resistance minima, contact-
  resistance limits, relay settings and ground-resistance limits are project and
  equipment data: the caller supplies them with their own source. Where a limit
  is absent the verdict is ``not established`` and the gap is named.
- Equipment kinds not in ``EQUIPMENT_ITEMS`` produce a warning and a generic
  item set, so an unknown tag is visible rather than silently dropped.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

__all__ = [
    "PHASES",
    "SYSTEM_TYPES",
    "REFERENCES",
    "REQUIRED_ELECTRICAL_RECORDS",
    "commissioning_script_generator",
    "energization_readiness_check",
]

PHASES = ("pre-functional", "functional", "integrated")

SYSTEM_TYPES = (
    "chilled_water_plant",
    "liquid_cooling_loop",
    "air_handling",
    "switchgear",
    "generator",
    "ups",
)

REFERENCES = [
    {
        "key": "ashrae_g0_construction",
        "text": (
            "ASHRAE Guideline 0, Construction Phase activities: prefunctional "
            "checklists, functional performance testing, issues log, systems "
            "manual and training (cited by phase and activity name; clause "
            "numbers are edition dependent and not held here)"
        ),
    },
    {
        "key": "ashrae_g0_occupancy",
        "text": (
            "ASHRAE Guideline 0, Occupancy and Operations Phase: deferred and "
            "seasonal testing, ongoing trending (cited by phase name)"
        ),
    },
    {
        "key": "ashrae_g11_hvacr",
        "text": (
            "ASHRAE Guideline 1.1, HVAC&R technical requirements for the "
            "commissioning process: static checks before start-up, then "
            "performance under load (cited by title)"
        ),
    },
    {
        "key": "neta_visual_mechanical",
        "text": (
            "NETA Acceptance Testing Specification, visual and mechanical "
            "inspection category (cited by category name)"
        ),
    },
    {
        "key": "neta_electrical_tests",
        "text": (
            "NETA Acceptance Testing Specification, electrical test categories: "
            "insulation resistance, contact resistance, protective-device "
            "settings, grounding-system resistance (cited by category name; no "
            "acceptance values reproduced)"
        ),
    },
    {
        "key": "neta_system_function",
        "text": (
            "NETA Acceptance Testing Specification, system function test "
            "category (cited by category name)"
        ),
    },
    {
        "key": "nfpa70e_safe_work",
        "text": (
            "NFPA 70E, electrically safe work condition and approach and "
            "arc-flash boundary concepts for the safety gates (cited by concept "
            "name; clause numbers not held here)"
        ),
    },
]

_REFERENCE_KEYS = {ref["key"] for ref in REFERENCES}

#: Electrical records an energization gate looks for, by NETA category name.
REQUIRED_ELECTRICAL_RECORDS = {
    "switchgear": (
        "insulation_resistance",
        "contact_resistance",
        "protective_device_settings",
        "grounding_system_resistance",
    ),
    "generator": ("insulation_resistance", "grounding_system_resistance"),
    "ups": ("insulation_resistance", "grounding_system_resistance"),
    "transformer": (
        "insulation_resistance",
        "turns_ratio",
        "grounding_system_resistance",
    ),
    "motor_control": (
        "insulation_resistance",
        "protective_device_settings",
        "grounding_system_resistance",
    ),
}

_MECHANICAL = ("chilled_water_plant", "liquid_cooling_loop", "air_handling")

# Per equipment kind: (phase, text, pass criterion, source key, witness, hold,
# trend logs). Pass criteria name the governing document that holds the value;
# no value is asserted here.
_GENERIC_MECH = {
    "pre-functional": [
        (
            "installation complete and matches the approved submittal",
            "installed arrangement, tag and nameplate agree with the submittal",
            "ashrae_g0_construction",
            False,
            False,
            (),
        ),
        (
            "pipework flushed, filled, vented and pressure tested; strainers clean",
            "test pressure and hold time per the specification; no visible leakage",
            "ashrae_g11_hvacr",
            True,
            True,
            (),
        ),
        (
            "power available, rotation and interlocks proved, safeties set",
            "safeties set to the manufacturer's values; interlocks trip on test",
            "ashrae_g11_hvacr",
            False,
            True,
            (),
        ),
        (
            "instrument calibration records present for control sensors",
            "each control sensor has a calibration record within its interval",
            "ashrae_g0_construction",
            False,
            False,
            (),
        ),
    ],
    "functional": [
        (
            "start, run and stop through the control system in each mode",
            "each commanded mode is reached and held; no alarm on transition",
            "ashrae_g11_hvacr",
            True,
            False,
            ("command state", "status feedback"),
        ),
        (
            "capacity and control stability held at the test load points",
            "controlled variable within the specified band at each load point",
            "ashrae_g11_hvacr",
            True,
            False,
            ("supply temperature", "return temperature", "flow", "power"),
        ),
        (
            "alarm and safety response on simulated fault",
            "alarm annunciates and the specified protective action occurs",
            "ashrae_g0_construction",
            True,
            True,
            ("alarm log",),
        ),
    ],
    "integrated": [
        (
            "loss of one unit: standby starts and the load is carried",
            "load carried within the specified ride-through time; no trip",
            "ashrae_g0_construction",
            True,
            True,
            ("supply temperature", "flow", "unit status"),
        ),
        (
            "loss of normal power: cooling restored on standby power",
            "cooling restored within the specified time; temperatures stay in class",
            "ashrae_g0_construction",
            True,
            True,
            ("supply temperature", "room temperature", "bus voltage"),
        ),
        (
            "deferred and seasonal tests scheduled with their conditions",
            "each deferred test has a trigger condition and an owner",
            "ashrae_g0_occupancy",
            False,
            False,
            (),
        ),
    ],
}

_GENERIC_ELEC = {
    "pre-functional": [
        (
            "visual and mechanical inspection: anchorage, alignment, grounding "
            "connections, labels and torque records",
            "inspection findings closed; torque records present for bolted joints",
            "neta_visual_mechanical",
            True,
            False,
            (),
        ),
        (
            "insulation-resistance test recorded",
            "measured value meets the project or manufacturer limit (value not "
            "held here: supplied with the test plan)",
            "neta_electrical_tests",
            True,
            True,
            (),
        ),
        (
            "grounding-system resistance measured and recorded",
            "measured resistance at or below the project acceptance limit",
            "neta_electrical_tests",
            True,
            True,
            (),
        ),
        (
            "electrically safe work condition established before any work inside "
            "the equipment; boundaries and PPE posted",
            "lockout verified by absence-of-voltage test; boundaries posted",
            "nfpa70e_safe_work",
            True,
            True,
            (),
        ),
    ],
    "functional": [
        (
            "protective-device settings applied from the approved study and "
            "verified by secondary injection",
            "as-left settings equal the approved study; trip times within the "
            "device tolerance stated by the study",
            "neta_electrical_tests",
            True,
            True,
            ("relay event records",),
        ),
        (
            "contact resistance of main and tie devices recorded",
            "measured value meets the project or manufacturer limit",
            "neta_electrical_tests",
            True,
            False,
            (),
        ),
        (
            "system function test: interlocks, transfer and alarm paths operate "
            "as the sequence requires",
            "every interlock and transfer path in the sequence operates",
            "neta_system_function",
            True,
            True,
            ("breaker status", "alarm log"),
        ),
    ],
    "integrated": [
        (
            "load test and transfer under load with the connected systems",
            "transfer completes within the specified time; no load loss",
            "neta_system_function",
            True,
            True,
            ("bus voltage", "load current", "frequency"),
        ),
        (
            "loss-of-source test with the downstream systems running",
            "downstream systems ride through or restart per the sequence",
            "ashrae_g0_construction",
            True,
            True,
            ("bus voltage", "load current", "equipment status"),
        ),
    ],
}

_EQUIPMENT_EXTRA: dict[str, dict[str, list[tuple]]] = {
    "chiller": {
        "pre-functional": [
            (
                "refrigerant charge, oil level and factory start-up report present",
                "manufacturer start-up report signed and findings closed",
                "ashrae_g11_hvacr",
                False,
                True,
                (),
            )
        ],
        "functional": [
            (
                "capacity and efficiency at the specified load steps",
                "capacity and input power within the tolerance stated in the "
                "specification at each step",
                "ashrae_g11_hvacr",
                True,
                False,
                ("chilled water supply", "condenser water supply", "kW", "flow"),
            )
        ],
    },
    "pump": {
        "functional": [
            (
                "flow and head on the pump curve at test speed",
                "measured flow and head agree with the certified curve within "
                "the specification tolerance",
                "ashrae_g11_hvacr",
                True,
                False,
                ("flow", "differential pressure", "speed"),
            )
        ]
    },
    "cooling_tower": {
        "functional": [
            (
                "fan stages, basin level and water treatment in service",
                "each fan stage operates; basin level control holds the band",
                "ashrae_g11_hvacr",
                True,
                False,
                ("entering water", "leaving water", "wet bulb", "fan stage"),
            )
        ]
    },
    "cdu": {
        "functional": [
            (
                "secondary loop flow, approach temperature and filtration "
                "differential at the test load",
                "approach temperature and flow within the specified band",
                "ashrae_g11_hvacr",
                True,
                False,
                ("secondary supply", "primary supply", "flow", "filter dP"),
            )
        ]
    },
    "circuit_breaker": {
        "pre-functional": [
            (
                "mechanism operation count, charging and trip-coil check",
                "breaker closes and trips from each control source",
                "neta_visual_mechanical",
                True,
                False,
                (),
            )
        ]
    },
    "protective_relay": {
        "functional": [
            (
                "relay element pickup and timing by injection, as-found and as-left",
                "as-left values equal the approved study settings",
                "neta_electrical_tests",
                True,
                True,
                ("relay event records",),
            )
        ]
    },
}

_MECH_KINDS = {"chiller", "pump", "cooling_tower", "cdu", "air_handler", "valve"}
_ELEC_KINDS = {
    "switchgear",
    "circuit_breaker",
    "protective_relay",
    "transformer",
    "generator",
    "ups",
    "motor_control",
    "panelboard",
}


def _finite_positive(name: str, value: Any) -> float:
    try:
        number = float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a finite number >= 0") from exc
    if not math.isfinite(number) or number < 0:
        raise ValueError(f"{name} must be a finite number >= 0")
    return number


def _normalise(text: Any) -> str:
    return str(text).strip().lower().replace(" ", "_").replace("-", "_")


def commissioning_script_generator(
    equipment_list: Sequence[Mapping[str, Any]],
    system_type: str,
    phase: str,
) -> dict[str, Any]:
    """Generate a traced commissioning script for one system and phase.

    ``equipment_list`` is a sequence of mappings with ``tag`` and ``kind``
    (``chiller``, ``pump``, ``cooling_tower``, ``cdu``, ``switchgear``,
    ``circuit_breaker``, ``protective_relay``, ...). ``system_type`` is one of
    ``SYSTEM_TYPES`` and ``phase`` one of ``PHASES``.

    Returns the checklist (each item with its pass criterion, source key,
    witness and hold flags and trend logs), the collected witness points, hold
    points and trend logs, the references, warnings, and
    ``generated_not_signed_off``.
    """
    system = _normalise(system_type)
    if system not in SYSTEM_TYPES:
        raise ValueError(f"system_type must be one of {SYSTEM_TYPES}")
    stage = str(phase).strip().lower()
    if stage not in PHASES:
        raise ValueError(f"phase must be one of {PHASES}")
    if not equipment_list:
        raise ValueError("give at least one item of equipment")

    discipline_mech = system in _MECHANICAL
    warnings: list[str] = []
    checklist: list[dict[str, Any]] = []
    seen_tags: set[str] = set()

    for index, equipment in enumerate(equipment_list, start=1):
        if not isinstance(equipment, Mapping):
            raise ValueError("each equipment entry must be a mapping")
        tag = str(equipment.get("tag") or f"ITEM-{index:02d}").strip()
        if tag in seen_tags:
            warnings.append(f"{tag}: duplicate tag in the equipment list")
        seen_tags.add(tag)
        kind = _normalise(equipment.get("kind") or ("equipment" if discipline_mech else "switchgear"))
        if kind not in _MECH_KINDS and kind not in _ELEC_KINDS:
            warnings.append(
                f"{tag}: equipment kind '{kind}' is not held here; the generic "
                f"{'mechanical' if discipline_mech else 'electrical'} items are used"
            )
        base = _GENERIC_MECH if (kind in _MECH_KINDS or discipline_mech) else _GENERIC_ELEC
        if kind in _ELEC_KINDS:
            base = _GENERIC_ELEC
        rows = list(base.get(stage, []))
        rows += list(_EQUIPMENT_EXTRA.get(kind, {}).get(stage, []))
        for position, (text, criteria, source, witness, hold, trends) in enumerate(rows, start=1):
            if source not in _REFERENCE_KEYS:  # pragma: no cover - guard
                raise ValueError(f"unknown source key '{source}'")
            checklist.append(
                {
                    "id": f"{system}-{stage}-{tag}-{position:02d}",
                    "equipment": tag,
                    "kind": kind,
                    "phase": stage,
                    "text": text,
                    "pass_criteria": criteria,
                    "source": source,
                    "witness": bool(witness),
                    "hold_point": bool(hold),
                    "trend_logs": list(trends),
                }
            )

    if stage == "integrated":
        checklist.append(
            {
                "id": f"{system}-integrated-system-99",
                "equipment": "system",
                "kind": "system",
                "phase": stage,
                "text": "issues log closed or dispositioned, systems manual and training complete",
                "pass_criteria": "every open issue has a disposition; training records present",
                "source": "ashrae_g0_construction",
                "witness": False,
                "hold_point": True,
                "trend_logs": [],
            }
        )

    trend_logs = sorted({log for item in checklist for log in item["trend_logs"]})
    return {
        "system_type": system,
        "phase": stage,
        "checklist": checklist,
        "witness_points": [item["id"] for item in checklist if item["witness"]],
        "hold_points": [item["id"] for item in checklist if item["hold_point"]],
        "trend_logs": trend_logs,
        "references": list(REFERENCES),
        "warnings": warnings,
        "generated_not_signed_off": True,
        "notice": (
            "Screening aid: a generated checklist, never a sign-off. The "
            "commissioning authority, the specification and the manufacturer's "
            "requirements govern the executed script. No acceptance values are "
            "held here."
        ),
    }


def energization_readiness_check(
    equipment_type: str,
    test_records_present: Sequence[str],
    grounding_resistance_ohm: float | None = None,
    protection_settings_set: bool = False,
    as_builts: bool = False,
    grounding_limit_ohm: float | None = None,
    safe_work_condition_procedure: bool = False,
) -> dict[str, Any]:
    """Ready or not ready to energize, with an explicit gap list.

    ``test_records_present`` names the NETA test categories whose records are in
    hand. ``grounding_limit_ohm`` is the project acceptance limit for the
    grounding-system resistance: it is project data, so no value is built in,
    and without it the gate reads ``not established``. (NFPA 70's grounding-
    electrode requirement, where a single rod above a stated resistance needs a
    supplemental electrode, is a code minimum for the electrode, not a plant
    acceptance limit; its value and clause are not held here.)

    Returns ``ready``, ``gaps``, the per-gate results, the references and
    ``generated_not_signed_off``.
    """
    kind = _normalise(equipment_type)
    records = {_normalise(record) for record in (test_records_present or [])}
    required = REQUIRED_ELECTRICAL_RECORDS.get(
        kind, ("insulation_resistance", "grounding_system_resistance")
    )

    gaps: list[str] = []
    gates: dict[str, Any] = {}

    missing = [record for record in required if record not in records]
    gates["test_records"] = {"required": list(required), "missing": missing}
    for record in missing:
        gaps.append(
            f"test record missing: {record} (NETA category, no record in hand)"
        )

    resistance = None
    if grounding_resistance_ohm is not None:
        resistance = _finite_positive("grounding_resistance_ohm", grounding_resistance_ohm)
    limit = None
    if grounding_limit_ohm is not None:
        limit = _finite_positive("grounding_limit_ohm", grounding_limit_ohm)

    if resistance is None:
        ground_status = "not established"
        if "grounding_system_resistance" not in missing:
            gaps.append(
                "grounding_system_resistance: ground resistance value not "
                "established; no measurement given"
            )
    elif limit is None:
        ground_status = "not established"
        gaps.append(
            f"ground resistance {resistance:g} ohm measured, acceptance limit "
            "not established (project limit not given)"
        )
    elif resistance > limit:
        ground_status = "fail"
        gaps.append(
            f"ground resistance {resistance:g} ohm is above the project limit "
            f"{limit:g} ohm"
        )
    else:
        ground_status = "pass"
    gates["grounding"] = {
        "measured_ohm": resistance,
        "limit_ohm": limit,
        "status": ground_status,
    }

    gates["protection_settings_set"] = bool(protection_settings_set)
    if not protection_settings_set:
        gaps.append(
            "protective-device settings not applied from an approved study "
            "(as-left setting record not in hand)"
        )

    gates["as_builts"] = bool(as_builts)
    if not as_builts:
        gaps.append("as-built drawings and one-line not issued for the energized configuration")

    if not isinstance(safe_work_condition_procedure, bool):
        raise ValueError("safe_work_condition_procedure must be True or False")
    gates["safe_work_condition_procedure"] = safe_work_condition_procedure
    if not safe_work_condition_procedure:
        gaps.append(
            "procedure for establishing an electrically safe work condition "
            "and posting the approach and arc-flash boundaries not confirmed "
            "(NFPA 70E concept; confirmation is required, not assumed)"
        )

    return {
        "equipment_type": kind,
        "ready": not gaps,
        "gaps": gaps,
        "gates": gates,
        "references": list(REFERENCES),
        "generated_not_signed_off": True,
        "notice": (
            "Screening aid: a readiness gate list, never an energization "
            "authorization. Energization is authorized by the responsible "
            "engineer and the site's electrical safety program."
        ),
    }
