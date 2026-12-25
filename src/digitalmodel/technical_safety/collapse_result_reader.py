"""Reader for a solver-neutral collapse-result document.

#3840 item 4, reader step: one JSON document of a damaged-state or collapse
(pushover) analysis, written by any frame program's post-processor, is passed
section by section to the existing summaries:

- ``load_factor_curve`` to ``summarise_load_factor_curve`` (peak load factor
  and reserve strength ratio);
- ``member_uc`` and ``joint_uc`` to ``summarise_unity_checks``;
- ``pile_axial_compression_kn`` to ``summarise_pile_fos``, only when the
  caller gives the pile capacities and the required FOS with its source;
- ``pile_axial_tension_kn`` (tension as positive magnitudes) to
  ``summarise_pile_tension_fos``, only when the caller gives the tension
  capacities in kN and the required tension FOS with its source.

Document layout (schema ``digitalmodel.collapse_result/1``)::

    {
      "schema": "digitalmodel.collapse_result/1",
      "load_factor_curve": {
        "load_factors": [...],             # lambda at each step
        "steps": [...],                    # optional, strictly increasing
        "reference_base_shear_n": 1.0e7,   # P_ref [N]
        "design_base_shear_n": 8.0e6       # P_100 [N]
      },
      "member_uc": {"<id>": UC, ...},
      "joint_uc": {"<id>": UC, ...},
      "uc_limit": 1.0,                     # optional, applies to both UC sets
      "pile_axial_compression_kn": {"<pile id>": load [kN], ...},
      "pile_axial_tension_kn": {"<pile id>": load [kN], ...}
    }

Every section is optional, but at least one must be present. An absent
section, and a pile section without capacities, is listed in
``not_evaluated`` with a note; it is never read as a pass. Unknown keys are
refused so that a misspelt section is not silently dropped. JSON ``NaN`` and
``Infinity`` constants are refused. Value checks are those of each summary.

Not covered here: tension capacity from ``pile_capacity``, pile lateral loads (no lateral capacity routine is wired
to the pile summary), parsers for specific commercial programs, and a CSV
form of the document.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
import json
from os import PathLike
from pathlib import Path

from digitalmodel.common._screening import require_positive
from digitalmodel.technical_safety.collapse_summary import (
    LoadFactorSummary,
    summarise_load_factor_curve,
)
from digitalmodel.technical_safety.pile_fos_summary import (
    PileFOSSummary,
    summarise_pile_fos,
    summarise_pile_tension_fos,
)
from digitalmodel.technical_safety.unity_check_summary import (
    UnityCheckSummary,
    summarise_unity_checks,
)

SCHEMA = "digitalmodel.collapse_result/1"
SECTIONS = ("load_factor_curve", "member_uc", "joint_uc", "pile_axial_compression_kn",
            "pile_axial_tension_kn")
TOP_KEYS = frozenset(("schema", "uc_limit") + SECTIONS)
CURVE_KEYS = frozenset(
    ("load_factors", "steps", "reference_base_shear_n", "design_base_shear_n")
)
CURVE_REQUIRED = ("load_factors", "reference_base_shear_n", "design_base_shear_n")


@dataclass(frozen=True)
class CollapseResultSummary:
    load_factor: LoadFactorSummary | None
    members: UnityCheckSummary | None
    joints: UnityCheckSummary | None
    piles: PileFOSSummary | None
    tension_piles: PileFOSSummary | None
    not_evaluated: tuple[str, ...]  # sections not summarised, in SECTIONS order
    notes: dict[str, str] = field(default_factory=dict)  # section to reason
    schema: str = SCHEMA


def _refuse_constant(name: str) -> float:
    raise ValueError(f"JSON constant {name} is not a finite number")


def _load(source: Mapping[str, object] | str | PathLike[str]) -> Mapping[str, object]:
    if isinstance(source, Mapping):
        return source
    text = Path(source).read_text(encoding="utf-8")
    doc = json.loads(text, parse_constant=_refuse_constant)
    if not isinstance(doc, Mapping):
        raise ValueError("a collapse-result document must be a JSON object")
    return doc


def _unknown(keys, allowed, where: str) -> None:
    extra = sorted(str(k) for k in keys if k not in allowed)
    if extra:
        raise ValueError(f"unknown key(s) in {where}: {extra}")


def _mapping(doc: Mapping[str, object], key: str) -> Mapping[str, object]:
    value = doc[key]
    if not isinstance(value, Mapping):
        raise ValueError(f"{key} must be a mapping of id to value, got {type(value).__name__}")
    return value


def read_collapse_result(
    source: Mapping[str, object] | str | PathLike[str],
    *,
    pile_capacities: Mapping[str, object] | None = None,
    required_fos: float | None = None,
    required_fos_source: str | None = None,
    pile_tension_capacities: Mapping[str, object] | None = None,
    required_tension_fos: float | None = None,
    required_tension_fos_source: str | None = None,
) -> CollapseResultSummary:
    """Summarise every section of a solver-neutral collapse-result document.

    source: a JSON file path, or the already-parsed mapping.
    pile_capacities: pile id to ``PileCapacityResult`` or capacity [kN];
        needed for the pile FOS, together with ``required_fos`` and
        ``required_fos_source`` (no default FOS is applied).
    pile_tension_capacities: pile id to tension capacity [kN]; needed for
        the tension FOS, together with ``required_tension_fos`` and
        ``required_tension_fos_source``.
    """
    doc = _load(source)
    if doc.get("schema") != SCHEMA:
        raise ValueError(f"schema must be {SCHEMA!r}, got {doc.get('schema')!r}")
    _unknown(doc.keys(), TOP_KEYS, "the document")
    if not any(k in doc for k in SECTIONS):
        raise ValueError(f"no result section: give at least one of {SECTIONS}")
    if pile_capacities is not None and required_fos is None:
        raise ValueError("pile_capacities need required_fos and required_fos_source")
    if pile_tension_capacities is not None and required_tension_fos is None:
        raise ValueError("pile_tension_capacities need required_tension_fos and "
                         "required_tension_fos_source")

    limit = 1.0
    if "uc_limit" in doc:
        value = doc["uc_limit"]
        if isinstance(value, bool):
            raise ValueError("uc_limit must be a number, got a bool")
        limit = require_positive("uc_limit", value)

    notes: dict[str, str] = {}
    load_factor = members = joints = piles = tension_piles = None

    if "load_factor_curve" in doc:
        curve = _mapping(doc, "load_factor_curve")
        _unknown(curve.keys(), CURVE_KEYS, "load_factor_curve")
        for key in CURVE_REQUIRED:
            if key not in curve:
                raise ValueError(f"load_factor_curve needs {key}")
        load_factor = summarise_load_factor_curve(
            curve["load_factors"],
            reference_base_shear_n=curve["reference_base_shear_n"],
            design_base_shear_n=curve["design_base_shear_n"],
            steps=curve.get("steps"),
        )
    if "member_uc" in doc:
        members = summarise_unity_checks(_mapping(doc, "member_uc"), kind="member", limit=limit)
    if "joint_uc" in doc:
        joints = summarise_unity_checks(_mapping(doc, "joint_uc"), kind="joint", limit=limit)
    if "pile_axial_compression_kn" in doc:
        loads = _mapping(doc, "pile_axial_compression_kn")
        if pile_capacities is None:
            notes["pile_axial_compression_kn"] = (
                "no pile capacities were given, so the pile FOS is not evaluated"
            )
        else:
            piles = summarise_pile_fos(
                loads,
                pile_capacities,
                required_fos=required_fos,
                required_fos_source=required_fos_source,
            )

    if "pile_axial_tension_kn" in doc:
        loads = _mapping(doc, "pile_axial_tension_kn")
        if pile_tension_capacities is None:
            notes["pile_axial_tension_kn"] = (
                "no pile tension capacities were given, so the tension FOS is not evaluated"
            )
        else:
            tension_piles = summarise_pile_tension_fos(
                loads,
                pile_tension_capacities,
                required_fos=required_tension_fos,
                required_fos_source=required_tension_fos_source,
            )

    results = {
        "load_factor_curve": load_factor,
        "member_uc": members,
        "joint_uc": joints,
        "pile_axial_compression_kn": piles,
        "pile_axial_tension_kn": tension_piles,
    }
    for key in SECTIONS:
        if key not in doc:
            notes[key] = "section absent from the document"
    not_evaluated = tuple(k for k in SECTIONS if results[k] is None)
    return CollapseResultSummary(
        load_factor=load_factor,
        members=members,
        joints=joints,
        piles=piles,
        tension_piles=tension_piles,
        not_evaluated=not_evaluated,
        notes=notes,
    )
