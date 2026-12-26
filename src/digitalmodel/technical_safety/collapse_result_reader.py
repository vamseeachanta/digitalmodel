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
  capacities (in kN, or capacity results of which only the shaft friction is
  taken) and the required tension FOS with its source.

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
refused so that a misspelt section is not silently dropped. A key repeated
within one JSON object (a section, a curve field or an id) is refused, so that
an earlier value is not silently replaced by a later one. JSON ``NaN`` and
``Infinity`` constants are refused. Value checks are those of each summary.

CSV form: ``collapse_document_from_csv`` turns one long-form CSV with the
header ``section,id,value`` into the same document, and a ``.csv`` path given
to ``read_collapse_result`` is read that way. One row per value::

    section,id,value
    schema,,digitalmodel.collapse_result/1   # optional; must match if given
    reference_base_shear_n,,1.0e7            # scalar rows take no id
    design_base_shear_n,,8.0e6
    uc_limit,,1.0
    load_factor_curve,<step>,<load factor>   # file order, steps increasing
    member_uc,<id>,<UC>
    joint_uc,<id>,<UC>
    pile_axial_compression_kn,<pile id>,<load [kN]>
    pile_axial_tension_kn,<pile id>,<load [kN]>

A repeated id, an unknown section, an empty or non-finite value and a base
shear without curve rows are refused.

Not covered here: pile lateral loads
(no lateral capacity routine is wired to the pile summary) and parsers for
specific commercial programs.
"""

from __future__ import annotations

from collections.abc import Mapping
import csv
from dataclasses import dataclass, field
import json
import math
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


def _refuse_repeated_keys(pairs: list[tuple[str, object]]) -> dict[str, object]:
    """``object_pairs_hook`` for ``json.loads``: build the object, refusing a repeated key.

    Domain: the (key, value) pairs of one JSON object as the JSON parser gives
    them; keys are always ``str``. Values are not checked here; each summary
    checks its own (``digitalmodel.common.validate`` or ``_screening``).
    """
    obj: dict[str, object] = {}
    for key, value in pairs:
        if key in obj:
            raise ValueError(f"JSON key {key!r} is repeated in one object; "
                             "each section, field and id may appear once")
        obj[key] = value
    return obj


CSV_HEADER = ("section", "id", "value")
CSV_SCALARS = ("reference_base_shear_n", "design_base_shear_n", "uc_limit")
CSV_ID_SECTIONS = ("member_uc", "joint_uc", "pile_axial_compression_kn", "pile_axial_tension_kn")


def _csv_number(text: str, where: str) -> float:
    try:
        value = float(text)
    except ValueError:
        value = math.nan
    if not math.isfinite(value):
        raise ValueError(f"{where}: value must be a finite number, got {text!r}")
    return value


def collapse_document_from_csv(source: str | PathLike[str]) -> dict[str, object]:
    """Convert a long-form ``section,id,value`` CSV to a collapse-result document.

    The returned mapping has the layout of schema ``digitalmodel.collapse_result/1``
    and is checked further by ``read_collapse_result``.
    """
    with Path(source).open(encoding="utf-8", newline="") as handle:
        try:
            rows = list(csv.reader(handle, strict=True))
        except csv.Error as exc:
            raise ValueError(f"malformed CSV: {exc}") from exc
    if not rows or tuple(c.strip() for c in rows[0]) != CSV_HEADER:
        raise ValueError(f"the CSV header must be {','.join(CSV_HEADER)}")
    doc: dict[str, object] = {}
    curve_steps: list[float] = []
    curve_factors: list[float] = []
    scalars: dict[str, float] = {}
    sections: dict[str, dict[str, float]] = {}
    count = 0
    for line, row in enumerate(rows[1:], start=2):
        if not row:
            continue
        if len(row) != 3:
            raise ValueError(f"line {line}: expected 3 fields, got {len(row)}")
        section, key, text = row[0].strip(), row[1], row[2].strip()
        if section not in CSV_ID_SECTIONS:
            key = key.strip()
        where = f"line {line} ({section})"
        count += 1
        if section == "schema":
            if key:
                raise ValueError(f"{where}: the schema row takes no id")
            if text != SCHEMA:
                raise ValueError(f"{where}: schema must be {SCHEMA!r}, got {text!r}")
            if "schema" in doc:
                raise ValueError(f"{where}: schema row repeated")
            doc["schema"] = text
        elif section in CSV_SCALARS:
            if key:
                raise ValueError(f"{where}: {section} takes no id")
            if section in scalars:
                raise ValueError(f"{where}: {section} repeated")
            scalars[section] = _csv_number(text, where)
        elif section == "load_factor_curve":
            step = _csv_number(key, f"{where} step") if key else math.nan
            if not math.isfinite(step):
                raise ValueError(f"{where}: the id must be a finite step number")
            if step in curve_steps:
                raise ValueError(f"{where}: step {key} repeated")
            curve_steps.append(step)
            curve_factors.append(_csv_number(text, where))
        elif section in CSV_ID_SECTIONS:
            if not key.strip():
                raise ValueError(f"{where}: a {section} row needs an id")
            entries = sections.setdefault(section, {})
            if key in entries:
                raise ValueError(f"{where}: id {key!r} repeated")
            entries[key] = _csv_number(text, where)
        else:
            raise ValueError(f"{where}: unknown section {section!r}")
    if count == 0:
        raise ValueError("the CSV has no rows after the header")
    doc.setdefault("schema", SCHEMA)
    shears = {k: scalars[k] for k in CSV_SCALARS[:2] if k in scalars}
    if curve_steps:
        doc["load_factor_curve"] = {"steps": curve_steps, "load_factors": curve_factors,
                                    **shears}
    elif shears:
        raise ValueError("base shear rows need load_factor_curve rows")
    for section in CSV_ID_SECTIONS:
        if section in sections:
            doc[section] = sections[section]
    if "uc_limit" in scalars:
        doc["uc_limit"] = scalars["uc_limit"]
    return doc


def _load(source: Mapping[str, object] | str | PathLike[str]) -> Mapping[str, object]:
    if isinstance(source, Mapping):
        return source
    if Path(source).suffix.lower() == ".csv":
        return collapse_document_from_csv(source)
    text = Path(source).read_text(encoding="utf-8")
    doc = json.loads(text, parse_constant=_refuse_constant,
                     object_pairs_hook=_refuse_repeated_keys)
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

    source: a JSON file path, a ``.csv`` path in the long form of
        ``collapse_document_from_csv``, or the already-parsed mapping.
    pile_capacities: pile id to ``PileCapacityResult`` or capacity [kN];
        needed for the pile FOS, together with ``required_fos`` and
        ``required_fos_source`` (no default FOS is applied).
    pile_tension_capacities: pile id to tension capacity [kN], or to a capacity
        result accepted by ``summarise_pile_tension_fos``; needed for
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
