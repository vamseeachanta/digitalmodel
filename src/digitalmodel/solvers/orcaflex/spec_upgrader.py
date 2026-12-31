"""Detect model type from generic spec and suggest domain-specific upgrade.

Heuristics:
- Riser: vertical line from vessel to seabed, flex joint, buoyancy modules
- Mooring: multiple radial lines from vessel, anchor endpoints, chain/wire segments
- Pipeline: single long line, pipeline material, coating definitions
"""

from __future__ import annotations

import re
from copy import deepcopy
from dataclasses import dataclass, field
from enum import Enum
from pathlib import Path
from typing import Any

from digitalmodel.common.validate import finite, positive

_METRES_PER_FOOT = 0.3048  # international foot


class DetectedModelType(str, Enum):
    RISER = "riser"
    MOORING = "mooring"
    PIPELINE = "pipeline"
    GENERIC = "generic"  # can't determine


@dataclass
class DetectionResult:
    model_type: DetectedModelType
    confidence: float  # 0.0-1.0
    evidence: list[str] = field(default_factory=list)


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

_RISER_NAME_PATTERNS = re.compile(
    r"(flex|riser|umbilical|hose|jumper)", re.IGNORECASE
)
_MOORING_NAME_PATTERNS = re.compile(
    r"(chain|wire|polyester|nylon|hmpe|leg)", re.IGNORECASE
)
_PIPELINE_NAME_PATTERNS = re.compile(
    r"(pipe|pipeline|coating|flowline)", re.IGNORECASE
)


def _get_generic(spec: dict) -> dict:
    """Return the generic section, or empty dict."""
    return spec.get("generic", {}) or {}


def _get_lines(generic: dict) -> list[dict]:
    return generic.get("lines", []) or []


def _get_line_types(generic: dict) -> list[dict]:
    return generic.get("line_types", []) or []


def _get_vessels(generic: dict) -> list[dict]:
    return generic.get("vessels", []) or []


def _get_connection_data(line: dict) -> list[dict]:
    """Return [EndA, EndB, ...] connection rows keyed by their column names.

    The connection key is a compound YAML key such as
    ``Connection, ConnectionX, ConnectionY, ConnectionZ``; Orcina text data
    files allow its columns in any order, so each value is read by header.
    """
    props = line.get("properties", {}) or {}
    for key, val in props.items():
        if not isinstance(key, str):
            continue
        columns = [c.strip() for c in key.split(",")]
        if "Connection" in columns and isinstance(val, list) and len(val) >= 2:
            return [dict(zip(columns, row)) if isinstance(row, list) else {} for row in val]
    return []


def _connection_name(row: dict) -> str:
    """Return the ``Connection`` value of a connection row."""
    value = row.get("Connection") if isinstance(row, dict) else None
    return "" if value is None else str(value)


def _metres_per_unit(generic: dict) -> float:
    general = generic.get("general_properties") or {}
    system = general.get("UnitsSystem", "SI")
    unit = general.get("LengthUnits", {"SI": "m", "US": "ft"}.get(system))
    if unit == "ft":
        return _METRES_PER_FOOT
    if unit != "m":
        raise ValueError("LengthUnits must be m or ft")
    return 1.0


def _connection_z(row: dict, spec: dict) -> float | None:
    """Global elevation in metres of a connection row, or None when not established.

    ``ConnectionZ`` is read by its column name. An ``Anchored`` end is
    seabed-relative, so it is resolved only on a demonstrably flat bed
    (``SeabedType`` absent or ``Flat`` and zero slope); a profile or sloping
    bed returns None because its local elevation is not resolved here. A
    vessel end is resolved only for an upright vessel with a known position.
    Accepted input: finite real ``ConnectionZ``, vessel z and WaterSurfaceZ
    and a finite positive depth; anything else raises.
    """
    if "ConnectionZ" not in row:
        return None
    generic = _get_generic(spec)
    scale = _metres_per_unit(generic)
    local = finite("ConnectionZ", row["ConnectionZ"])
    name = _connection_name(row)
    if name == "Anchored":
        environment = spec.get("environment") or {}
        water = environment.get("water") or {}
        bed = environment.get("seabed") or {}
        raw = environment.get("raw_properties") or {}
        # Orcina Seabed data: a Profile bed's elevation varies with position.
        if (water.get("depth") is None or bed.get("slope", 0)
                or raw.get("SeabedType", "Flat") != "Flat"):
            return None
        surface = finite("WaterSurfaceZ", raw.get("WaterSurfaceZ", water.get("surface_z", 0)))
        return (surface - positive("depth", water["depth"]) + local) * scale
    for vessel in _get_vessels(generic):
        if vessel.get("name") == name:
            position = vessel.get("initial_position")
            props = vessel.get("properties") or {}
            if (not position or len(position) != 3 or props.get("InitialHeel")
                    or props.get("InitialTrim") or vessel.get("connection") not in (None, "Free", "Fixed")):
                return None
            return (finite("initial_position z", position[2]) + local) * scale
    return None


def _line_segment_data(line: dict) -> list[list]:
    """Read section type and length by header, independent of mesh columns."""
    for key, rows in (line.get("properties") or {}).items():
        columns = [c.strip() for c in key.split(",")] if isinstance(key, str) else []
        if "LineType" not in columns or len(columns) == 1:
            continue
        if "Length" not in columns or not isinstance(rows, list):
            raise ValueError("missing section Length table")
        kind, length = columns.index("LineType"), columns.index("Length")
        sections = []
        for row in rows:
            if not isinstance(row, list) or len(row) <= max(kind, length):
                raise ValueError("missing section Length")
            try:
                sections.append([row[kind], positive("Length", row[length])])
            except TypeError as exc:
                raise ValueError(str(exc)) from exc
        return sections
    return []


def _total_line_length(line: dict) -> float:
    return sum(seg[1] for seg in _line_segment_data(line))


def _segment_type_names(line: dict) -> list[str]:
    """Return all line type names used in segments."""
    names = []
    for seg in _line_segment_data(line):
        if isinstance(seg, list) and len(seg) >= 1:
            names.append(str(seg[0]))
    return names


# ---------------------------------------------------------------------------
# Per-type scoring
# ---------------------------------------------------------------------------

def _score_riser(spec: dict) -> tuple[float, list[str]]:
    """Score likelihood the spec is a riser model."""
    generic = _get_generic(spec)
    lines = _get_lines(generic)
    line_types = _get_line_types(generic)
    vessels = _get_vessels(generic)
    evidence: list[str] = []
    score = 0.0

    # Signal: has vessel(s)
    if vessels:
        # Check if a line connects to a vessel at its top end
        vessel_names = {v.get("name", "") for v in vessels}
        for line in lines:
            conn = _get_connection_data(line)
            if len(conn) >= 2:
                end_a_name = _connection_name(conn[0])
                end_b_name = _connection_name(conn[1])
                # Riser pattern: one end at vessel, other at seabed/anchored
                vessel_end = end_a_name in vessel_names or end_b_name in vessel_names
                anchor_end = "Anchored" in (end_a_name, end_b_name)
                if vessel_end and anchor_end:
                    # Check vertical span
                    z_a = _connection_z(conn[0], spec)
                    z_b = _connection_z(conn[1], spec)
                    if z_a is not None and z_b is not None:
                        span = abs(z_a - z_b)
                        if span > 5.0:
                            score += 0.3
                            evidence.append(
                                f"Line '{line.get('name')}' spans {span:.1f}m "
                                f"vertically from vessel to seabed"
                            )
                            break

    # Signal: line type names suggest riser
    for lt in line_types:
        name = lt.get("name", "")
        if _RISER_NAME_PATTERNS.search(name):
            score += 0.3
            evidence.append(f"Line type name '{name}' matches riser pattern")
            break

    # Signal: line names suggest riser
    for line in lines:
        name = line.get("name", "")
        if _RISER_NAME_PATTERNS.search(name):
            score += 0.2
            evidence.append(f"Line name '{name}' matches riser pattern")
            break

    # Signal: has buoyancy modules (buoys_6d) attached to lines
    buoys = generic.get("buoys_6d", []) or []
    for buoy in buoys:
        props = buoy.get("properties", {}) or {}
        # Buoyancy modules typically have supported lines or net buoyancy
        volume = buoy.get("volume", 0) or 0
        if volume and float(volume) > 0:
            score += 0.2
            evidence.append(
                f"Buoy '{buoy.get('name')}' has positive volume "
                f"(buoyancy module)"
            )
            break

    # Signal: flex joints present
    flex_joints = generic.get("flex_joints", []) or []
    if flex_joints:
        score += 0.3
        evidence.append(f"Has {len(flex_joints)} flex joint(s)")

    # Signal: single line (or very few) -- risers typically have 1-2 lines
    if 1 <= len(lines) <= 3:
        score += 0.1
        evidence.append(f"Has {len(lines)} line(s), typical for riser")

    return min(score, 1.0), evidence


def _score_mooring(spec: dict) -> tuple[float, list[str]]:
    """Score likelihood the spec is a mooring model."""
    generic = _get_generic(spec)
    lines = _get_lines(generic)
    line_types = _get_line_types(generic)
    vessels = _get_vessels(generic)
    evidence: list[str] = []
    score = 0.0

    # Signal: multiple lines radiating from same vessel/buoy
    if vessels or generic.get("buoys_6d"):
        connection_sources: dict[str, int] = {}
        anchored_count = 0
        for line in lines:
            conn = _get_connection_data(line)
            if len(conn) >= 2:
                end_a = _connection_name(conn[0])
                end_b = _connection_name(conn[1])
                if end_a and end_a != "Anchored":
                    connection_sources[end_a] = (
                        connection_sources.get(end_a, 0) + 1
                    )
                if end_b and end_b != "Anchored":
                    connection_sources[end_b] = (
                        connection_sources.get(end_b, 0) + 1
                    )
                if end_a == "Anchored" or end_b == "Anchored":
                    anchored_count += 1

        # Multiple lines from same source
        for source, count in connection_sources.items():
            if count >= 3:
                score += 0.25
                evidence.append(
                    f"{count} lines connect to '{source}' (radial pattern)"
                )
                break

        # Multiple anchored endpoints
        if anchored_count >= 3:
            score += 0.25
            evidence.append(
                f"{anchored_count} lines have 'Anchored' endpoints"
            )

    # Signal: line types with chain/wire/polyester names
    for lt in line_types:
        name = lt.get("name", "")
        if _MOORING_NAME_PATTERNS.search(name):
            score += 0.25
            evidence.append(
                f"Line type name '{name}' matches mooring pattern"
            )
            break

    # Signal: line names with mooring keywords (Leg, chain, wire)
    mooring_line_count = 0
    for line in lines:
        name = line.get("name", "")
        if _MOORING_NAME_PATTERNS.search(name):
            mooring_line_count += 1
    if mooring_line_count >= 2:
        score += 0.25
        evidence.append(
            f"{mooring_line_count} lines have mooring-type names"
        )

    # Signal: winches with pretension
    winches = generic.get("winches", []) or []
    if winches:
        score += 0.15
        evidence.append(f"Has {len(winches)} winch(es)")

    # Signal: many lines (moorings typically 3+, often 6-16)
    if len(lines) >= 4:
        score += 0.1
        evidence.append(f"Has {len(lines)} lines, typical for mooring")

    return min(score, 1.0), evidence


def _score_pipeline(spec: dict) -> tuple[float, list[str]]:
    """Score likelihood the spec is a pipeline model."""
    generic = _get_generic(spec)
    lines = _get_lines(generic)
    line_types = _get_line_types(generic)
    vessels = _get_vessels(generic)
    evidence: list[str] = []
    score = 0.0

    # Signal: no vessels
    if not vessels:
        score += 0.15
        evidence.append("No vessels defined (typical for pipeline)")

    # Validate all section totals before using any as classification evidence.
    totals = [_total_line_length(line) * _metres_per_unit(generic) for line in lines]
    for line, length in zip(lines, totals):
        if length > 100.0:
            score += 0.3
            evidence.append(
                f"Line '{line.get('name')}' is {length:.0f}m long"
            )
            break

    # Signal: line type with pipeline/coating keywords
    for lt in line_types:
        name = lt.get("name", "")
        if _PIPELINE_NAME_PATTERNS.search(name):
            score += 0.3
            evidence.append(
                f"Line type name '{name}' matches pipeline pattern"
            )
            break

    # Signal: coating properties on line types
    for lt in line_types:
        props = lt.get("properties", {}) or {}
        coating = props.get("CoatingThickness")
        if coating is not None and coating != 0:
            score += 0.2
            evidence.append(
                f"Line type '{lt.get('name')}' has coating "
                f"(thickness={coating})"
            )
            break

    # Signal: line name contains pipeline
    for line in lines:
        name = line.get("name", "")
        if _PIPELINE_NAME_PATTERNS.search(name):
            score += 0.2
            evidence.append(f"Line name '{name}' matches pipeline pattern")
            break

    # Signal: both ends anchored (no vessel attachment)
    for line in lines:
        conn = _get_connection_data(line)
        if len(conn) >= 2:
            end_a = _connection_name(conn[0])
            end_b = _connection_name(conn[1])
            if end_a == "Anchored" and end_b == "Anchored":
                score += 0.15
                evidence.append(
                    f"Line '{line.get('name')}' has both ends anchored"
                )
                break

    # Signal: support types (sleepers, etc.)
    support_types = generic.get("support_types", []) or []
    if support_types:
        score += 0.1
        evidence.append(
            f"Has {len(support_types)} support type(s) "
            f"(e.g. sleepers)"
        )

    return min(score, 1.0), evidence


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def detect_model_type(spec: dict) -> DetectionResult:
    """Analyze a generic spec and detect the actual model type.

    Scores the spec against riser, mooring, and pipeline heuristics
    and returns the highest-scoring type.  If no type scores above
    0.3, returns ``DetectedModelType.GENERIC``.
    """
    generic = _get_generic(spec)
    if not generic:
        return DetectionResult(
            model_type=DetectedModelType.GENERIC,
            confidence=0.0,
            evidence=["No 'generic' section found in spec"],
        )

    riser_score, riser_evidence = _score_riser(spec)
    mooring_score, mooring_evidence = _score_mooring(spec)
    pipeline_score, pipeline_evidence = _score_pipeline(spec)

    scores = {
        DetectedModelType.RISER: (riser_score, riser_evidence),
        DetectedModelType.MOORING: (mooring_score, mooring_evidence),
        DetectedModelType.PIPELINE: (pipeline_score, pipeline_evidence),
    }

    best_type = max(scores, key=lambda t: scores[t][0])
    best_score, best_evidence = scores[best_type]

    # Require a minimum confidence threshold
    if best_score < 0.3:
        all_evidence = []
        for _score, ev in scores.values():
            for e in ev:
                all_evidence.append(e)
        if not all_evidence:
            all_evidence.append("No strong signals for any model type")
        return DetectionResult(
            model_type=DetectedModelType.GENERIC,
            confidence=best_score,
            evidence=all_evidence,
        )

    return DetectionResult(
        model_type=best_type,
        confidence=best_score,
        evidence=best_evidence,
    )


def upgrade_spec(spec: dict, target_type: DetectedModelType) -> dict:
    """Rewrite a generic spec to use domain-specific sections.

    Riser conversion supports one line and one vessel with scalar line-type
    properties. Native table layouts and unmapped values remain in ``generic``
    for lossless offline generation. The input and all its nested values are
    left unchanged. Other model types remain unsupported.
    """
    if target_type != DetectedModelType.RISER:
        raise NotImplementedError(
            "upgrade_spec for this model type is planned for v2. "
            "Use detect_model_type() for detection only."
        )
    if any(spec.get(key) is not None for key in ("riser", "mooring", "pipeline")):
        raise ValueError("Expected a generic input without a typed domain section")

    from .modular_generator.riser_conversion import extract_riser

    upgraded = deepcopy(spec)
    generic = upgraded.get("generic")
    if not isinstance(generic, dict):
        raise ValueError("Riser conversion requires a generic section")
    riser = extract_riser(generic)
    upgraded["riser"] = riser.model_dump(mode="json", exclude_unset=True)
    return upgraded


# ---------------------------------------------------------------------------
# CLI entry point
# ---------------------------------------------------------------------------

if __name__ == "__main__":
    import sys

    from digitalmodel.solvers.orcaflex.yaml_utils import load_yaml_document

    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <spec.yml>")
        sys.exit(1)

    spec_path = Path(sys.argv[1])
    spec = load_yaml_document(spec_path)

    result = detect_model_type(spec)
    print(f"Type: {result.model_type.value} (confidence: {result.confidence:.0%})")
    for e in result.evidence:
        print(f"  - {e}")
