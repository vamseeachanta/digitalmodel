# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Offline starting-shape geometry screen; no solver bindings are loaded.

Basis:
* AQG r0 section 4 G0.6 (acceptance policy, not a licensed standard),
  transcribed in solvers/orcaflex/docs/agent-pack.md, C06.
* OpenStax, Calculus Volume 3 (2016), section 2.2, Theorem 2.2:
  https://openstax.org/books/calculus-volume-3/pages/2-2-vectors-in-three-dimensions
  Each chord d = sqrt(dx**2 + dy**2 + dz**2); polyline length = sum(d).
* Orcina online help (accessed 2026-10-19), Line data: User specified
  starting shape; Structure; Object connections:
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Userspecifiedstartingshape.htm
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Structure.htm
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/Objectconnections.htm

Rows describe node positions; sections run from end A to end B and contain
unstretched lengths. This compares polyline lengths to those lengths as an
AQG screen, not as an assertion of static equilibrium or allowable strain.
Diameter provenance cannot be inferred from XYZ rows. Unsupported dependencies,
units and coordinate frames remain explicitly NOT_EVALUATED.
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from math import dist, fsum, isfinite, ulp
from typing import Any, Literal

# AQG r0 section 4 G0.6, C06 in solvers/orcaflex/docs/agent-pack.md:
ARC_LENGTH_RELATIVE_LIMIT = 0.001  # 0.1 percent expressed as a fraction.
ENDPOINT_LIMIT_M = 0.01  # Endpoint distance, metres; inclusive.

Status = Literal["PASS", "FAIL", "NOT_EVALUATED"]


@dataclass(frozen=True)
class StartingShapeFinding:
    line: str
    check: str
    status: Status
    message: str
    actual: float | None = None
    limit: float | None = None


def _finite(value: Any) -> bool:
    try:
        return (isinstance(value, (int, float)) and not isinstance(value, bool)
                and isfinite(value))
    except OverflowError:
        return False


def _table(mapping: dict, required: tuple[str, ...]) -> list[dict] | None:
    """Read combined YAML headers or parallel arrays, without broadcasting."""
    candidates = []
    for key, rows in mapping.items():
        if not isinstance(key, str) or "," not in key:
            continue
        columns = [c.strip() for c in key.split(",")]
        if not set(required).issubset(columns):
            continue
        if len(columns) != len(set(columns)) or not isinstance(rows, list):
            raise ValueError("Invalid table header or rows")
        parsed = []
        for row in rows:
            if not isinstance(row, list) or len(row) > len(columns):
                raise ValueError("Invalid table row")
            item = dict(zip(columns, row))
            if not set(required).issubset(item):
                raise ValueError("Table row is missing required columns")
            parsed.append(item)
        candidates.append(parsed)
    if any(column in mapping for column in required):
        arrays = [mapping.get(column) for column in required]
        if not all(isinstance(array, list) for array in arrays):
            raise ValueError("Parallel table columns must all be arrays")
        if len({len(array) for array in arrays}) != 1:
            raise ValueError("Parallel table columns have different row counts")
        parsed = [dict(zip(required, values)) for values in zip(*arrays)]
        # Preserve optional segmentation and coordinate-frame columns.
        optional = {
            ("LineType", "Length"): ("NumberOfSegments", "TargetSegmentLength"),
            ("Connection", "ConnectionX", "ConnectionY", "ConnectionZ"):
                ("ConnectionzRelativeTo",),
        }.get(required, ())
        for column in optional:
            if column in mapping:
                values = mapping[column]
                if not isinstance(values, list) or len(values) != len(parsed):
                    raise ValueError("Optional column has a different row count")
                for item, value in zip(parsed, values):
                    item[column] = value
        candidates.append(parsed)
    if len(candidates) > 1:
        raise ValueError("Ambiguous duplicate table encodings")
    return candidates[0] if candidates else None


def _has_dependencies(value: Any, seen: set[int] | None = None) -> bool:
    """Do not mistake a partial mapping for resolved inherited geometry."""
    seen = set() if seen is None else seen
    if not isinstance(value, (dict, list)) or id(value) in seen:
        return False
    seen.add(id(value))
    if isinstance(value, dict):
        # Data names are read case-insensitively (assumed, as for UnitsSystem).
        if any(isinstance(k, str) and k.strip().casefold() in ("basefile", "includefile")
               for k in value):
            return True
        value = value.values()
    return any(_has_dependencies(item, seen) for item in value)


# Line data names read by this screen. Orcina, Text data files: assignments
# apply in file order and row indices in Name[i] are one-based. Reading names
# case-insensitively is assumed; the Orcina pages do not state it.
_LINE_NAMES = {name.casefold(): name for name in (
    "Name", "StaticsStep1", "LengthAndEndOrientations",
    "StartingShapeX", "StartingShapeY", "StartingShapeZ",
    "LineType", "Length", "NumberOfSegments", "TargetSegmentLength",
    "Connection", "ConnectionX", "ConnectionY", "ConnectionZ", "ConnectionzRelativeTo",
)}
_TABLE_COLUMNS = set(_LINE_NAMES.values()) - {
    "Name", "StaticsStep1", "LengthAndEndOrientations"}
_INDEXED = re.compile(r"\s*(\w+)\s*\[\s*(\d+)\s*\]\s*", re.ASCII)
# End properties address the first (A) or last (B) connection row.
_END_PROPERTY = re.compile(r"\s*end([ab])(connection|x|y|z|zrelativeto)\s*",
                           re.ASCII | re.IGNORECASE)


def _canonical(name: str) -> str:
    return _LINE_NAMES.get(name.strip().casefold(), name)


def _set_cell(line: dict, column: str, row: int | None, value: Any) -> None:
    """Set one cell of the table holding ``column``; row None is the last row."""
    holders = []
    for key, rows in line.items():
        if key == column and isinstance(rows, list):
            holders.append((key, None))
        elif isinstance(key, str) and "," in key and isinstance(rows, list):
            columns = [c.strip() for c in key.split(",")]
            if column in columns:
                holders.append((key, columns.index(column)))
    if len(holders) != 1:
        raise ValueError(f"No single table holds {column}")
    key, position = holders[0]
    rows = list(line[key])
    index = len(rows) - 1 if row is None else row
    if not 0 <= index < len(rows):
        raise ValueError(f"{column} row {index + 1} is outside the table")
    if position is None:
        rows[index] = value
    elif isinstance(rows[index], list) and position < len(rows[index]):
        rows[index] = list(rows[index])
        rows[index][position] = value
    else:
        raise ValueError(f"{column} row {index + 1} has no such column")
    line[key] = rows


def _effective_line(line: dict) -> tuple[dict, str | None]:
    """Apply line assignments in mapping (file) order with canonical names.

    A whole-column or table assignment replaces earlier ones. An indexed
    edit (``Length[2]``) or end property (``EndBX``) changes one cell of the
    current table. Returns the line and the first edit that could not be
    applied. End properties are skipped only when no connection table exists.
    """
    effective: dict = {}
    error = None
    for key, value in line.items():
        if not isinstance(key, str):
            effective[key] = value
            continue
        indexed, end = _INDEXED.fullmatch(key), _END_PROPERTY.fullmatch(key)
        try:
            if indexed and _canonical(indexed[1]) in _TABLE_COLUMNS:
                _set_cell(effective, _canonical(indexed[1]), int(indexed[2]) - 1, value)
                continue
            if end:
                column = _canonical("connection" + end[2].casefold().removeprefix("connection"))
                # Without a connection table the end checks stay NOT_EVALUATED.
                if any("Connection" in [c.strip() for c in k.split(",")]
                       for k in effective if isinstance(k, str)):
                    _set_cell(effective, column, 0 if end[1] in "aA" else None, value)
                continue
        except ValueError as exc:
            error = error or f"Edit {key.strip()}: {exc}"
            continue
        name = (", ".join(_canonical(c) for c in key.split(",")) if "," in key
                else _canonical(key))
        effective.pop(name, None)
        effective[name] = value
    return effective, error


# Spellings of General UnitsSystem in this repository's OrcaFlex files
# (SI, User, US); OrcaFlex names are compared case-insensitively.
_UNITS_SYSTEMS = {"si": "SI", "us": "US", "user": "User"}


def _mapping_unit_selectors(model: dict) -> list:
    """UnitsSystem values in dictionary order (repeated keys already collapsed)."""
    return [
        value
        for section, general in model.items()
        if isinstance(section, str) and section.casefold() == "general"
        and isinstance(general, dict)
        for key, value in general.items()
        if isinstance(key, str) and key.casefold() == "unitssystem"
    ]


def validate_starting_shapes(
    model: dict, *, units_selectors: list | None = None,
) -> list[StartingShapeFinding]:
    """Inspect explicitly user-specified lines in a flat model mapping.

    PASS applies only to the named check. NOT_EVALUATED is never geometric
    acceptance. A complete acceptance also requires independent shape provenance
    and native statics, neither of which this offline screen establishes.

    Line data names are read case-insensitively and applied in mapping order:
    indexed edits (``Length[2]``, one-based) and end properties (``EndBX``)
    change one table cell. An edit outside the current table fails ``table``.
    ``BaseFile`` and ``includefile`` in any letter case defer geometry.

    ``units_selectors`` lists every General UnitsSystem value in source
    assignment order; a file reader supplies it because building a dict keeps
    a replaced key at its first position. The last value applies. Accepted
    values are the strings SI, US and User in any letter case; any other value
    (other text, null, numbers, booleans, collections) fails a ``units`` check
    and leaves geometry NOT_EVALUATED. Without a selector the screen also
    leaves geometry NOT_EVALUATED.
    """
    findings = []
    lines = model.get("Lines")
    if not isinstance(lines, list):
        return findings
    if units_selectors is None:
        units_selectors = _mapping_unit_selectors(model)
    selector = units_selectors[-1] if units_selectors else None
    units = (_UNITS_SYSTEMS.get(selector.casefold())
             if isinstance(selector, str) else None)
    unsupported = bool(units_selectors) and units is None
    unresolved = _has_dependencies(model)
    for index, line in enumerate(lines):
        if not isinstance(line, dict):
            continue
        line, edit_error = _effective_line(line)
        if line.get("StaticsStep1") != "User specified":
            continue
        name = str(line.get("Name", f"Lines[{index}]"))

        def add(check, status, message, actual=None, limit=None):
            findings.append(StartingShapeFinding(
                name, check, status, message, actual, limit,
            ))

        if unsupported:
            add("units", "FAIL", f"Unsupported General UnitsSystem {selector!r}; "
                "expected SI, US or User")
        if unresolved:
            add("table", "NOT_EVALUATED", "Unresolved BaseFile or include dependencies")
            continue
        if edit_error:
            add("table", "FAIL", f"Malformed line edit: {edit_error}")
            continue
        _validate_line(line, units == "SI", add)
    return findings


def _distance_roundoff(a, b, distance):
    """Bound binary64 input conversion and Euclidean-distance roundoff.

    Reserve one ulp per coordinate (at least the half-ulp conversion error).
    The norm is 1-Lipschitz, so the L1 sum bounds the change in distance.
    Two distance ulps cover distance evaluation, including subnormal rounding.
    This is a numerical allowance in metres, not an engineering tolerance.
    """
    return fsum(ulp(x) + ulp(y) for x, y in zip(a, b)) + 2 * ulp(distance)


def _comparison_status(actual, limit, roundoff):
    """Apply an inclusive limit with a bounded arithmetic allowance.

    Coarse coordinate precision cannot justify acceptance: if uncertainty
    reaches the engineering limit, defer an ambiguous result. A discrepancy
    beyond both the limit and the error bound still fails.
    """
    if not isfinite(actual) or actual > limit + roundoff:
        return "FAIL"
    if roundoff >= limit:
        return "NOT_EVALUATED"
    return "PASS"


def _length_status(length, length_roundoff, expected, expected_roundoff):
    """Compare in metres to avoid rounding a ratio at the inclusive limit."""
    difference = abs(length - expected)
    limit = ARC_LENGTH_RELATIVE_LIMIT * expected
    # Propagate section-input/sum error through both subtraction and limit
    # multiplication; include rounding of subtraction, product and the limit
    # constant. fsum callers reserve an ulp for each accumulated length.
    roundoff = fsum((length_roundoff, expected_roundoff,
                     ARC_LENGTH_RELATIVE_LIMIT * expected_roundoff,
                     expected * ulp(ARC_LENGTH_RELATIVE_LIMIT),
                     ulp(difference), ulp(limit)))
    return _comparison_status(difference, limit, roundoff)


def _validate_line(line, si, add):
    shape_columns = ("StartingShapeX", "StartingShapeY", "StartingShapeZ")
    try:
        rows = _table(line, shape_columns)
        if rows is None:
            # Partial shape headers must not masquerade as an absent table.
            partial = any(isinstance(k, str) and k.startswith("StartingShape")
                          for k in line)
            add("table", "FAIL", "Malformed starting-shape table" if partial
                else "Missing starting-shape table")
            return
        # Orcina, User specified starting shape: one position per node.
        # A nonempty line needs at least its two end nodes (topological count).
        if len(rows) < 2 or any(not _finite(row[c]) for row in rows for c in shape_columns):
            raise ValueError("At least two finite XYZ node positions are required")
    except ValueError as exc:
        add("table", "FAIL", f"Malformed starting-shape table: {exc}")
        return
    points = [tuple(row[c] for c in shape_columns) for row in rows]
    add("table", "PASS", "Finite XYZ node positions supplied")
    add("dimensions", "NOT_EVALUATED",
        "XYZ rows carry no source section-count or diameter provenance")
    if not si:
        for check in ("arc_length", "sections", "end_a", "end_b"):
            add(check, "NOT_EVALUATED", "Explicit SI units are required by this screen")
        return
    try:
        chords = [dist(a, b) for a, b in zip(points, points[1:])]
        if not all(isfinite(value) for value in chords):
            raise ValueError("Non-finite chord length")
        shape_length = fsum(chords)
    except (ValueError, OverflowError):
        add("arc_length", "FAIL", "Node differences exceed finite geometry range")
        return
    chord_roundoff = [_distance_roundoff(a, b, chord)
                      for a, b, chord in zip(points, points[1:], chords)]
    _validate_lengths(line, chords, chord_roundoff, shape_length, add)
    _validate_endpoints(line, points, add)


def _validate_lengths(line, chords, chord_roundoff, shape_length, add):
    if line.get("LengthAndEndOrientations", "Explicit") != "Explicit":
        for check in ("arc_length", "sections"):
            add(check, "NOT_EVALUATED", "Calculated section lengths are not resolved")
        return
    try:
        sections = _table(line, ("LineType", "Length"))
        if sections is None:
            raise LookupError("Explicit section lengths and line types are required")
        if not sections or any(not _finite(s["Length"]) or s["Length"] <= 0
                               or not isinstance(s["LineType"], str) or not s["LineType"]
                               for s in sections):
            raise ValueError("Sections require positive finite lengths and line type names")
        total = fsum(s["Length"] for s in sections)
    except LookupError as exc:
        for check in ("arc_length", "sections"):
            add(check, "NOT_EVALUATED", str(exc))
        return
    except (ValueError, OverflowError) as exc:
        add("sections", "FAIL", f"Malformed section table: {exc}")
        add("arc_length", "NOT_EVALUATED", "Valid section lengths are required")
        return
    # AQG r0 G0.6 relative mismatch = abs(Lshape - Lline) / Lline.
    error = abs(shape_length - total) / total
    status = _length_status(
        shape_length, fsum(chord_roundoff) + ulp(shape_length),
        total, fsum(ulp(s["Length"]) for s in sections) + ulp(total),
    )
    message = ("Coordinate precision is insufficient for the length limit"
               if status == "NOT_EVALUATED" else
               "Polyline length compared with owning line's unstretched section sum")
    add("arc_length", status, message, error, ARC_LENGTH_RELATIVE_LIMIT)

    # Orcina Structure: in each section a target length takes precedence over
    # NumberOfSegments. Rounding and automatic segmentation are deferred, but
    # an invalid active count in another section still fails.
    counts = [None if s.get("TargetSegmentLength") not in (None, "~")
              else s.get("NumberOfSegments") for s in sections]
    if any(n is not None and (not isinstance(n, int) or isinstance(n, bool) or n <= 0)
           for n in counts):
        add("sections", "FAIL", "Segment counts must be positive integers")
        return
    if any(n is None for n in counts):
        add("sections", "NOT_EVALUATED", "Explicit active segment counts are required")
        return
    # Consecutive sections share a boundary node: N nodes = sum(nsegments) + 1.
    # Compare chord counts instead, avoiding any tolerance on this exact count.
    if sum(counts) != len(chords):
        add("sections", "FAIL", "Node count differs from owning line's segmentation")
        return
    offset = 0
    unresolved_precision = False
    first_error = None
    for section, count in zip(sections, counts):
        section_length = fsum(chords[offset:offset + count])
        error = abs(section_length - section["Length"]) / section["Length"]
        status = _length_status(
            section_length, fsum(chord_roundoff[offset:offset + count]) + ulp(section_length),
            section["Length"], ulp(section["Length"]),
        )
        # A later overflow must take precedence over a finite mismatch:
        # only a finite geometry finding can be waived for a starting guess.
        if not isfinite(error):
            add("sections", "FAIL", "Section relative error exceeds finite range")
            return
        if status == "FAIL" and first_error is None:
            first_error = error
        unresolved_precision |= status == "NOT_EVALUATED"
        offset += count
    if first_error is not None:
        add("sections", "FAIL", "Section polyline length differs from owning section",
            first_error, ARC_LENGTH_RELATIVE_LIMIT)
    elif unresolved_precision:
        add("sections", "NOT_EVALUATED", "Coordinate precision is insufficient for the length limit")
    else:
        add("sections", "PASS", "Node count and each section polyline length agree")


def _validate_endpoints(line, points, add):
    columns = ("Connection", "ConnectionX", "ConnectionY", "ConnectionZ")
    try:
        connections = _table(line, columns)
        if connections is not None and len(connections) != 2:
            raise ValueError("Exactly two connection rows are required")
    except ValueError as exc:
        for check in ("end_a", "end_b"):
            add(check, "FAIL", f"Malformed connection table: {exc}")
        return
    for check, index in (("end_a", 0), ("end_b", -1)):
        if connections is None or connections[index]["Connection"] != "Fixed":
            # Orcina Object connections: anchored z is seabed-relative; child
            # coordinates are parent-relative. Free ends impose no restraint.
            add(check, "NOT_EVALUATED", "An explicit Fixed global connection is required")
            continue
        if connections[index].get("ConnectionzRelativeTo") not in (None, "~"):
            add(check, "NOT_EVALUATED", "Connection vertical reference is not resolved")
            continue
        target = tuple(connections[index][c] for c in columns[1:])
        if not all(_finite(v) for v in target):
            add(check, "FAIL", "Connection XYZ must be finite numeric coordinates")
            continue
        error = dist(points[index], target)
        status = _comparison_status(
            error, ENDPOINT_LIMIT_M,
            _distance_roundoff(points[index], target, error) + ulp(ENDPOINT_LIMIT_M),
        )
        message = ("Coordinate precision is insufficient for the endpoint limit"
                   if status == "NOT_EVALUATED" else
                   "Node distance from owning line's fixed end")
        add(check, status, message, error, ENDPOINT_LIMIT_M)
