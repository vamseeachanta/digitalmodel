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
from collections import defaultdict
from dataclasses import dataclass
from math import dist, fsum, isfinite, ulp
from numbers import Integral
from typing import Any, Literal

from digitalmodel.common.validate import finite, in_range, positive

# AQG r0 section 4 G0.6, C06 in solvers/orcaflex/docs/agent-pack.md:
ARC_LENGTH_RELATIVE_LIMIT = 0.001  # 0.1 percent expressed as a fraction.
ENDPOINT_LIMIT_M = 0.01  # Endpoint distance, metres; inclusive.

_SHAPE = ("StartingShapeX", "StartingShapeY", "StartingShapeZ")
_SECTIONS = ("LineType", "Length")
_CONNECTIONS = ("Connection", "ConnectionX", "ConnectionY", "ConnectionZ")
_OPTIONAL = {
    _SECTIONS: ("NumberOfSegments", "TargetSegmentLength"),
    _CONNECTIONS: ("ConnectionzRelativeTo",),
}
_END_COLUMNS = (*_CONNECTIONS, *_OPTIONAL[_CONNECTIONS])
_END_PROPERTIES = {
    f"End{end}{suffix}".casefold(): (column, row)
    for row, end in enumerate("AB", start=1)
    for suffix, column in zip(("Connection", "X", "Y", "Z", "zRelativeTo"), _END_COLUMNS)
}
_GEOMETRY_KEYS = {key.casefold(): key for key in (
    "StaticsStep1", "LengthAndEndOrientations", "NumberOfSections",
    *_SHAPE, *_SECTIONS, *_CONNECTIONS,
    *_OPTIONAL[_SECTIONS], *_OPTIONAL[_CONNECTIONS],
)}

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
        for column in _OPTIONAL.get(required, ()):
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
    """Search decoded YAML mappings and lists for dependency keys in any case.

    Scalars are leaves. The optional set tracks visited containers by identity.
    """
    seen = set() if seen is None else seen
    if not isinstance(value, (dict, list)) or id(value) in seen:
        return False
    seen.add(id(value))
    if isinstance(value, dict):
        if any(isinstance(key, str) and key.casefold() in {"basefile", "includefile"}
               for key in value):
            return True
        value = value.values()
    return any(_has_dependencies(item, seen) for item in value)


def validate_starting_shapes(model: dict) -> list[StartingShapeFinding]:
    """Inspect explicitly user-specified lines in a flat model mapping.

    Lines are mappings with parallel arrays or combined table headers.
    XYZ values must be finite reals, lengths positive and explicit counts
    positive integers. Missing XYZ tables fail even with indexed edits.
    Overlapping headers, end properties and table resizing defer dependent
    comparisons. A decoded mapping cannot recover every assignment.
    PASS applies only to the named check. NOT_EVALUATED is never geometric
    acceptance. A complete acceptance also requires independent shape provenance
    and native statics, neither of which this offline screen establishes.
    """
    findings = []
    lines = model.get("Lines")
    if not isinstance(lines, list):
        return findings
    general = model.get("General")
    si = isinstance(general, dict) and general.get("UnitsSystem") == "SI"
    unresolved = _has_dependencies(model)
    for index, line in enumerate(lines):
        if not isinstance(line, dict) or not any(
            isinstance(key, str) and key.casefold() == "staticsstep1"
            and isinstance(value, str) and value == "User specified"
            for key, value in line.items()
        ):
            continue
        name = str(line.get("Name", f"Lines[{index}]"))

        def add(check, status, message, actual=None, limit=None):
            findings.append(StartingShapeFinding(
                name, check, status, message, actual, limit,
            ))

        if unresolved:
            add("table", "NOT_EVALUATED", "Unresolved BaseFile or include dependencies")
            continue
        _validate_line(line, si, add)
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


def _validate_line(source, si, add):
    """Screen a decoded line mapping, boolean SI flag and finding callback.

    Coordinates are finite reals. Section lengths and active targets are
    positive reals, counts and one-based row indices are positive integers.
    An edit identifies dependencies, never a replacement table.
    """
    line = {}
    assignments = defaultdict(list)
    edits = defaultdict(list)
    for key, rows in source.items():
        if not isinstance(key, str):
            continue
        if end := _END_PROPERTIES.get(key.strip().casefold()):
            column, row = end
            edits[column].append((row, rows))
            continue
        names = key.split(",")
        columns = []
        for i, part in enumerate(names):
            raw, bracket, suffix = part.strip().partition("[")
            raw = raw.strip()
            column = _GEOMETRY_KEYS.get(raw.casefold(), raw)
            columns.append(column)
            if raw.casefold() not in _GEOMETRY_KEYS:
                continue
            if bracket:
                # Orcina, Text data files, Examples of setting data: [i]
                # changes one row. Keep it out of the complete table.
                try:
                    row = int(suffix[:-1]) if re.fullmatch(r"[0-9]+\]", suffix) else 0
                except ValueError:
                    row = 0
                edits[column].append((row, rows))
                continue
            values = rows
            if len(names) > 1 and isinstance(rows, list):
                values = [row[i] if isinstance(row, list) and i < len(row) else None
                          for row in rows]
            assignments[column].append(values)
        if "[" not in key and (len(columns) > 1 or columns[0] not in _OPTIONAL[_SECTIONS]):
            line[", ".join(columns)] = rows

    # A partial header can repeat a column without repeating the YAML key.
    # Check every competing cell, but never infer which assignment wins.
    # Segmentation has its own precedence and agreement checks below.
    ambiguous = {c for c, values in assignments.items()
                 if len(values) > 1 and c not in _OPTIONAL[_SECTIONS]}
    for column in ambiguous.intersection((*_SHAPE, *_END_COLUMNS, "Length")):
        for values in assignments[column]:
            if not isinstance(values, list) or not values:
                values = [None]
            edits[column].extend(enumerate(values, start=1))

    try:
        rows = _table(line, _SHAPE)
        if rows is None:
            # Partial shape headers must not masquerade as an absent table.
            partial = any(isinstance(k, str) and k.startswith("StartingShape")
                          for k in line)
            add("table", "FAIL", "Malformed starting-shape table" if partial
                else "Missing starting-shape table")
            return
        # Orcina, User specified starting shape: one position per node.
        # A nonempty line needs at least its two end nodes (topological count).
        if len(rows) < 2:
            raise ValueError("At least two finite XYZ node positions are required")
        points = [tuple(finite(c, row[c]) for c in _SHAPE) for row in rows]
        edited_nodes = set()
        for column in _SHAPE:
            for row, value in edits.get(column, ()):
                in_range("Starting-shape row", row, 1, len(points))
                finite(column, value)
                edited_nodes.add(row)
    except (TypeError, ValueError) as exc:
        add("table", "FAIL", f"Malformed starting-shape table: {exc}")
        return
    blocked = ambiguous.intersection((*_SHAPE, "StaticsStep1"))
    edited = blocked.union(edits.keys() & _SHAPE)
    if edited:
        add("table", "NOT_EVALUATED", f"Ambiguous assignments for {', '.join(sorted(edited))}")
    else:
        add("table", "PASS", "Finite XYZ node positions supplied")
    add("dimensions", "NOT_EVALUATED",
        "XYZ rows carry no source section-count or diameter provenance")
    if not si:
        for check in ("arc_length", "sections", "end_a", "end_b"):
            add(check, "NOT_EVALUATED", "Explicit SI units are required by this screen")
        return
    # An interior node affects the polyline but neither end. A whole
    # column edit can affect every row, regardless of its capitalization.
    if blocked or ambiguous.intersection(_END_COLUMNS):
        edited_nodes.update((1, len(points)))
    _validate_endpoints(line, points, edited_nodes, edits, add)

    if edited or ambiguous.intersection(("LengthAndEndOrientations", "NumberOfSections")):
        for check in ("arc_length", "sections"):
            add(check, "NOT_EVALUATED", "Ambiguous shape or section lengths")
        return
    segments = {c: assignments[c] for c in _OPTIONAL[_SECTIONS]}
    _validate_lengths(line, points, segments, edits, add)


def _validate_lengths(line, points, segments, edits, add):
    """Compare finite SI nodes with positive section lengths in a line mapping.

    Section count and active segment counts are positive integers. Segment
    columns match the section rows. Targets are positive reals or the literal
    default marker. Unknown segmentation only prevents the section check.
    """
    if line.get("LengthAndEndOrientations", "Explicit") != "Explicit":
        for check in ("arc_length", "sections"):
            add(check, "NOT_EVALUATED", "Calculated section lengths are not resolved")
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
    try:
        if "NumberOfSections" in line:
            count = line["NumberOfSections"]
            positive("NumberOfSections", count)
            if not isinstance(count, Integral):
                raise ValueError("Section count must be a positive integer")
        if "Length" in edits:
            for row, value in edits["Length"]:
                positive("Section row", row)
                positive("Length", value)
            raise LookupError("Edited section lengths are not resolved")
        sections = _table(line, _SECTIONS)
        if sections is None:
            raise LookupError("Explicit section lengths and line types are required")
        if line.get("NumberOfSections", len(sections)) != len(sections):
            raise LookupError("Resized section table is not resolved")
        if not sections or any(not isinstance(s["LineType"], str) or not s["LineType"].strip()
                               for s in sections):
            raise ValueError("Sections require line type names")
        lengths = [positive("Length", s["Length"]) for s in sections]
        total = fsum(lengths)
    except LookupError as exc:
        for check in ("arc_length", "sections"):
            add(check, "NOT_EVALUATED", str(exc))
        return
    except (TypeError, ValueError, OverflowError) as exc:
        add("sections", "FAIL", f"Malformed section table: {exc}")
        add("arc_length", "NOT_EVALUATED", "Valid section lengths are required")
        return
    # AQG r0 G0.6 relative mismatch = abs(Lshape - Lline) / Lline.
    error = abs(shape_length - total) / total
    status = _length_status(
        shape_length, fsum(chord_roundoff) + ulp(shape_length),
        total, fsum(ulp(length) for length in lengths) + ulp(total),
    )
    message = ("Coordinate precision is insufficient for the length limit"
               if status == "NOT_EVALUATED" else
               "Polyline length compared with owning line's unstretched section sum")
    add("arc_length", status, message, error, ARC_LENGTH_RELATIVE_LIMIT)

    # Orcina Structure: target length takes precedence over NumberOfSegments.
    # Rounding and automatic segmentation are deliberately deferred.
    try:
        if any(not isinstance(values, list) or len(values) != len(sections)
               for columns in segments.values() for values in columns):
            raise ValueError("Segmentation columns must match the section count")
        # Validate indexed cells with the same rules as complete columns.
        for column in edits.keys() & segments.keys():
            for row, value in edits[column]:
                in_range("Section row", row, 1, len(sections))
                segments[column].append([value])
        targets = [positive("TargetSegmentLength", value)
                   for values in segments["TargetSegmentLength"] for value in values
                   if not (isinstance(value, str) and value == "~")]
        if targets:
            add("sections", "NOT_EVALUATED", "Target-based segmentation is not resolved")
            return
        assignments = set()
        for values in segments["NumberOfSegments"]:
            for n in values:
                positive("NumberOfSegments", n)
                if not isinstance(n, Integral):
                    raise ValueError("Segment counts must be positive integers")
            assignments.add(tuple(int(n) for n in values))
    except (TypeError, ValueError) as exc:
        add("sections", "FAIL", f"Malformed segmentation: {exc}")
        return
    if edits.keys() & segments.keys():
        add("sections", "NOT_EVALUATED", "Indexed segmentation is not resolved")
        return
    if len(assignments) != 1:
        add("sections", "NOT_EVALUATED", "Missing or conflicting segment counts")
        return
    counts, = assignments
    # Consecutive sections share a boundary node: N nodes = sum(nsegments) + 1.
    # Compare chord counts instead, avoiding any tolerance on this exact count.
    if sum(counts) != len(chords):
        add("sections", "FAIL", "Node count differs from owning line's segmentation")
        return
    offset = 0
    unresolved_precision = False
    first_error = None
    for length, count in zip(lengths, counts):
        section_length = fsum(chords[offset:offset + count])
        error = abs(section_length - length) / length
        status = _length_status(
            section_length, fsum(chord_roundoff[offset:offset + count]) + ulp(section_length),
            length, ulp(length),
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


def _validate_endpoints(line, points, edited_nodes, edits, add):
    """Compare finite SI XYZ nodes and fixed targets in a decoded line.

    Node and connection edits use one-based row numbers. Individual end
    coordinates must be finite even when their precedence is unresolved.
    """
    try:
        end_edits = {1: [], 2: []}
        for column in _END_COLUMNS:
            for row, value in edits.get(column, ()):
                in_range("Connection row", row, 1, 2)
                end_edits[row].append((column, value))
        connections = _table(line, _CONNECTIONS)
        if connections is not None and len(connections) != 2:
            raise ValueError("Exactly two connection rows are required")
    except ValueError as exc:
        for check in ("end_a", "end_b"):
            add(check, "FAIL", f"Malformed connection table: {exc}")
        return
    for row, check, index, node in ((1, "end_a", 0, 1), (2, "end_b", -1, len(points))):
        try:
            for column, value in end_edits[row]:
                if column in _CONNECTIONS[1:]:
                    finite(column, value)
        except (TypeError, ValueError):
            add(check, "FAIL", "Connection edit requires a finite coordinate")
            continue
        if end_edits[row] or node in edited_nodes:
            add(check, "NOT_EVALUATED", "Node or connection edit at this end")
            continue
        if connections is None or connections[index]["Connection"] != "Fixed":
            # Orcina Object connections: anchored z is seabed-relative; child
            # coordinates are parent-relative. Free ends impose no restraint.
            add(check, "NOT_EVALUATED", "An explicit Fixed global connection is required")
            continue
        if connections[index].get("ConnectionzRelativeTo") not in (None, "~"):
            add(check, "NOT_EVALUATED", "Connection vertical reference is not resolved")
            continue
        try:
            target = tuple(finite(c, connections[index][c]) for c in _CONNECTIONS[1:])
        except (TypeError, ValueError):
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
