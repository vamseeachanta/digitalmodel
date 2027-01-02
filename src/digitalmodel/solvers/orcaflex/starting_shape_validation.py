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
from numbers import Integral
from typing import Any, Iterable, Literal

from digitalmodel.common.validate import (
    finite, finite_values, in_range, non_negative, non_negative_values, positive,
)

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


# The modular generator checks a single unedited table and rejects competing
# encodings. Keep its raw-table reader separate from ordered file edits.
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


_SHAPE = ("StartingShapeX", "StartingShapeY", "StartingShapeZ")
_SECTIONS = ("LineType", "Length")
_SEGMENTATION = ("NumberOfSegments", "TargetSegmentLength")
_SECTION_COLUMNS = _SECTIONS + _SEGMENTATION
_CONNECTIONS = ("Connection", "ConnectionX", "ConnectionY", "ConnectionZ")
_OMITTED = object()
_OPTIONAL = {_SECTIONS: _SEGMENTATION, _CONNECTIONS: ("ConnectionzRelativeTo",)}


def _effective_rows(line: dict, required: tuple[str, ...]) -> list[dict] | None:
    """Read one-based integer cell maps for a shape, section or connection table.

    Required columns cover every row. Segment counts and targets may be
    sparse. A supplied vertical-reference array must match the connections.
    Cell values are checked by the geometry checks after all edits apply.
    """
    if required == _SECTIONS and "NumberOfSections" in line:
        size = line["NumberOfSections"]
        positive("NumberOfSections", size)
        if not isinstance(size, Integral):
            raise ValueError("Expected an integer section count")
        size = int(size)
    elif not any(c in line for c in required):
        return None
    else:
        size = len(line.get(required[0], {}))
    columns = required + tuple(c for c in _OPTIONAL.get(required, ()) if c in line)
    # Check completeness before iterating. A declared count alone must never
    # allocate an arbitrary number of default rows.
    for column in columns:
        cells = line.get(column)
        if not isinstance(cells, dict) or (column not in _SEGMENTATION and len(cells) != size):
            raise ValueError(f"Missing or inconsistent rows for {column}")
    rows = [{} for _ in range(size)]
    for column in columns:
        for index, cell in line[column].items():
            in_range(f"{column} row", index, 1, size)
            if not isinstance(index, Integral):
                raise ValueError(f"Expected an integer row for {column}")
            if cell is not _OMITTED:
                rows[int(index) - 1][column] = cell
    if any(c not in row for row in rows for c in required):
        raise ValueError("Table row is missing required columns")
    return rows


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
_TABLE_COLUMNS = {*_SHAPE, *_SECTIONS, *_SEGMENTATION, *_CONNECTIONS, "ConnectionzRelativeTo"}
_LINE_NAMES = {name.casefold(): name for name in (
    "Name", "StaticsStep1", "LengthAndEndOrientations", "NumberOfSections", *_TABLE_COLUMNS,
)}
_INDEXED = re.compile(r"([0-9]+)\s*\]", re.ASCII)
_END_PROPERTY = re.compile(r"end([ab])(connection|x|y|z|zrelativeto)", re.ASCII | re.IGNORECASE)


def _canonical(name: str) -> str:
    return _LINE_NAMES.get(name.strip().casefold(), name)


def _effective_line(assignments: Iterable[tuple[str, Any]]) -> tuple[dict, str | None]:
    """Replay string-keyed line data in order, copying only supplied cells.

    Combined rows and parallel columns are YAML lists. Indices are positive
    decimal row numbers. NumberOfSections accepts positive integer scalars.
    Replacing any section column sets the row count for all section columns.
    Newly added rows have no inferred values. Optional segment counts and
    targets can be set one row at a time. End properties edit the first or
    second cell of their column even if connection names arrive later.
    Connection names or coordinates establish rows for an omitted vertical
    reference column; before any of them, a reference holds rows 1 and 2. A final reference may be unset (null or "~"), a
    nonblank name or a finite real selector, checked at the fixed end.
    Geometry checks validate final active cells (finite XYZ, positive lengths
    and targets, positive integer counts), allowing later corrections.
    """
    line: dict = {}
    combined_shape = False
    parallel_shape = set()
    error = None
    for key, value in assignments:
        if not isinstance(key, str):
            continue
        key = key.strip()
        name, bracket, suffix = key.partition("[")
        column = _canonical(name)
        end = _END_PROPERTY.fullmatch(key)
        section_count = None
        try:
            if end or (bracket and column in _TABLE_COLUMNS):
                if end:
                    column = _canonical("connection" + end[2].casefold().removeprefix("connection"))
                    row = 1 if end[1].casefold() == "a" else 2
                else:
                    match = _INDEXED.fullmatch(suffix.strip())
                    if not match:
                        raise ValueError("Expected a one-based row index")
                    row = int(match[1])
                if column == "ConnectionzRelativeTo" and column not in line:
                    # Coordinates can precede names. Never pad an explicit array.
                    # Before any connection column, hold both ends of the line
                    # (a later connection table leaves this column in place).
                    rows = {i for field in _CONNECTIONS for i in line.get(field, ())}
                    line[column] = dict.fromkeys(rows or (1, 2), _OMITTED)
                if end and column not in line and "Connection" not in line:
                    continue
                size = (line.get("NumberOfSections", 0) if column in _SECTION_COLUMNS
                        else len(line.get(column, {})))
                if not 1 <= row <= size:
                    raise ValueError(f"{column} row {row} is outside the table")
                line.setdefault(column, {})[row] = value
            elif column == "NumberOfSections":
                positive(column, value)
                if not isinstance(value, Integral):
                    raise ValueError("Expected an integer section count")
                section_count = int(value)
            elif column in _TABLE_COLUMNS:
                if not isinstance(value, list):
                    raise ValueError("Expected a column array")
                if column in _SHAPE:
                    parallel_shape.add(column)
                if column in _SECTION_COLUMNS:
                    section_count = len(value)
                line[column] = dict(enumerate(value, 1))
            elif "," in key:
                columns = [_canonical(c) for c in key.split(",")]
                if not _TABLE_COLUMNS.intersection(columns):
                    continue
                if len(set(columns)) != len(columns) or not isinstance(value, list):
                    raise ValueError("Invalid table header or rows")
                if any(not isinstance(r, list) or len(r) > len(columns) for r in value):
                    raise ValueError("Invalid table row")
                if set(_SHAPE).issubset(columns):
                    combined_shape = True
                if any(field in _SECTION_COLUMNS for field in columns):
                    section_count = len(value)
                for j, field in enumerate(columns):
                    if field in _TABLE_COLUMNS:
                        # Optional trailing fields may be absent on individual rows.
                        line[field] = {i: r[j] if j < len(r) else _OMITTED
                                       for i, r in enumerate(value, 1)}
            elif column in _LINE_NAMES.values():
                line[column] = value
            if section_count is not None:
                line["NumberOfSections"] = section_count
                # Orcina, Text data files, Examples of setting data: all
                # section columns share the NumberOfSections row count.
                for field in _SECTION_COLUMNS:
                    if field in line and max(line[field], default=0) > section_count:
                        line[field] = {i: cell for i, cell in line[field].items()
                                       if i <= section_count}
        except (TypeError, ValueError) as exc:
            error = error or f"Edit {key}: {exc}"
    # Keep the existing rejection of two complete XYZ encodings. Individual
    # column edits are unambiguous and update the combined table above.
    if combined_shape and parallel_shape == set(_SHAPE):
        error = error or "Ambiguous duplicate starting-shape tables"
    return line, error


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
    model: dict, *, units_selectors: list | None = None, line_assignments: list | None = None,
) -> list[StartingShapeFinding]:
    """Inspect explicitly user-specified lines in a flat model mapping.

    PASS applies only to the named check. NOT_EVALUATED is never geometric
    acceptance. A complete acceptance also requires independent shape provenance
    and native statics, neither of which this offline screen establishes.

    A file reader supplies a list of key/value pairs per line in
    ``line_assignments`` to retain repeated keys. Otherwise the Lines list
    contains mappings and only their iteration order is available.
    Line data names are read case-insensitively and applied in order:
    indexed edits (``Length[2]``, one-based) and end properties (``EndBX``)
    change one table cell. Whole columns replace earlier values by name.
    End properties apply as soon as their column exists. A vertical reference
    can use a row established by any connection name or coordinate column.
    A null or tilde reference leaves a fixed end global. Other valid
    references defer comparison of that end only. Two complete XYZ
    encodings remain ambiguous. NumberOfSections and whole section columns
    resize all section columns. Invalid or deleted row indices fail ``table``.
    XYZ cells must be finite real scalars. Explicit lengths must be positive
    YAML numbers, counts positive integers and active target lengths positive
    finite scalars. Counts and targets can be omitted per row. A missing,
    null or tilde target selects the explicit count when available.
    A target determines the nearest positive segment count. Both choices
    remain possible within one ulp of a tie. Sections share boundary nodes.
    A contradiction fails even with automatic or missing counts. Only fully
    explicit segmentation can earn a sections PASS.
    ``BaseFile`` and ``includefile`` in any letter case, in the model or in
    any retained line assignment, defer geometry.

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
    if line_assignments is None:
        line_assignments = [line.items() for line in lines if isinstance(line, dict)]
    line_assignments = [list(assignments) for assignments in line_assignments]
    # A repeated section can replace a line in the collapsed mapping, so
    # also read the retained assignments of every line.
    unresolved = _has_dependencies(model) or any(
        _has_dependencies(dict(pair for pair in assignments if isinstance(pair[0], str)))
        or _has_dependencies([value for _, value in assignments])
        for assignments in line_assignments
    )
    for index, assignments in enumerate(line_assignments):
        line, edit_error = _effective_line(assignments)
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
    """Require at least two XYZ rows of finite YAML numeric scalars."""
    shape_columns = _SHAPE
    try:
        rows = _effective_rows(line, shape_columns)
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
        points = [tuple(finite(c, row[c]) for c in shape_columns) for row in rows]
    except (TypeError, ValueError) as exc:
        add("table", "FAIL", f"Malformed starting-shape table: {exc}")
        return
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
    """Check an effective line and report findings through the add callback.

    Chord lengths and their roundoff bounds are matching nonempty vectors
    of finite nonnegative metres. The polyline total is finite and nonnegative.
    Explicit sections require line type names, positive finite YAML lengths,
    and positive finite targets or positive integer active counts when given.
    Null and "~" targets select the count. An omitted count permits any
    positive number of chords that satisfies the section length and leaves
    a feasible split for the remaining sections. The input line contains
    one-based effective columns.
    """
    chords = non_negative_values("chords", chords)
    chord_roundoff = non_negative_values("chord_roundoff", chord_roundoff)
    shape_length = non_negative("shape_length", shape_length)
    if chords.ndim != 1 or not chords.size or chords.shape != chord_roundoff.shape:
        raise ValueError("Expected one roundoff bound per chord and at least one chord")
    if line.get("LengthAndEndOrientations", "Explicit") != "Explicit":
        for check in ("arc_length", "sections"):
            add(check, "NOT_EVALUATED", "Calculated section lengths are not resolved")
        return
    try:
        sections = _effective_rows(line, _SECTIONS)
        if sections is None:
            raise LookupError("Explicit section lengths and line types are required")
        if not sections or any(not isinstance(s["Length"], (int, float))
                               or not isinstance(s["LineType"], str) or not s["LineType"]
                               for s in sections):
            raise ValueError("Sections require positive finite lengths and line type names")
        for section in sections:
            section["Length"] = positive("Length", section["Length"])
        total = fsum(s["Length"] for s in sections)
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
        total, fsum(ulp(s["Length"]) for s in sections) + ulp(total),
    )
    message = ("Coordinate precision is insufficient for the length limit"
               if status == "NOT_EVALUATED" else
               "Polyline length compared with owning line's unstretched section sum")
    add("arc_length", status, message, error, ARC_LENGTH_RELATIVE_LIMIT)

    # Orcina Structure: a target overrides the count in its own row.
    # Nearest-integer rounding is specified, but the tie rule is not.
    bounds = []
    try:
        for section in sections:
            target = section.get("TargetSegmentLength")
            if target is not None and not (isinstance(target, str) and target == "~"):
                target = positive("TargetSegmentLength", target)
                ratio = finite("Length / TargetSegmentLength", section["Length"] / target)
                whole = int(ratio)
                fraction = ratio - whole
                # Allow one ulp for a decimal tie such as 0.3 / 0.2.
                low = max(1, whole + (fraction > 0.5 + ulp(ratio)))
                high = max(1, whole + (fraction >= 0.5 - ulp(ratio)))
                bounds.append((low, high, "target"))
            elif "NumberOfSegments" in section:
                count = section["NumberOfSegments"]
                positive("NumberOfSegments", count)
                if not isinstance(count, Integral):
                    raise ValueError("Segment counts must be positive integers")
                bounds.append((int(count), int(count), "explicit"))
            else:
                bounds.append((1, len(chords), "missing"))
    except (TypeError, ValueError) as exc:
        add("sections", "FAIL", str(exc))
        return

    minimum = sum(low for low, _, _ in bounds)
    maximum = sum(high for _, high, _ in bounds)
    if not minimum <= len(chords) <= maximum:
        add("sections", "FAIL", "Node count differs from owning line's segmentation")
        return

    # Only a reachable end node can start the next section. Reserve enough
    # chords for the remaining rows, including any fixed span at end B.
    starts = {0}
    unresolved_precision = False
    first_error = {}
    for section, (low, high, source) in zip(sections, bounds):
        minimum -= low
        maximum -= high
        earliest = len(chords) - maximum
        latest = len(chords) - minimum
        ends = set()
        best_error = float("inf")
        expected = section["Length"]
        for begin in starts:
            for end in range(max(begin + low, earliest), min(begin + high, latest) + 1):
                span = slice(begin, end)
                length = fsum(chords[span])
                error = abs(length - expected) / expected
                status = _length_status(
                    length, fsum(chord_roundoff[span]) + ulp(length), expected, ulp(expected),
                )
                if status == "FAIL" or not isfinite(error):
                    best_error = min(best_error, error)
                else:
                    ends.add(end)
                    unresolved_precision |= status == "NOT_EVALUATED"
        if not ends:
            if not isfinite(best_error):
                add("sections", "FAIL", "Section relative error exceeds finite range")
                return
            first_error.setdefault(source, best_error)
            # No placement survives. Only a fixed suffix can still provide
            # independent diagnostics (explicit discrepancies or overflow).
            if earliest != latest:
                break
            starts = {latest}
        else:
            starts = ends

    if first_error:
        # Keep the explicit discrepancy when a target span also fails.
        error = first_error.get("explicit", next(iter(first_error.values())))
        add("sections", "FAIL", "Section polyline length differs from owning section",
            error, ARC_LENGTH_RELATIVE_LIMIT)
    elif any(source != "explicit" for _, _, source in bounds):
        add("sections", "NOT_EVALUATED", "Explicit active segment counts are required")
    elif unresolved_precision:
        add("sections", "NOT_EVALUATED", "Coordinate precision is insufficient for the length limit")
    else:
        add("sections", "PASS", "Node count and each section polyline length agree")


def _validate_endpoints(line, points, add):
    """Compare two effective connections with the first and last XYZ nodes.

    Global fixed ends require finite XYZ triples in metres. Null and "~"
    leave the reference unset. Nonblank names and finite numeric selectors
    are unresolved by this screen. Report each end through the add callback.
    """
    columns = _CONNECTIONS
    try:
        connections = _effective_rows(line, columns)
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
        reference = connections[index].get("ConnectionzRelativeTo")
        if reference is not None and not (isinstance(reference, str) and reference == "~"):
            try:
                if isinstance(reference, str):
                    if not reference.strip():
                        raise ValueError("Empty vertical reference")
                else:
                    finite("ConnectionzRelativeTo", reference)
            except (TypeError, ValueError):
                add(check, "FAIL", "Invalid connection vertical reference")
                continue
            add(check, "NOT_EVALUATED", "Connection vertical reference is not resolved")
            continue
        try:
            point = finite_values("endpoint", points[index])
            if point.shape != (3,):
                raise ValueError("Expected an XYZ triple")
            target = tuple(finite(c, connections[index][c]) for c in columns[1:])
        except (TypeError, ValueError):
            add(check, "FAIL", "Connection XYZ must be finite numeric coordinates")
            continue
        error = dist(point, target)
        status = _comparison_status(
            error, ENDPOINT_LIMIT_M,
            _distance_roundoff(point, target, error) + ulp(ENDPOINT_LIMIT_M),
        )
        message = ("Coordinate precision is insufficient for the endpoint limit"
                   if status == "NOT_EVALUATED" else
                   "Node distance from owning line's fixed end")
        add(check, status, message, error, ENDPOINT_LIMIT_M)
