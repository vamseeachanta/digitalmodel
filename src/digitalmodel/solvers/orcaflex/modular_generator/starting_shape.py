"""Adapt generated line tables to the shared AQG r0 G0.6 geometry screen.

Orcina's Line data, Structure and User specified starting shape:
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Structure.htm
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Userspecifiedstartingshape.htm
"""

from __future__ import annotations

import math

from ..starting_shape_validation import _finite, _table, validate_starting_shapes

_XYZ = ("StartingShapeX", "StartingShapeY", "StartingShapeZ")
_CONNECTIONS = ("Connection", "ConnectionX", "ConnectionY", "ConnectionZ")


class StartingShapeNotCertified(ValueError):
    """Valid finite SI data whose geometry the offline screen does not certify.

    Only this subclass may be downgraded for a named starting-guess line:
    native full statics starts from the given nodes and finds equilibrium.
    Missing or malformed tables, non-finite values and section errors raise
    plain ValueError and block every line, named or not (#6616 follow-up).
    """


def _connections(line: dict) -> tuple[list[list], set[str]]:
    """Return offline end targets and the ends attached to another object.

    Fixed and Free ends must be global (no ConnectionzRelativeTo). Any other
    connection names an object, Anchored or another line. Orcina Object
    connections: anchored z is seabed-relative and child coordinates are
    parent-relative, so the shared screen reports such ends NOT_EVALUATED
    and this check skips their endpoint distance (#6614). The section and
    arc-length checks still run on every line.
    """
    rows = _table(line, _CONNECTIONS)
    if rows is None:
        rows = [
            {"Connection": line.get(end + "Connection"),
             **{"Connection" + axis: line.get(end + axis) for axis in "XYZ"},
             "ConnectionzRelativeTo": line.get(end + "zRelativeTo")}
            for end in ("EndA", "EndB")
        ]
    if len(rows) != 2:
        raise ValueError("expected two connection rows")
    targets, attached = [], set()
    for check, row in zip(("end_a", "end_b"), rows):
        name = row["Connection"]
        if not isinstance(name, str) or name.strip() in ("", "~"):
            raise ValueError("connection target must be a non-empty name")
        if name not in ("Fixed", "Free"):
            # The screen never reads attached XYZ, so refuse NaN, null or
            # text here, as a Fixed end with the same value is refused.
            if not all(_finite(row[key]) for key in _CONNECTIONS[1:]):
                raise ValueError("connection XYZ must be finite numbers")
            attached.add(check)
            targets.append([name, *(row[key] for key in _CONNECTIONS[1:])])
            continue
        if row.get("ConnectionzRelativeTo") not in (None, "~"):
            raise StartingShapeNotCertified("global connection position not established")
        # Compare against the declared XYZ position even for an initially
        # free end. This target exists only in the offline distance check.
        targets.append(["Fixed", *(row[key] for key in _CONNECTIONS[1:])])
    return targets, attached


def _segment_count(section: dict) -> int:
    target = section.get("TargetSegmentLength")
    if target not in (None, "~"):
        if not _finite(target) or target <= 0:
            raise ValueError("TargetSegmentLength must be positive and finite")
        # Orcina Structure: the target takes precedence over any inactive count.
        return max(1, math.floor(section["Length"] / target + 0.5))
    count = section.get("NumberOfSegments")
    if type(count) is not int or count < 1:
        raise ValueError("expected a positive integer NumberOfSegments")
    return count


def check_starting_shape(line: dict) -> None:
    """Check SI geometry only. XYZ positions cannot certify diameter provenance."""
    points = _table(line, _XYZ)
    if points is None:
        raise ValueError("missing user-specified starting shape table")
    if not points or any(not _finite(row[key]) for row in points for key in _XYZ):
        raise ValueError("expected finite starting shape XYZ coordinates")
    sections = _table(line, ("LineType", "Length"))
    if not sections:
        raise ValueError("missing section table")
    count = line.get("NumberOfSections", len(sections))
    if type(count) is not int or count != len(sections):
        raise ValueError("section count mismatch")
    if line.get("LengthAndEndOrientations", "Explicit") != "Explicit":
        raise ValueError("explicit section lengths required")
    if any(not _finite(row["Length"]) or row["Length"] <= 0 for row in sections):
        raise ValueError("expected positive finite section lengths")
    counts = [_segment_count(row) for row in sections]
    if sum(counts) + 1 != len(points):
        raise StartingShapeNotCertified("starting shape nodes disagree with section segmentation")

    # Each generated segment is a single comparison interval. This also
    # catches compensating size errors within one section. Bound allocation
    # by the actual node count before expanding the section table.
    intervals = [
        [row["LineType"], row["Length"] / n, 1]
        for row, n in zip(sections, counts) for _ in range(n)
    ]
    targets, attached = _connections(line)
    probe = {
        "StaticsStep1": "User specified",
        ", ".join(_XYZ): [[row[key] for key in _XYZ] for row in points],
        ", ".join(_CONNECTIONS): targets,
        "LineType, Length, NumberOfSegments": intervals,
    }
    model = {"General": {"UnitsSystem": "SI"}, "Lines": [probe]}
    labels = {"sections": "segment size", "arc_length": "arc length",
              "end_a": "EndA endpoint", "end_b": "EndB endpoint"}
    for finding in validate_starting_shapes(model):
        if finding.check == "dimensions" or finding.status == "PASS":
            continue
        if finding.check in attached and finding.status == "NOT_EVALUATED":
            continue
        label = labels.get(finding.check, finding.check)
        # A finite measured value means the screen compared valid geometry.
        # Findings without one (overflow, malformed rows, a non-finite Fixed
        # end) are data errors and stay blocking.
        measured = finding.actual is not None and math.isfinite(finding.actual)
        error = StartingShapeNotCertified if measured else ValueError
        raise error(f"{label} {finding.status}: {finding.message}")
