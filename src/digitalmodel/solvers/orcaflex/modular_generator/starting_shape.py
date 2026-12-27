"""Adapt generated line tables to the shared AQG r0 G0.6 geometry screen.

Orcina's Line data, Structure and User specified starting shape:
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Structure.htm
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Userspecifiedstartingshape.htm
"""

from __future__ import annotations

import math
import sys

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


def _connections(line: dict) -> tuple[list[list], set[str], list[str]]:
    """Return offline end targets, attached ends and certification findings.

    Every end, Fixed, Free or attached, must name a target and carry finite
    XYZ: that is a data check and raises plain ValueError before any
    geometry finding is reported (second read of #6774).

    Fixed and Free ends must be global (no ConnectionzRelativeTo). Any other
    connection names an object, Anchored or another line. Orcina Object
    connections: anchored z is seabed-relative and child coordinates are
    parent-relative, so the shared screen reports such ends NOT_EVALUATED
    and this check skips their endpoint distance (#6614). The section and
    arc-length checks still run on every line.
    """
    rows = _table(line, _CONNECTIONS)
    if "ConnectionzRelativeTo" in line and "Connection" not in line:
        raise ValueError("ConnectionzRelativeTo requires parallel connection columns")
    if rows is not None and any(
        end + field in line for end in ("EndA", "EndB")
        for field in ("Connection", "X", "Y", "Z", "zRelativeTo")
    ):
        raise ValueError("ambiguous scalar and table connection data")
    if rows is None:
        rows = [
            {"Connection": line.get(end + "Connection"),
             **{"Connection" + axis: line.get(end + axis) for axis in "XYZ"},
             "ConnectionzRelativeTo": line.get(end + "zRelativeTo")}
            for end in ("EndA", "EndB")
        ]
    if len(rows) != 2:
        raise ValueError("expected two connection rows")
    for row in rows:
        name = row["Connection"]
        if not isinstance(name, str) or name.strip() in ("", "~"):
            raise ValueError("connection target must be a non-empty name")
        # The screen never reads attached XYZ and a Free end imposes no
        # restraint, so refuse NaN, null or text here for every end type.
        if not all(_finite(row[key]) for key in _CONNECTIONS[1:]):
            raise ValueError("connection XYZ must be finite numbers")
        reference = row.get("ConnectionzRelativeTo")
        if reference is not None and (not isinstance(reference, str) or not reference.strip()):
            raise ValueError("ConnectionzRelativeTo must be a non-empty name or null")
    targets, attached, uncertified = [], set(), []
    for check, row in zip(("end_a", "end_b"), rows):
        name = row["Connection"]
        xyz = [row[key] for key in _CONNECTIONS[1:]]
        if name not in ("Fixed", "Free"):
            attached.add(check)
            targets.append([name, *xyz])
            continue
        if row.get("ConnectionzRelativeTo") not in (None, "~"):
            # The screen reports this end NOT_EVALUATED; the finding is
            # raised only after every data check on the line has passed.
            # A non-Fixed probe name keeps its endpoint NOT_EVALUATED.
            uncertified.append("global connection position not established")
            attached.add(check)
            targets.append(["Free", *xyz])
            continue
        # Compare against the declared XYZ position even for an initially
        # free end. This target exists only in the offline distance check.
        targets.append(["Fixed", *xyz])
    return targets, attached, uncertified


def _segment_count(section: dict) -> int:
    target = section.get("TargetSegmentLength")
    if target not in (None, "~"):
        if not _finite(target) or target <= 0:
            raise ValueError("TargetSegmentLength must be positive and finite")
        # Orcina Structure: the target takes precedence over any inactive count.
        ratio = section["Length"] / target
        if not math.isfinite(ratio):
            raise ValueError("TargetSegmentLength gives a non-finite segment count")
        return max(1, math.floor(ratio + 0.5))
    count = section.get("NumberOfSegments")
    if type(count) is not int or count < 1:
        raise ValueError("expected a positive integer NumberOfSegments")
    return count


def check_starting_shape(line: dict) -> None:
    """Check SI geometry only. XYZ positions cannot certify diameter provenance.

    Data checks (tables, finite values, names, counts, overflow) all run
    before any StartingShapeNotCertified finding is raised, so a geometry
    finding never hides a data error on the same line.
    """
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
    if any(not isinstance(row["LineType"], str) or row["LineType"].strip() in ("", "~")
           for row in sections):
        raise ValueError("each section needs a line type name")
    if "LineType" not in line and ("NumberOfSegments" in line or "TargetSegmentLength" in line):
        raise ValueError("separate segment columns require parallel section columns")
    counts = [_segment_count(row) for row in sections]
    targets, attached, uncertified = _connections(line)
    probe = {
        "StaticsStep1": "User specified",
        ", ".join(_XYZ): [[row[key] for key in _XYZ] for row in points],
        ", ".join(_CONNECTIONS): targets,
    }
    if sum(counts) + 1 != len(points):
        uncertified.insert(0, "starting shape nodes disagree with section segmentation")
        # A mismatch prevents pairing segments with chords, but the total
        # length and its relative error must still be finite. Avoid expanding
        # counts, including integers too large to represent as floats.
        for row, n in zip(sections, counts):
            if n <= sys.float_info.max and row["Length"] / n == 0:
                raise ValueError("segment length underflows to zero")
        probe["LineType, Length"] = [[row["LineType"], row["Length"]] for row in sections]
        deferred = {"sections"}
    else:
        # Each generated segment is a single comparison interval. This also
        # catches compensating size errors within one section. Allocation is
        # bounded by the actual node count before the section table expands.
        probe["LineType, Length, NumberOfSegments"] = [
            [row["LineType"], row["Length"] / n, 1]
            for row, n in zip(sections, counts) for _ in range(n)
        ]
        deferred = set()
    model = {"General": {"UnitsSystem": "SI"}, "Lines": [probe]}
    labels = {"sections": "segment size", "arc_length": "arc length",
              "end_a": "EndA endpoint", "end_b": "EndB endpoint"}
    for finding in validate_starting_shapes(model):
        if finding.check == "dimensions" or finding.status == "PASS":
            continue
        if finding.status == "NOT_EVALUATED" and (
                finding.check in attached or finding.check in deferred):
            continue
        message = f"{labels.get(finding.check, finding.check)} {finding.status}: {finding.message}"
        # A finite measured value means the screen compared valid geometry.
        # Findings without one (overflow, malformed rows) are data errors:
        # raise at once, ahead of every collected geometry finding.
        if finding.actual is None or not math.isfinite(finding.actual):
            raise ValueError(message)
        uncertified.append(message)
    if uncertified:
        raise StartingShapeNotCertified(uncertified[0])
