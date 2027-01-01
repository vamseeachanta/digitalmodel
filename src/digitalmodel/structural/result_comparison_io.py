# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Read stored solver results into comparison tables and write the report.

The readers take results that already exist: a ``FrameResult`` from the 2D frame
solver, or the dictionaries returned by ``CalculiXResultParser``. No solver is
imported or started. The caller maps solver node, set and member numbers to the
shared identifiers, because only the caller knows which points are the same.

No unit or axis conversion is done. State the units and frame the results are in;
``ResultComparison`` refuses to compare results whose units or frames differ.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from numbers import Integral
from typing import Any

import numpy as np

from digitalmodel.structural.result_comparison import (
    ComparisonReport,
    ResultKey,
    ResultValue,
    _UNITS,
    _finite,
    _text,
)

Table = dict[ResultKey, ResultValue]

_AXES = ("x", "y", "z")


def _solver_number(number: int) -> int:
    # True and 1 compare equal as dictionary keys.
    if isinstance(number, (bool, np.timedelta64)) or not isinstance(number, Integral):
        raise ValueError("solver node and member numbers must be integers")
    return int(number)


def _unique(mapping: Mapping[Any, str], label: str) -> None:
    if not mapping:
        raise ValueError(f"{label} must not be empty")
    if len(set(mapping.values())) != len(mapping):
        raise ValueError(f"{label} maps two entries to one identifier")


def _axes(axes: Sequence[str]) -> tuple[str, ...]:
    chosen = tuple(axes)
    if not chosen or len(set(chosen)) != len(chosen) or not set(chosen) <= set(_AXES):
        raise ValueError("axes must be distinct and taken from x, y and z")
    return chosen


def frame_tables(
    result: Any,
    *,
    solver_nodes: Sequence[int],
    nodes: Mapping[int, str],
    members: Mapping[int, str] | None = None,
    force_unit: str,
    length_unit: str,
    frame: str,
    member_frame: str = "member-local",
    rotational: bool = True,
) -> dict[str, Table]:
    """Return reactions, displacements and member forces of a 2D ``FrameResult``.

    Pass the returned dictionary to ``ResultComparison.add_result`` with ``**``.

    Args:
        result: Output of ``structural.parachute.frame_solver.solve_frame``.
        solver_nodes: Every node number given to the solver, in any order.
        nodes: Solver node number to shared identifier, for the nodes to compare.
            A reaction is included where a listed node is a support.
        members: Solver member number to shared identifier; None leaves them out.
        force_unit: Unit of the forces, such as ``N``.
        length_unit: Unit of the coordinates, such as ``m``.
        frame: Name of the global coordinate frame.
        member_frame: Name of the member axis frame.
        rotational: Include rotations and moments. Use False when the other
            result has none, as for a solid model.

    Raises:
        ValueError: A node or member is unknown, or an identifier is repeated.
    """
    _unique(nodes, "nodes")
    if not isinstance(rotational, (bool, np.bool_)):
        raise ValueError("rotational must be boolean")
    order = {number: index for index, number in enumerate(sorted(map(_solver_number, solver_nodes)))}
    if len(order) != len(solver_nodes) or 3 * len(order) != len(result.displacements):
        raise ValueError("solver_nodes must list every solver node once")
    unknown = sorted(set(map(_solver_number, nodes)) - set(order))
    if unknown:
        raise ValueError(f"unknown solver nodes: {unknown}")
    moment_unit = f"{force_unit}*{length_unit}"
    displacements: Table = {}
    reactions: Table = {}
    for number, name in nodes.items():
        start = 3 * order[number]
        ux, uy, rz = result.displacements[start:start + 3]
        for label, value in (("ux", ux), ("uy", uy)):
            displacements[ResultKey(name, "translation", label, "node")] = ResultValue(
                _finite(value, label), length_unit, frame)
        if rotational:
            displacements[ResultKey(name, "rotation", "rz", "node")] = ResultValue(
                _finite(rz, "rz"), "rad", frame)
        support = result.reactions.get(number)
        if support is None:
            continue
        for label in ("fx", "fy"):
            reactions[ResultKey(name, "force", label, "node")] = ResultValue(
                _finite(support[label], label), force_unit, frame)
        if rotational:
            reactions[ResultKey(name, "moment", "mz", "node")] = ResultValue(
                _finite(support["mz"], "mz"), moment_unit, frame)
    member_forces: Table = {}
    if members is not None:
        _unique(members, "members")
        rows = {}
        for row in result.member_forces:
            if _solver_number(row["id"]) in rows:
                raise ValueError(f"duplicate solver member: {row['id']}")
            rows[row["id"]] = row
        for number, name in members.items():
            if _solver_number(number) not in rows:
                raise ValueError(f"unknown solver member: {number}")
            for end in ("i", "j"):
                for label in ("axial", "shear"):
                    member_forces[ResultKey(name, "force", label, end)] = ResultValue(
                        _finite(rows[number][f"{label}_{end}"], label), force_unit, member_frame)
                if rotational:
                    member_forces[ResultKey(name, "moment", "moment", end)] = ResultValue(
                        _finite(rows[number][f"moment_{end}"], "moment"), moment_unit, member_frame)
    return {"reactions": reactions, "displacements": displacements,
            "member_forces": member_forces}


def calculix_displacements(
    parsed: Mapping[str, Any], *, nodes: Mapping[int, str], length_unit: str,
    frame: str, axes: Sequence[str] = _AXES,
) -> Table:
    """Return nodal translations from ``CalculiXResultParser.parse_frd_file()``.

    Args:
        parsed: The dictionary returned by the parser.
        nodes: CalculiX node number to shared identifier.
        length_unit: Length unit of the CalculiX model.
        frame: Name of the global coordinate frame.
        axes: Axes to include; use ``("x", "y")`` against a 2D frame.
    """
    _unique(nodes, "nodes")
    table: Table = {}
    for number, name in nodes.items():
        row = parsed["displacements"].get(_solver_number(number))
        if row is None:
            raise ValueError(f"no displacement for CalculiX node {number}")
        for axis in _axes(axes):
            table[ResultKey(name, "translation", f"u{axis}", "node")] = ResultValue(
                _finite(row[f"d{axis}"], f"d{axis}"), length_unit, frame)
    return table


def calculix_reactions(
    parsed: Mapping[str, Any], *, sets: Mapping[str, str], force_unit: str,
    frame: str, axes: Sequence[str] = _AXES,
) -> Table:
    """Return support forces from ``CalculiXResultParser.parse_dat_file()``.

    CalculiX prints one total force per node set, so each support needs its own
    set. The file keeps one total for each step and increment. A set that appears
    more than once is refused, because the parser does not keep the time.
    """
    _unique(sets, "sets")
    found: dict[str, Mapping[str, float]] = {}
    for row in parsed["reactions"]:
        if row["set"] in sets:
            if row["set"] in found:
                raise ValueError(f"set {row['set']} has more than one printed total")
            found[row["set"]] = row
    missing = sorted(set(sets) - set(found))
    if missing:
        raise ValueError(f"no total force for sets: {missing}")
    return {
        ResultKey(name, "force", f"f{axis}", "node"): ResultValue(
            _finite(found[set_name][f"f{axis}"], f"f{axis}"), force_unit, frame)
        for set_name, name in sets.items() for axis in _axes(axes)
    }


def dynamic_amplification(
    static: Mapping[ResultKey, ResultValue], peak: Mapping[ResultKey, ResultValue],
) -> dict[ResultKey, float | None]:
    """Return abs(peak) / abs(static) for each result; None where static is zero.

    Both tables must hold the same results in the same units and frames.
    """
    if not static or static.keys() != peak.keys():
        raise ValueError("static and peak tables must hold the same results")
    factors: dict[ResultKey, float | None] = {}
    for key, base in static.items():
        other = peak[key]
        _text(base.coordinate_frame, "coordinate frame")
        if base.unit not in _UNITS.get(key.quantity, ()):
            raise ValueError("static and peak units must match the result quantity")
        if (base.unit, base.coordinate_frame) != (other.unit, other.coordinate_frame):
            raise ValueError("static and peak units and frames must match")
        denominator = _finite(base.value, "static result")
        numerator = _finite(other.value, "peak result")
        factors[key] = abs(numerator) / abs(denominator) if denominator else None
    return factors


def _difference_text(row: Any) -> tuple[str, str]:
    """Difference and allowed bound with enough digits to tell them apart.

    A FAIL whose difference rounds to its bound (1.004 against 1 at three
    significant digits) gets more digits so it never reads as equal (#5438).
    """
    digits = 3
    while (
        row.status != "PASS"
        and digits < 12
        and f"{row.absolute_difference:.{digits}g}" == f"{row.allowed_difference:.{digits}g}"
    ):
        digits += 1
    return f"{row.signed_difference:.{digits}g}", f"{row.allowed_difference:.{digits}g}"


def _cell(text: str) -> str:
    return text.replace("|", "\\|").replace("\r", " ").replace("\n", " ")


def render_markdown(reports: Mapping[str, ComparisonReport], *, title: str) -> str:
    """Return one Markdown report; each key of ``reports`` heads a section."""
    if not reports:
        raise ValueError("at least one comparison is required")
    failed = sum(row.status != "PASS" for r in reports.values() for row in r.differences)
    total = sum(len(r.differences) for r in reports.values())
    lines = [f"# {_cell(title)}", "",
             f"{total - failed} of {total} results are within the stated tolerances.", ""]
    for heading, report in reports.items():
        meta = report.metadata
        lines += [
            f"## {_cell(heading)}: {report.status}", "",
            f"{_cell(report.candidate_name)} compared with {_cell(report.reference_name)}. "
            f"Model {_cell(meta.model_id)}, load case {_cell(meta.load_case)}, "
            f"state {_cell(meta.state)}.", "",
            "| Item | Component | Location | Reference | Candidate | Difference "
            "| Relative | Allowed | Unit | Status |",
            "| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | --- | --- |",
        ]
        for row in report.differences:
            relative = ("n/a" if row.relative_difference is None
                        else f"{100 * row.relative_difference:.2f}%")
            difference, allowed = _difference_text(row)
            lines.append(
                f"| {_cell(row.key.identifier)} | {_cell(row.key.component)} "
                f"| {_cell(row.key.location)} | {row.reference:.6g} | {row.candidate:.6g} "
                f"| {difference} | {relative} | {allowed} "
                f"| {row.unit} | {row.status} |")
        lines.append("")
    lines.append("Agreement between solvers does not show that the model is right or that "
                 "it meets a design code.")
    return "\n".join(lines) + "\n"
