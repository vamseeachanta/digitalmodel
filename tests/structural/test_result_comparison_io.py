# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Readers and report for the structural comparison, on a synthetic cantilever.

L = 2 m, E = 200e9 Pa, A = 0.01 m2, I = 1e-5 m4, tip load -1000 N. By hand:
tip uy = -P L^3 / (3 E I) = -1000*8/6e6 = -1.33333e-3 m;
tip rz = -P L^2 / (2 E I) = -1000*4/4e6 = -1.0e-3 rad;
support fy = 1000 N and mz = 1000*2 = 2000 N*m.
The CalculiX text is written by hand in its file format; no solver was run.
"""

import subprocess
import sys

import pytest

from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser
from digitalmodel.structural.parachute.frame_solver import solve_frame
from digitalmodel.structural.result_comparison import (
    ReferenceMetadata,
    ResultComparison,
    ResultKey,
    ResultValue,
    Tolerance,
)
from digitalmodel.structural.result_comparison_io import (
    calculix_displacements,
    calculix_reactions,
    dynamic_amplification,
    frame_tables,
    render_markdown,
)

META = ReferenceMetadata("cantilever", "tip-load", "static", "origin-at-support", "x-along-beam")
TIP_UY = ResultKey("tip", "translation", "uy", "node")


@pytest.fixture
def frame_result():
    # Node numbers are out of order on purpose: the solver sorts them.
    return solve_frame(
        nodes={20: (0.0, 0.0), 10: (2.0, 0.0)},
        members=[{"id": 1, "nodes": (20, 10), "section": {"A": 0.01, "I": 1e-5}}],
        fixed_nodes=[20], forces={10: (0.0, -1000.0, 0.0)}, E=200e9,
    )


def frame(result, **kwargs):
    options = dict(solver_nodes=[20, 10], nodes={20: "support", 10: "tip"},
                   force_unit="N", length_unit="m", frame="global")
    return frame_tables(result, **(options | kwargs))


def _record(node, *values):
    return f" -1{node:10d}" + "".join(f"{v:12.5E}" for v in values)


@pytest.fixture
def calculix(tmp_path):
    (tmp_path / "job.frd").write_text("\n".join([
        " -4  DISP        4    1", " -5  D1          1    2    1    0",
        _record(1, 0.0, 0.0, 0.0), _record(7, 0.0, -1.34e-3, 2e-6), " -3", ""]),
        encoding="utf-8")
    (tmp_path / "job.dat").write_text(
        "\n total force (fx,fy,fz) for set NSUP and time  0.1000000E+01\n\n"
        "        0.000000E+00  1.000000E+03  0.000000E+00\n", encoding="utf-8")
    parser = CalculiXResultParser("job", tmp_path)
    return parser.parse_frd_file(), parser.parse_dat_file()


def test_frame_tables_hand_values(frame_result):
    tables = frame(frame_result, members={1: "beam"})
    moved, react, force = (tables[k] for k in ("displacements", "reactions", "member_forces"))
    assert moved[TIP_UY].value == pytest.approx(-1.333333e-3, rel=1e-6)
    assert moved[ResultKey("tip", "rotation", "rz", "node")].value == pytest.approx(-1e-3)
    assert react[ResultKey("support", "force", "fy", "node")].value == pytest.approx(1000)
    assert react[ResultKey("support", "moment", "mz", "node")] == ResultValue(
        pytest.approx(2000), "N*m", "global")
    assert {key.identifier for key in react} == {"support"}
    assert force[ResultKey("beam", "force", "shear", "i")].value == pytest.approx(1000)
    assert force[ResultKey("beam", "moment", "moment", "i")].value == pytest.approx(2000)
    assert force[ResultKey("beam", "moment", "moment", "j")].value == pytest.approx(0, abs=1e-6)


def test_frame_against_calculix_end_to_end(frame_result, calculix):
    frd, dat = calculix
    nodes, axes = {1: "support", 7: "tip"}, ("x", "y")
    comparison = ResultComparison()
    comparison.add_result("2D frame", metadata=META, **frame(frame_result, rotational=False))
    comparison.add_result(
        "CalculiX", metadata=META,
        displacements=calculix_displacements(
            frd, nodes=nodes, length_unit="m", frame="global", axes=axes),
        reactions=calculix_reactions(
            dat, sets={"NSUP": "support"}, force_unit="N", frame="global", axes=axes))
    keys = [ResultKey(n, "translation", c, "node") for n in nodes.values() for c in ("ux", "uy")]
    moved = comparison.compare_deflections(
        "2D frame", "CalculiX", tolerances={k: Tolerance(1e-9, 0.01, "m") for k in keys})
    react = comparison.compare_reactions("2D frame", "CalculiX", tolerances={
        ResultKey("support", "force", c, "node"): Tolerance(1e-3, 0, "N") for c in ("fx", "fy")})
    # (1.34e-3 - 1.33333e-3) / 1.33333e-3 = 0.5%, inside the 1% chosen here.
    tip = next(row for row in moved.differences if row.key == TIP_UY)
    assert tip.relative_difference == pytest.approx(0.005, rel=1e-3)
    assert moved.status == react.status == "PASS"

    text = render_markdown({"Deflections": moved, "Reactions": react}, title="Cantilever")
    assert "6 of 6 results are within the stated tolerances." in text
    assert "## Deflections: PASS" in text
    assert "| tip | uy | node | -0.00133333 | -0.00134 | -6.67e-06 | 0.50% |" in text
    assert "| support | ux | node | 0 | 0 | 0 | n/a |" in text


def test_report_counts_failures_and_escapes_table_marks():
    key = ResultKey("a|b", "force", "fy", "node")
    comparison = ResultComparison()
    for name, value in (("one", 10.0), ("two", 13.0)):
        comparison.add_result(name, metadata=META, reactions={key: ResultValue(value, "N", "g")})
    report = comparison.compare_reactions("one", "two", tolerances={key: Tolerance(2, 0, "N")})
    text = render_markdown({"Reactions": report}, title="Check")
    assert "0 of 1 results" in text and "## Reactions: FAIL" in text
    assert "| a\\|b | fy | node | 10 | 13 | 3 | 30.00% | 2 | N | FAIL |" in text
    with pytest.raises(ValueError, match="at least one"):
        render_markdown({}, title="Check")


def test_dynamic_amplification():
    other = ResultKey("tip", "translation", "ux", "node")
    static = {TIP_UY: ResultValue(-2.0, "mm", "g"), other: ResultValue(0.0, "mm", "g")}
    peak = {TIP_UY: ResultValue(3.5, "mm", "g"), other: ResultValue(0.1, "mm", "g")}
    assert dynamic_amplification(static, peak) == {TIP_UY: pytest.approx(1.75), other: None}
    with pytest.raises(ValueError, match="same results"):
        dynamic_amplification(static, {TIP_UY: peak[TIP_UY]})
    with pytest.raises(ValueError, match="units"):
        dynamic_amplification(static, peak | {TIP_UY: ResultValue(3.5, "m", "g")})


@pytest.mark.parametrize("kwargs, message", [
    ({"nodes": {}}, "must not be empty"),
    ({"nodes": {20: "a", 10: "a"}}, "one identifier"),
    ({"nodes": {99: "a"}}, "unknown solver nodes"),
    ({"solver_nodes": [20]}, "every solver node"),
    ({"members": {5: "beam"}}, "unknown solver member"),
])
def test_frame_mapping_errors(frame_result, kwargs, message):
    with pytest.raises(ValueError, match=message):
        frame(frame_result, **kwargs)


def test_calculix_mapping_errors(calculix):
    frd, dat = calculix
    units = {"length_unit": "m", "frame": "g"}
    with pytest.raises(ValueError, match="node 3"):
        calculix_displacements(frd, nodes={3: "a"}, **units)
    with pytest.raises(ValueError, match="axes"):
        calculix_displacements(frd, nodes={7: "a"}, axes=("w",), **units)
    with pytest.raises(ValueError, match="no total force"):
        calculix_reactions(dat, sets={"OTHER": "a"}, force_unit="N", frame="g")
    twice = {"reactions": dat["reactions"] * 2}
    with pytest.raises(ValueError, match="more than one"):
        calculix_reactions(twice, sets={"NSUP": "a"}, force_unit="N", frame="g")


def test_import_loads_no_solver():
    code = ("import sys, digitalmodel.structural.result_comparison_io; "
            "print([m for m in sys.modules if m == 'OrcFxAPI' or 'solvers.calculix' in m])")
    done = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True, check=True)
    assert done.stdout.strip() == "[]"


@pytest.mark.parametrize("force, length", [("N", "mm"), ("lbf", "in"), ("kip", "ft")])
def test_frame_moments_register_in_the_solver_units(frame_result, force, length):
    tables = frame(frame_result, members={1: "beam"}, force_unit=force, length_unit=length)
    ResultComparison().add_result("frame", metadata=META, **tables)
    moment = tables["reactions"][ResultKey("support", "moment", "mz", "node")]
    # The label follows the solver units; the value is not converted.
    assert moment == ResultValue(pytest.approx(2000), f"{force}*{length}", "global")


@pytest.mark.parametrize("base,peak", [(2, True), (2, float("nan")), (None, 1), (0, float("nan"))])
def test_amplification_needs_two_numeric_values(base, peak):
    def table(value):
        return {TIP_UY: ResultValue(value, "mm", "g")}

    with pytest.raises(ValueError):
        dynamic_amplification(table(base), table(peak))


@pytest.mark.parametrize("bad", [True, "1", 2**53 + 1])
def test_frame_reader_preserves_comparison_input_checks(frame_result, bad):
    # float(2**53 + 1) loses one unit, giving exact agreement with 2**53.
    frame_result.reactions[20]["fy"] = bad
    with pytest.raises(ValueError):
        frame(frame_result)


def test_duplicate_member_id_cannot_hide_the_support_moment():
    # Cantilever in two 1 m spans. M = P * arm gives 2000 and 1000 N m.
    result = solve_frame(
        nodes={1: (0, 0), 2: (1, 0), 3: (2, 0)},
        members=[{"id": 7, "nodes": ends, "section": {"A": 0.01, "I": 1e-5}}
                 for ends in [(1, 2), (2, 3)]],
        fixed_nodes=[1], forces={3: (0, -1000, 0)}, E=200e9,
    )
    assert [r["moment_i"] for r in result.member_forces] == pytest.approx([2000, 1000])
    with pytest.raises(ValueError, match="duplicate"):
        frame(result, solver_nodes=[1, 2, 3], nodes={1: "base"}, members={7: "beam"})


@pytest.mark.parametrize("options", [
    {"members": {True: "beam"}}, {"rotational": None},
    {"solver_nodes": [1, 20], "nodes": {True: "tip"}},
])
def test_frame_mapping_cannot_alias_ids_or_silently_drop_moments(frame_result, options):
    # Member 1 has 1000 N * 2 m = 2000 N m at its fixed end.
    with pytest.raises(ValueError):
        frame(frame_result, **options)


@pytest.mark.parametrize("node,value", [(True, 3), (1, float("nan"))])
def test_calculix_requires_integer_nodes_and_finite_displacements(node, value):
    parsed = {"displacements": {1: {"dx": value}}}
    with pytest.raises(ValueError):
        calculix_displacements(parsed, nodes={node: "tip"}, length_unit="mm", frame="g", axes=["x"])


def test_calculix_reaction_cannot_be_a_flag():
    with pytest.raises(ValueError):
        calculix_reactions({"reactions": [{"set": "A", "fy": True}]},
                           sets={"A": "base"}, force_unit="N", frame="g", axes=["y"])


@pytest.mark.parametrize("unit,frame_name", [("", "g"), ("m", "g"), ("N", "")])
def test_dynamic_factor_needs_force_units_and_a_frame(unit, frame_name):
    # 2 kN / 1000 N = 2, but 2 N / 1000 N = 0.002.
    key = ResultKey("base", "force", "fy", "node")
    with pytest.raises(ValueError):
        dynamic_amplification({key: ResultValue(1000, unit, frame_name)},
                              {key: ResultValue(2, unit, frame_name)})
