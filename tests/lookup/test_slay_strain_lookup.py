"""S-lay overbend and sagbend strain as a lookup table (P14 module 25).

Small grids run in about a second. The hand-calculated cells are worked in
docs/lookup/slay_strain/README.md. The Deckhand cells are outputs of the MCP
tool ``slay_strain`` recorded in data/slay_strain_deckhand_cells.json.
"""

from __future__ import annotations

import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.installation.pipelay.ils.criteria import sagbend_check
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.screening import lay_geometry
from digitalmodel.lookup import check
from digitalmodel.lookup import slay_strain as sl
from digitalmodel.orcaflex.pipelay_analysis import SLayConfig

ROOT = Path(__file__).resolve().parents[2]
DATA = Path(__file__).parent / "data" / "slay_strain_deckhand_cells.json"
SUMMARY = ROOT / "docs" / "lookup" / "slay_strain" / "summary.json"

_spec = importlib.util.spec_from_file_location(
    "build_slay_strain_table", ROOT / "scripts" / "lookup" / "build_slay_strain_table.py")
build = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(build)

SMALL = {"R": [20.0, 100.0, 1000.0], "depth": [10.0, 300.0, 3000.0],
         "OD": [0.0603, 0.3239, 1.524], "H_kN": [5.0, 500.0, 10000.0]}
POINT = {"R": 150.0, "depth": 300.0, "OD": 0.3239, "H_kN": 500.0}


@pytest.fixture(scope="module")
def small():
    return sl.build_table(SMALL, refine=False)


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def test_every_invariant_holds(small):
    report = check(small, sl.invariants())
    assert all(n > 0 for n in report.checked.values()), report.checked
    assert report.ok, report.counts()


def test_overbend_strain_is_d_over_2r_exactly(small):
    for r in small:
        assert r["overbend_strain"] == r["OD"] / (2.0 * r["R"])
        assert r["api_overbend_strain"] == r["OD"] / (2.0 * r["R"])


def test_invariants_catch_a_broken_cell(small):
    t = sl.build_table(SMALL, refine=False)
    row = _row(t, {"R": 100.0, "depth": 300.0, "OD": 0.3239, "H_kN": 500.0})
    row["overbend_strain"] *= 1.001
    row["api_overbend_strain"] = row["overbend_strain"] * 10
    row["ob_util_X70"] = row["ob_util_X52"] * 2
    row["api_util_X65"] = 50.0
    row["sb_pass_X60"] = not row["sb_pass_X60"]
    row["top_tension_kN"] *= 1.01
    counts = check(t, sl.invariants()).counts()
    for name in ("lay_geometry overbend strain = D / (2 R)",
                 "slay_bending_check overbend strain = D / (2 R)",
                 "api_overbend_strain non-increasing in R",
                 "overbend utilisation does not rise with grade",
                 "API utilisation does not rise with grade",
                 "pass flag = utilisation at most 1",
                 "top tension = H + w depth"):
        assert counts[name] > 0, name


@pytest.mark.parametrize("label,point,grade,expect", build.HAND_CELLS)
def test_hand_calculations(label, point, grade, expect):
    r = sl.slay_cell(**point)
    for name, hand in expect.items():
        assert r[build._col(name, grade)] == pytest.approx(hand, rel=build.HAND_TOL, abs=0), name
    # Every hand cell is a node of the base axes.
    assert all(v in sl.AXES[a] for a, v in point.items())


def test_hand_verdicts():
    h2 = sl.slay_cell(100.0, 1000.0, 0.508, 1000.0)
    assert not h2["ob_pass_X70"] and h2["api_pass_X70"]  # overbend 1.03 of the X70 limit
    h4 = sl.slay_cell(200.0, 3000.0, 0.4064, 2000.0)
    assert h4["api_sagbend_strain"] == h4["sagbend_strain"]
    assert not h4["api_pass_X70"] and h4["ob_pass_X70"]  # pressure governs the API check
    h6 = sl.slay_cell(175.0, 2000.0, 1.2192, 1500.0)
    assert not (h6["ob_pass_X70"] or h6["sb_pass_X70"] or h6["api_pass_X70"])


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 15
    for c in doc["cells"]:
        p, g, res = c["inputs"], c["grade"], c["result"]
        assert all(v in sl.AXES[a] for a, v in p.items()), p
        row = sl.slay_cell(**p)
        args = c["tool_args"]
        assert args["sagbend_radius_m"] == row["sagbend_radius_m"]
        assert args["smys_mpa"] * 1e6 == sl.GRADE_SMYS_PA[g]
        for tool, col in (("sagbend_strain", "api_sagbend_strain"),
                          ("overbend_strain", "api_overbend_strain"),
                          ("sagbend_utilisation", f"api_sag_util_{g}"),
                          ("overbend_utilisation", f"api_over_util_{g}")):
            assert res[tool] == pytest.approx(row[col], rel=1e-12, abs=0), tool
        assert res["pass_fail"] == ("PASS" if row[f"api_pass_{g}"] else "FAIL")


def test_refinement_adds_radius_nodes_at_the_overbend_limit():
    t = sl.build_table({"R": [20.0, 1000.0], "depth": [300.0], "OD": [0.3239],
                        "H_kN": [500.0]}, max_cells=100)
    rs = t.axes["R"]
    assert len(rs) > 2 and t.meta["refine_passes"] == 6
    for g in sl.GRADES:
        lo = max(r["R"] for r in t if not r[f"ob_pass_{g}"])
        hi = min(r["R"] for r in t if r[f"ob_pass_{g}"])
        assert lo < hi and hi / lo < 1.15, g
    assert [f"sb_strain_limit_{g}" for g in sl.GRADES] == t.outputs[-4:]


def test_sagbend_limit_agrees_with_the_flag():
    lim = sl.sagbend_limits(500.0, 0.3239, 300.0)
    a = lay_geometry(method="S-Lay", outer_diameter_m=0.3239, suspended_height_m=300.0,
                     submerged_weight_n_per_m=sl._pipe(0.3239).submerged_weight_per_m,
                     horizontal_tension_n=5e5, stinger_radius_m=150.0)
    assert a.sagbend_strain < lim["sb_strain_limit_X65"]
    # Limits rise with the grade at this cell (elastic range).
    vals = [lim[f"sb_strain_limit_{g}"] for g in sl.GRADES]
    assert vals == sorted(vals)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0, 0.0])
@pytest.mark.parametrize("axis", ["R", "depth", "OD", "H_kN"])
def test_slay_cell_refuses_a_bad_input(axis, bad):
    args = dict(POINT)
    args[axis] = bad
    with pytest.raises(ValueError):
        sl.slay_cell(**args)


def test_numpy_scalars_give_the_float_result():
    a = sl.slay_cell(np.int64(150), np.int32(300), np.float64(0.3239), np.int64(500))
    assert a == sl.slay_cell(**POINT)
    b = sl.slay_cell(np.float32(150.0), 300.0, 0.3239, 500.0)
    assert b == sl.slay_cell(float(np.float32(150.0)), 300.0, 0.3239, 500.0)


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_boolean_inputs_are_refused_6424(flag):
    with pytest.raises((TypeError, ValueError)):
        lay_geometry(method="S-Lay", outer_diameter_m=0.3239, suspended_height_m=300.0,
                     submerged_weight_n_per_m=377.0, horizontal_tension_n=5e5, stinger_radius_m=flag)
    with pytest.raises((TypeError, ValueError)):
        PipeSection(0.3239, 0.016195, flag)
    with pytest.raises(ValueError):
        SLayConfig(pipe=sl._pipe(0.3239), lay_tension=flag)


def test_zero_dynamic_factor_is_refused_6425():
    with pytest.raises(ValueError, match="dynamic_factor"):
        sagbend_check("s", bending_strain=1e-4, dynamic_factor=0.0, effective_tension_n=5e5,
                      depth_m=300.0, section=PipeSection(0.3239, 0.016195, 450e6))


@pytest.mark.parametrize("field", ["stinger_radius", "lay_tension", "water_depth"])
def test_infinite_slayconfig_input_is_refused_6426(field):
    with pytest.raises(ValueError, match=field):
        SLayConfig(pipe=sl._pipe(0.3239), **{field: math.inf})


def test_lookup_slay_refuses_non_finite_and_missing(small):
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            sl.lookup_slay(small, R=bad, depth=300.0, OD=0.3239, H_kN=500.0)
    with pytest.raises(KeyError):
        sl.lookup_slay(small, R=100.0, depth=300.0, OD=0.3239)
    node = sl.lookup_slay(small, R=np.int64(100), depth=np.int32(300), OD=np.float64(0.3239),
                          H_kN=np.int64(500))
    assert node.values["overbend_strain"] == _row(
        small, {"R": 100.0, "depth": 300.0, "OD": 0.3239, "H_kN": 500.0})["overbend_strain"]
    out = sl.lookup_slay(small, R=2000.0, depth=300.0, OD=0.3239, H_kN=500.0)
    assert out.outside_grid == ["R"] and not out.trusted


def test_summary_records_the_build():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert doc["cells"] == math.prod(doc["axes"].values())
    assert doc["base_axes"] == {a: len(v) for a, v in sl.AXES.items()}
    assert doc["max_cells"] == sl.MAX_CELLS and doc["fixed_inputs"] == sl.FIXED
    assert doc["violations"] == doc["violations_base"] == {}
    assert doc["violations_total"] == doc["violating_cells"] == 0
    assert doc["slayconfig_rounding"]["strains_returned_as_zero"] == 0
    assert len(doc["invariants_checked"]) == 43
    assert doc["unexplained_invariants"] == []
    assert doc["slayconfig_rounding"]["all_within_half_unit"] is True
    assert doc["deckhand"]["verdicts_agree"] == doc["deckhand"]["cells_checked"] == 15
    assert doc["deckhand"]["max_rel_diff"] <= 1e-12
    assert all(h["rel_diff"] <= build.HAND_TOL for h in doc["hand_checks"])


@pytest.mark.parametrize("bad", [True, np.bool_(True), "1", "bad", "", None, [], math.nan,
                                 math.inf, -1, 0, 10**400])
@pytest.mark.parametrize("axis", sl.AXES)
def test_invalid_coordinates_never_become_table_nodes(small, axis, bad):
    point = {**POINT, axis: bad}
    grid = {name: [value] for name, value in point.items()}
    with pytest.raises((TypeError, ValueError), match=axis):
        sl.slay_cell(**point)
    with pytest.raises((TypeError, ValueError), match=axis):
        sl.build_table(grid, refine=False)
    with pytest.raises((TypeError, ValueError), match=axis):
        sl.lookup_slay(small, **point)
    if axis != "R":
        with pytest.raises((TypeError, ValueError), match=axis):
            sl.sagbend_limits(point["H_kN"], point["OD"], point["depth"])


@pytest.mark.parametrize("nodes", [b"20", bytearray(b"20"), memoryview(b"20"), {50: 20}])
def test_radius_grid_refuses_encoded_text_and_mapping_keys(nodes):
    grid = {"R": [20.0], "depth": [100.0], "OD": [0.2191], "H_kN": [100.0]}
    row = sl.build_table(grid, refine=False)[0]
    # Bending alone exceeds the static X70 limit of 0.00270.
    assert row["overbend_strain"] == pytest.approx(0.2191 / (2 * 20))
    assert not row["ob_pass_X70"]
    with pytest.raises(ValueError, match="R"):
        sl.build_table({**grid, "R": nodes}, refine=False)


def test_unknown_input_cannot_silently_use_defaults(small):
    with pytest.raises(ValueError, match="ovality"):
        sl.lookup_slay(small, **POINT, ovality=0.1)
    with pytest.raises(ValueError, match="H_N"):
        sl.build_table({**SMALL, "H_N": [500000]}, refine=False)


@pytest.mark.parametrize("option", [{"max_cells": math.nan}, {"max_cells": True},
                                    {"max_passes": -1}, {"max_passes": True},
                                    {"refine": "False"}])
def test_invalid_sweep_controls(option):
    with pytest.raises((TypeError, ValueError), match=next(iter(option))):
        sl.build_table({a: [v] for a, v in POINT.items()}, **option)


@pytest.mark.parametrize("end", [0, -1])
def test_axis_endpoints_are_nodes(small, end):
    point = {a: values[end] for a, values in sl.AXES.items()}
    result = sl.lookup_slay(small, **point)
    assert result.trusted
    assert result.flags == {k: _row(small, point)[k] for k in sl.FLAGS}
    assert result.values["overbend_strain"] == point["OD"] / (2 * point["R"])


@pytest.mark.parametrize("update", [{"R": 1e308}, {"R": 1e-308}, {"H_kN": 1e150},
                                    {"OD": 1e200}, {"OD": 1e-200}])
def test_unrepresentable_cell_is_refused(update):
    with pytest.raises(ValueError):
        sl.slay_cell(**{**POINT, **update})
    if "OD" in update:
        with pytest.raises(ValueError):
            sl.sagbend_limits(500, update["OD"], 300)


def test_new_build_cannot_exempt_rounding_errors(small):
    assert not build.KNOWN_CAUSES
    for row in small:
        assert row["cfg_overbend_strain"] == row["overbend_strain"]
        assert row["cfg_sagbend_strain"] == pytest.approx(row["sagbend_strain"], rel=1e-9, abs=0)


def test_invariant_does_not_equate_infinity_with_a_finite_strain():
    assert not sl._same(math.inf, 0.001)


@pytest.mark.parametrize("grade,limit", zip(sl.GRADES, [0.00205, 0.00230, 0.00250, 0.00270]))
def test_static_overbend_limit_includes_equality(grade, limit):
    # Yu et al. (2013) Table 5, with the axial component of H1 in the README.
    area = math.pi * 0.016195 * (0.3239 - 0.016195)
    weight = 9.80665 * (7850 * area - 1025 * math.pi * 0.3239**2 / 4)
    axial = (500000 + 300 * weight) / (207e9 * area)
    radius = 0.3239 / (2 * (limit - axial))
    row = sl.slay_cell(radius, 300, 0.3239, 500)
    assert row[f"ob_util_{grade}"] == pytest.approx(1.0)
    assert row[f"ob_pass_{grade}"]
    assert not sl.slay_cell(radius * 0.999, 300, 0.3239, 500)[f"ob_pass_{grade}"]


def test_non_boolean_verdict_cannot_pass_the_invariant():
    table = sl.build_table({a: [v] for a, v in POINT.items()})
    table[0]["ob_pass_X65"] = "False"
    assert check(table, sl.invariants()).counts()["pass flag = utilisation at most 1"] == 1


def test_missing_tool_verdict_never_counts_as_a_match(tmp_path, monkeypatch):
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    fail = next(c for c in doc["cells"] if c["result"]["pass_fail"] == "FAIL")
    fail["result"]["pass_fail"] = None
    doc["cells"] = [fail]
    fixture = tmp_path / "sample.json"
    fixture.write_text(json.dumps(doc), encoding="utf-8")
    monkeypatch.setattr(build, "DECKHAND", fixture)
    table = sl.build_table({a: [v] for a, v in fail["inputs"].items()})
    assert build._deckhand(table)["verdicts_agree"] == 0


def test_median_uses_both_middle_errors(small, monkeypatch):
    points = iter([dict(POINT, R=100), POINT])
    monkeypatch.setattr(build, "_random_point", lambda table, rng: next(points))
    # At 100 m the strain is exact. At 150 m linear interpolation of 1/R
    # between 100 and 1000 m gives 0.0095 instead of 1/150, an error of 42.5 %.
    assert build._timing(small, n=2)["rel_error_overbend_strain_median"] == pytest.approx(0.2125)


def test_build_refuses_disagreement(small, tmp_path, monkeypatch):
    monkeypatch.setattr(sl, "build_table", lambda **kwargs: small)
    monkeypatch.setattr(build, "_timing", lambda table: {})
    monkeypatch.setattr(build, "_hand", lambda table: [{"rel_diff": 0.0}])
    parity = {"verdicts_agree": 14, "cells_checked": 15, "max_rel_diff": 0.0}
    monkeypatch.setattr(build, "_deckhand", lambda table: parity)
    args = ["--out", str(tmp_path), "--docs", str(tmp_path)]
    assert build.main(args) == 1
    parity["verdicts_agree"] = 15
    assert build.main(args) == 0


@pytest.mark.parametrize("grade,tension", [("X52", 38.6362997633), ("X60", 33.6984452695),
                                           ("X65", 31.1872427462), ("X70", 29.0353344316)])
def test_api_and_sagbend_limits_include_equality(grade, tension):
    # For H1 solve von Mises = 0.87 SMYS for bending stress, then substitute
    # into Ramberg-Osgood and find H where D*w/(2H) equals that strain.
    # At zero overbend pressure, API utilisation = 88 * D/(2R).
    radius = 44 * POINT["OD"]
    row = sl.slay_cell(radius, 300, POINT["OD"], tension)
    beyond = sl.slay_cell(radius * 0.999, 300, POINT["OD"], tension * 0.999)
    for check_name in ("sb", "api"):
        assert row[f"{check_name}_util_{grade}"] == pytest.approx(1.0, rel=1e-9)
        assert row[f"{check_name}_pass_{grade}"]
        assert not beyond[f"{check_name}_pass_{grade}"]
