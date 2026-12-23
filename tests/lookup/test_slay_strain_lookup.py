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
from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties, SLayConfig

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


def test_every_break_has_a_known_cause(small):
    report = check(small, sl.invariants())
    assert all(n > 0 for n in report.checked.values()), report.checked
    broken = {v.invariant for v in report.violations}
    assert broken <= set(build.KNOWN_CAUSES), broken - set(build.KNOWN_CAUSES)
    # The cause (#6423): SLayConfig rounds its strains to 6 decimals, so every
    # difference is at most half a rounding unit.
    for r in small:
        assert abs(r["cfg_overbend_strain"] - r["OD"] / (2 * r["R"])) <= 5e-7 * (1 + 1e-9)
        assert abs(r["cfg_sagbend_strain"] - r["sagbend_strain"]) <= 5e-7 * (1 + 1e-9)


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
        assert (res["pass_fail"] == "PASS") is row[f"api_pass_{g}"]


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


def _refused_or(func, allowed):
    """True when ``func()`` raises ValueError/TypeError or returns a value ``allowed`` accepts."""
    try:
        return allowed(func())
    except (TypeError, ValueError):
        return True


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_boolean_input_is_refused_or_known_6424(flag):
    # Known cause #6424: a boolean is read as 1. Any other result is a new fault.
    base = dict(outer_diameter_m=0.3239, suspended_height_m=300.0, submerged_weight_n_per_m=377.0,
                horizontal_tension_n=5e5, stinger_radius_m=150.0)
    one = lay_geometry(method="S-Lay", **dict(base, stinger_radius_m=1.0)).overbend_strain
    assert _refused_or(lambda: lay_geometry(method="S-Lay", **dict(base, stinger_radius_m=flag)),
                       lambda g: g.overbend_strain == one)
    assert _refused_or(lambda: PipeSection(0.3239, 0.016195, flag).smys_pa, lambda s: s == 1)
    pipe = PipelayPipeProperties(outer_diameter=0.3239, wall_thickness=0.016195,
                                 coating_thickness=0.0)
    assert _refused_or(lambda: SLayConfig(pipe=pipe, lay_tension=flag).lay_tension,
                       lambda t: t == 1.0)


def test_zero_dynamic_factor_is_refused_or_known_6425():
    sec = PipeSection(0.3239, 0.016195, 450e6)
    kw = dict(effective_tension_n=5e5, depth_m=300.0, section=sec)
    no_bend = sagbend_check("s", bending_strain=0.0, **kw).utilisation
    assert _refused_or(lambda: sagbend_check("s", bending_strain=1e-4, dynamic_factor=0.0, **kw),
                       lambda c: c.utilisation == no_bend)


@pytest.mark.parametrize("field", ["stinger_radius", "lay_tension", "water_depth"])
def test_infinite_slayconfig_input_is_refused_or_known_6426(field):
    pipe = PipelayPipeProperties(outer_diameter=0.3239, wall_thickness=0.016195,
                                 coating_thickness=0.0)

    def strains():
        c = SLayConfig(pipe=pipe, **{field: math.inf})
        return (c.calculate_overbend_stress()["overbend_bending_strain"],
                c.calculate_sagbend_stress()["sagbend_bending_strain"])

    finite = SLayConfig(pipe=pipe)
    ref = (finite.calculate_overbend_stress()["overbend_bending_strain"],
           finite.calculate_sagbend_stress()["sagbend_bending_strain"])
    expect = {"stinger_radius": (0.0, ref[1]), "lay_tension": (ref[0], 0.0), "water_depth": ref}
    assert _refused_or(strains, lambda s: s == expect[field])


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
    assert set(doc["violations"]) <= set(build.KNOWN_CAUSES)
    assert doc["unexplained_invariants"] == []
    assert doc["slayconfig_rounding"]["all_within_half_unit"] is True
    assert doc["deckhand"]["verdicts_agree"] == doc["deckhand"]["cells_checked"] == 15
    assert doc["deckhand"]["max_rel_diff"] <= 1e-12
    assert all(h["rel_diff"] <= build.HAND_TOL for h in doc["hand_checks"])
