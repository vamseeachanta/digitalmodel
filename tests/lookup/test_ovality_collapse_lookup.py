"""Ovality collapse lookup table (pilot P14).

The small grids below run in well under a second. Every invariant holds:
``KNOWN_CAUSES`` is empty since #6541 gave ``dnv_external_collapse_check`` the
fabrication factor (#6383), so a return of that fault fails the tests. See
docs/lookup/ovality_collapse/README.md.
"""

from __future__ import annotations

import json
import math
import warnings
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check, lookup
from digitalmodel.lookup import ovality_collapse as oc
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
    dnv_collapse_pressure,
    dnv_external_collapse_check,
)

DATA = Path(__file__).parent / "data" / "ovality_collapse_deckhand_cells.json"

# Hand calculation in docs/lookup/ovality_collapse/README.md (Table 3):
# f_y = 0.96 SMYS, p_el = 2E/(1-nu^2) (t/D)^3, p_p = 2 f_y alpha_fab t/D, p_c the root of
# (p - p_el)(p^2 - p_p^2) = p p_el p_p f0 D/t below min(p_el, p_p); the check floors f0 at
# 0.005 and uses the cell's alpha_fab (#6541); allowable normal = p_c / (1.15 x 1.14);
# API: p_c = p_y p_e / sqrt(p_y^2 + p_e^2), p_y = 2 SMYS t/D, allowable 0.7 p_c / (1 + 10 f0).
HAND = [
    # D/t, f0, SMYS, alpha_fab: p_c, p_c round, check p_c, allowable normal, API allowable
    ((20.0, 0.01, 450.0, 1.0), (33.8322, 43.2000, 33.8322, 25.8064, 22.4562)),
    ((30.0, 0.02, 360.0, 0.93), (10.4153, 16.8498, 10.4153, 7.9446, 8.0444)),
    ((45.0, 0.005, 485.0, 0.85), (4.6716, 4.9925, 4.6716, 3.5634, 3.2425)),
    ((12.0, 0.03, 555.0, 1.0), (69.6844, 88.8000, 69.6844, 53.1536, 46.9918)),
    ((60.0, 0.0, 245.0, 0.93), (2.1062, 2.1062, 1.9267, 1.4697, 1.4276)),
]


@pytest.fixture(scope="module")
def table():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return oc.build_table([5.0, 20.0, 45.0, 100.0], [0.0, 0.004, 0.005, 0.03, 0.05],
                              [245.0, 450.0, 555.0], [0.85, 1.0], refine=False)


def _broken(report):
    return {name for name, n in report.counts().items() if n}


def test_no_invariant_breaks_and_no_whitelist(table):
    assert oc.KNOWN_CAUSES == {}
    report = check(table, oc.invariants())
    assert not _broken(report), report.counts()
    assert report.checked[oc.CHECK_USES_ALPHA_FAB] == len(table)
    assert report.checked["p_c_mpa non-increasing in ovality"] > 0
    assert report.checked["p_c_mpa non-increasing in D/t"] > 0


def test_zero_ovality_matches_the_round_pipe_table(table):
    rows = oc.zero_ovality_rows(table)
    assert rows
    for r in rows:
        assert r["p_c_mpa"] == pytest.approx(min(r["p_el_mpa"], r["p_p_mpa"]), rel=1e-12, abs=0)
        assert r["p_c_check_mpa"] == pytest.approx(r["p_c_6009_mpa"], rel=1e-12, abs=0)


def test_design_check_columns_use_the_cell_alpha_fab():
    # Review round 2, point 1: cell(30, 0.01, 450, 0.85) passed at alpha_fab 1 (util 0.9601)
    # but fails at the cell's 0.85 (util 1.0084).
    r = oc.cell(30.0, 0.01, 450.0, 0.85)
    t = oc.D_M / 30.0
    mat = PipeMaterial("grade", 450.0, oc.SMTS_OVER_SMYS * 450.0)
    ref = dnv_external_collapse_check(1000.0, oc.D_M, t, mat, "normal", f_0=0.01,
                                      E=oc.E_MPA, nu=oc.NU, alpha_fab=0.85)
    assert r["p_c_check_mpa"] == pytest.approx(r["p_c_floor_mpa"], rel=1e-12, abs=0)
    assert r["util_normal"] == pytest.approx(ref["utilization"], rel=1e-12, abs=0)
    assert r["util_normal"] == pytest.approx(1.0084, abs=1e-4)
    assert r["pass_normal"] is False


@pytest.mark.parametrize("cell, expected", HAND)
def test_hand_cells(cell, expected):
    r = oc.cell(*cell)
    got = (r["p_c_mpa"], r["p_c_round_mpa"], r["p_c_check_mpa"], r["p_allow_normal_mpa"],
           r["api_p_allow_seamless_mpa"])
    for g, e in zip(got, expected):
        assert g == pytest.approx(e, abs=6e-5)


def test_hand_cell_against_numpy_cubic_roots():
    D_t, f0, smys, af = 30.0, 0.02, 360.0, 0.93
    pel = 2 * 207000.0 / (1 - 0.09) / D_t ** 3
    pp = 0.96 * smys * af * 2 / D_t
    roots = np.roots([1.0, -pel, -(pp ** 2 + pp * pel * f0 * D_t), pel * pp ** 2])
    pc = min(x.real for x in roots if abs(x.imag) < 1e-9 and x.real > 0)
    assert oc.cell(D_t, f0, smys, af)["p_c_mpa"] == pytest.approx(pc, rel=1e-12, abs=0)


def test_safety_class_and_route_order(table):
    for r in table:
        assert r["p_allow_high_mpa"] < r["p_allow_normal_mpa"] < r["p_allow_low_mpa"]
        assert r["api_p_allow_dsaw_mpa"] < r["api_p_allow_seamless_mpa"]


def test_lookup_on_a_node_returns_the_cell(table):
    p = {"D_t": 20.0, "ovality": 0.03, "smys_mpa": 450.0, "alpha_fab": 1.0}
    res = lookup(table, p, ["p_c_mpa"])
    assert res.trusted
    assert res.values["p_c_mpa"] == pytest.approx(oc.cell(**p)["p_c_mpa"], rel=1e-12, abs=0)
    with pytest.raises(ValueError):
        lookup(table, dict(p, ovality=float("nan")), ["p_c_mpa"])


def test_numpy_scalars_give_the_same_cell():
    a = oc.cell(20.0, 0.01, 450.0, 1.0)
    b = oc.cell(np.int64(20), np.float64(0.01), np.int64(450), np.int64(1))
    for k, v in a.items():
        assert b[k] == v, k


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -0.01])
def test_cell_refuses_unusable_ovality(bad):
    with pytest.raises(ValueError):
        oc.cell(20.0, bad, 450.0, 1.0)


def test_cell_refuses_zero_alpha_fab_and_zero_d_over_t():
    with pytest.raises(ValueError):
        oc.cell(20.0, 0.01, 450.0, 0.0)
    with pytest.raises(ValueError, match="D_t"):
        oc.cell(0.0, 0.01, 450.0, 1.0)


@pytest.mark.parametrize("name, args", [
    ("D_t None", (None, 0.01, 450.0, 1.0)),
    ("D_t True", (True, 0.01, 450.0, 1.0)),
    ("smys None", (20.0, 0.01, None, 1.0)),
    ("smys text", (20.0, 0.01, "450", 1.0)),
    ("ovality None", (20.0, None, 450.0, 1.0)),
    ("ovality True", (20.0, True, 450.0, 1.0)),
    # np.timedelta64 subclasses np.signedinteger, so it passes numbers.Real.
    ("D_t timedelta64", (np.timedelta64(20), 0.01, 450.0, 1.0)),
    ("smys timedelta64", (20.0, 0.01, np.timedelta64(450), 1.0)),
    ("D_t timedelta64 s", (np.timedelta64(20, "s"), 0.01, 450.0, 1.0)),
    ("smys NaT", (20.0, 0.01, np.timedelta64("NaT"), 1.0)),
])
def test_cell_refuses_non_real_inputs(name, args):
    with pytest.raises(TypeError):
        oc.cell(*args)


@pytest.mark.parametrize("arg", [0, 2])
def test_cell_refuses_a_duration_by_name(arg):
    args = [20.0, 0.01, 450.0, 1.0]
    args[arg] = np.timedelta64(int(args[arg]))
    with pytest.raises(TypeError, match=["D_t", "", "smys_mpa"][arg] + " must be a real scalar"):
        oc.cell(*args)


def test_numpy_int64_and_float32_inputs_give_the_same_cell():
    a = oc.cell(20.0, 0.01, 450.0, 0.85)
    for b in (oc.cell(np.int64(20), np.float64(0.01), np.int64(450), np.float64(0.85)),
              oc.cell(np.float32(20), 0.01, np.float32(450), 0.85),
              oc.cell(np.array(20.0), 0.01, np.array(450), 0.85)):
        for k, v in a.items():
            assert b[k] == v, k


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -1.0, 0.0])
def test_cell_refuses_unusable_d_over_t_and_smys(bad):
    with pytest.raises(ValueError, match="D_t"):
        oc.cell(bad, 0.01, 450.0, 1.0)
    with pytest.raises(ValueError, match="smys_mpa"):
        oc.cell(20.0, 0.01, bad, 1.0)


def test_numpy_int32_inputs_give_the_same_cell():
    a = oc.cell(20.0, 0.0, 450.0, 1.0)
    b = oc.cell(np.int32(20), np.int32(0), np.int32(450), np.int32(1))
    for k, v in a.items():
        assert b[k] == v, k


# Input probes of the module. #6384 (booleans and nu > 0.5 accepted) was fixed by #6548:
# each probe must now be refused. nu = 0.5 is still accepted (-1 < nu <= 0.5).
_X65 = PipeMaterial("X65", 450.0, 531.0)
_T = oc.D_M / 20.0
PROBES = [
    ("f_0 True", lambda: dnv_collapse_pressure(oc.D_M, _T, _X65, f_0=True), 6384),
    ("alpha_fab True", lambda: dnv_collapse_pressure(oc.D_M, _T, _X65, f_0=0.01, alpha_fab=True),
     6384),
    ("D True", lambda: dnv_collapse_pressure(True, 0.1, _X65, f_0=0.01), 6384),
    ("nu 0.9", lambda: dnv_collapse_pressure(oc.D_M, _T, _X65, f_0=0.01, nu=0.9), 6384),
    ("check f_0 True", lambda: dnv_external_collapse_check(1000.0, oc.D_M, _T, _X65, f_0=True),
     6384),
]


@pytest.mark.parametrize("name, call, issue", PROBES, ids=[p[0] for p in PROBES])
def test_input_probes_are_refused(name, call, issue):
    with pytest.raises((TypeError, ValueError)):
        call()


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_module_refuses_non_finite_ovality(bad):
    with pytest.raises(ValueError):
        dnv_collapse_pressure(oc.D_M, _T, _X65, f_0=bad)
    with pytest.raises(ValueError):
        dnv_external_collapse_check(1000.0, oc.D_M, _T, _X65, f_0=bad)


def test_deckhand_tool_matches_the_module():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    cases = doc["cases"]
    assert len(cases) == 100
    limit = 1.0 / (0.96 * 0.85)
    for c in cases:
        assert c["error"] is None, c
        ref = oc.cell(**c["cell"])["p_c_mpa"]
        got = c["result"]["collapse_pressure_mpa"]
        if c["form"] == "fy_fab":
            assert got == pytest.approx(ref, rel=1e-12, abs=0), c["cell"]
        else:  # SMYS entered as f_y: no alpha_U (website #510) and no alpha_fab
            assert ref * (1 - 1e-12) <= got <= ref * limit * (1 + 1e-9), c["cell"]
    worst = max(c["result"]["collapse_pressure_mpa"] / oc.cell(**c["cell"])["p_c_mpa"]
                for c in cases if c["form"] == "smys")
    assert math.isclose(worst, 1.2248, abs_tol=1e-4)


@pytest.mark.parametrize("index", [1, 3])
@pytest.mark.parametrize("convert", [Decimal, np.array])
def test_cell_normalizes_real_scalars_before_all_checks(index, convert):
    args = [20.0, 0.01, 450.0, 0.85]
    expected = oc.cell(*args)
    args[index] = convert(str(args[index])) if convert is Decimal else convert(args[index])
    assert oc.cell(*args) == expected


@pytest.mark.parametrize("index, value", [
    (0, "20"), (1, False), (2, True), (3, np.bool_(True)),
    (3, np.timedelta64(1)), (2, np.array([450.])),
])
def test_grid_rejects_non_real_nodes_before_float_conversion(index, value):
    grid = [[20.0], [0.01], [450.0], [1.0]]
    grid[index] = [value]
    with pytest.raises(TypeError, match=list(oc.axes())[index]):
        oc.build_table(*grid, refine=False)


@pytest.mark.parametrize("options", [
    {"max_cells": float("nan")}, {"max_cells": True}, {"max_cells": 1.5},
    {"ratio_tol": float("nan")}, {"ratio_tol": -0.01}, {"ratio_tol": True},
    {"refine": "False"}, {"refine": None},
])
def test_grid_rejects_invalid_refinement_controls(options):
    with pytest.raises((TypeError, ValueError), match=next(iter(options))):
        oc.build_table([20.0], [0.01], [450.0], [1.0], **options)


def test_invariant_switch_cannot_silently_drop_axis_checks():
    with pytest.raises(TypeError, match="with_axes"):
        oc.invariants(with_axes=None)


@pytest.mark.parametrize("index, bad", [
    (0, 1e90), (0, 1e4), (1, 2.0), (1, 1e90), (2, 1e20),
    (2, 1e300), (2, 5e-324), (3, 5e-324),
])
def test_cell_refuses_impossible_geometry_or_unresolved_pressures(index, bad):
    args = [20.0, 0.01, 450.0, 1.0]
    args[index] = bad
    with pytest.raises(ValueError):
        oc.cell(*args)


@pytest.mark.parametrize("status", [0, 1])
def test_failed_capture_preserves_existing_record(tmp_path, monkeypatch, status):
    from scripts.lookup import capture_ovality_collapse_deckhand as capture

    out = tmp_path / "answers.json"
    out.write_text("previous", encoding="utf-8")
    reply = capture.subprocess.CompletedProcess([], status, stdout="")
    monkeypatch.setattr(capture.subprocess, "run", lambda *a, **kw: reply)
    with pytest.raises(RuntimeError):
        capture.main(["--server", str(tmp_path), "--commit", "test", "--out", str(out)])
    assert out.read_text(encoding="utf-8") == "previous"


@pytest.mark.parametrize("n", [True, -1])
def test_capture_refuses_invalid_sample_count(n):
    from scripts.lookup import capture_ovality_collapse_deckhand as capture

    with pytest.raises((TypeError, ValueError), match="n"):
        capture.cases(n=n)


@pytest.mark.parametrize("n", [True, 0, -1])
def test_timing_refuses_invalid_sample_count(table, n):
    from scripts.lookup import build_ovality_collapse_table as build

    with pytest.raises((TypeError, ValueError), match="n"):
        build._time_lookups(table, n=n)


def test_fabrication_comparison_respects_roundoff_at_limit(table):
    from scripts.lookup import build_ovality_collapse_table as build

    row = dict(table[0], pass_normal=True)
    row["p_water_mpa"] = math.nextafter(row["p_c_floor_mpa"] / (1.15 * 1.14), math.inf)
    single = type(table)([row], axes={k: [row[k]] for k in table.inputs},
                         outputs=table.outputs, flags=table.flags)
    count = "normal_class_pass_where_alpha_fab_fails_at_design_depth"
    assert build._fab_overstatement(single)[count] == 0
    row["p_water_mpa"] *= 1.01
    assert build._fab_overstatement(single)[count] == 1


def test_published_file_sizes_match_generated_summary():
    docs = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "ovality_collapse"
    sizes = json.loads((docs / "summary.json").read_text(encoding="utf-8"))["refined_grid"]["file_bytes"]
    readme = (docs / "README.md").read_text(encoding="utf-8")
    for label in ("CSV", "Parquet"):
        assert f"{label} {sizes[label.lower()] / 1e6:.1f} MB" in readme


def test_sources_text_agrees_with_table_4():
    docs = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "ovality_collapse"
    readme = (docs / "README.md").read_text(encoding="utf-8")
    section = readme.split("## Sources of the values", 1)[1].split("Table 4:", 1)[0]
    lead = " ".join(section.split("\n|", 1)[0].split())
    rows = [line for line in section.splitlines() if line.startswith("|")]
    dnv_rows = [r for r in rows if "DNV-OS-F101" in r]
    assert dnv_rows and all(
        any(w in r.rsplit("|", 2)[1] for w in ("confirmed", "checked")) for r in dnv_rows)
    # The lead-in must agree with the DNV rows and name only sources it marks as unchecked.
    assert "not established" not in lead
    assert "DNV rows were checked against the rules.dnv.com PDFs" in lead
    assert "(EPRG 2022, TU Delft 2016) were not checked" in lead
    for note in ("access was blocked", "this review", "independent numerical review",
                 "text layer", "not re-read"):
        assert note not in readme
    (bsee,) = [r for r in rows if "BSEE TAP 321" in r]
    assert "Report 4 (Bea and Xu, 2000), Sec. 4.1.1, Eqs. 4-4 to 4-6, p. 23" in bsee
    assert bsee.rstrip(" |").endswith("confirmed")
    flat = " ".join(readme.split())
    assert "g(delta) appears only in Eq. 4.23" in flat and "(Sec. 4.3.1, p. 48)" in flat


@pytest.mark.parametrize("bad", [{0: 0.02}, True, 0, np.array(0.02)])
def test_ovality_axis_container(bad):
    with pytest.raises(ValueError, match="ovality"):
        oc.build_table([30], bad, [450], [1], refine=False)
    row = oc.build_table([30], [0.02], [450], [1], refine=False)[0]
    # Table 3 method. The first positive cubic root is 11.845138 MPa.
    assert row["p_allow_normal_mpa"] == pytest.approx(9.035193, abs=1e-6)
    assert not row["pass_normal"]


def test_diameter_axis_container():
    with pytest.raises(ValueError, match="D_t"):
        oc.build_table(b"30", [0], [450], [1], refine=False)


@pytest.mark.parametrize("ratio, f0", [(4, 1), (2.02, 0.02)])
def test_nonpositive_minor_bore(ratio, f0):
    # The minor bore divided by D is 1 - f0/2 - 2/(D/t).
    with pytest.raises(ValueError, match="ovality"):
        oc.cell(ratio, f0, 450, 1)


@pytest.mark.parametrize("f0, factor, name", [
    (Decimal("-1e-400"), 1, "ovality"),
    (0, Decimal("1.00000000000000001"), "alpha_fab"),
])
def test_bounds_before_rounding(f0, factor, name):
    with pytest.raises(ValueError, match=name):
        oc.cell(30, f0, 450, factor)
    with pytest.raises(ValueError, match=name):
        oc.build_table([30], [f0], [450], [factor], refine=False)
