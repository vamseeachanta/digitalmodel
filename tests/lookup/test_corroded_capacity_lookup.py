"""Corroded-pipe remaining-strength lookup table (pilot P14, module 27).

The small grids below run in a few seconds. On main the only invariant breaks
are at a through-wall defect (d = t): original B31G (where z <= 20), Modified
B31G and DNV-RP-F101 Part B return a positive pressure (issues #6406 and
#6035). The tests check that every break has one of those causes, not that the
break exists, so they stay green after the module fix.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.asset_integrity import dnv_rp_f101 as f101
from digitalmodel.lookup import corroded_capacity as cc
from digitalmodel.lookup.invariants import check
from digitalmodel.lookup.table import lookup, spread

DOCS = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "corroded_capacity"

# Hand calculation in docs/lookup/corroded_capacity/README.md (Table 3), written
# without the repository code. Inputs: d/t, L/sqrt(Dt), D/t, D (in), SMYS (psi).
HAND = [
    ((0.5, 1.0, 50.0, 24.0, 52_000.0), "b31g_pf_psi", 2029.5886999358),
    ((0.6, 5.0, 40.0, 48.0, 60_000.0), "b31g_pf_psi", 1320.0),
    ((0.4, 3.0, 30.0, 24.0, 65_000.0), "mb31g_pf_psi", 3813.5709632971),
    ((0.7, 10.0, 15.0, 4.5, 42_000.0), "mb31g_pf_psi", 3090.9398814564),
    ((0.5, 2.0, 20.0, 24.0, 70_000.0), "dnvb_cap_psi", 6536.2341490939),
    ((0.3, 2.0, 30.0, 24.0, 65_000.0), "dnva_normal_psi", 3013.4151659058),
    ((1.0, 2.0, 50.0, 24.0, 65_000.0), "mb31g_pf_psi", 829.0761815854),
    ((1.0, 2.0, 50.0, 24.0, 65_000.0), "b31g_pf_psi", 1412.9737182325),
]


@pytest.fixture(scope="module")
def table():
    return cc.build_table(
        [0.0, 0.3, 0.8, 0.8 * (1 + cc.PROBE), 0.85 * (1 + cc.PROBE), 0.999, 1.0],
        [0.05, 1.0, math.sqrt(20.0) * (1 - cc.PROBE), math.sqrt(20.0) * (1 + cc.PROBE), 10.0],
        [5.0, 30.0, 150.0], [4.5, 48.0], [42_000.0, 65_000.0, 80_000.0], refine=False)


def test_every_break_has_a_known_cause(table):
    report = check(table, cc.invariants())
    for v in report.violations:
        assert v.invariant in cc.KNOWN_CAUSES, v.invariant
        (c,) = v.cells
        assert c["d_t"] == 1.0
        if v.invariant.endswith("b31g_pf_psi") and not v.invariant.endswith("mb31g_pf_psi"):
            assert c["L_ratio"] ** 2 <= 20.0


def test_part_a_is_zero_at_and_beyond_the_depth_limit(table):
    for r in table:
        for sc in cc.SAFETY_CLASSES:
            if r["d_t"] == 1.0 or r[f"dnva_limit_{sc}"]:
                assert r[f"dnva_{sc}_psi"] == 0.0


def test_zero_depth_gives_intact(table):
    rows = [r for r in table if r["d_t"] == 0.0]
    assert rows
    for r in rows:
        assert r["b31g_pf_psi"] == pytest.approx(r["b31g_intact_psi"], rel=1e-12, abs=0)
        assert r["mb31g_pf_psi"] == pytest.approx(r["mb31g_intact_psi"], rel=1e-12, abs=0)
        assert r["dnvb_cap_psi"] == pytest.approx(r["dnvb_intact_psi"], rel=1e-12, abs=0)


def test_part_a_zero_depth_is_gamma_m_intact_without_sizing_allowance():
    # epsilon_d = 0 at StD[d/t] <= 0.04, so a zero-depth reading has no allowance.
    r = f101.dnv_f101_psf(24.0, 0.8, 0.0, 5.0, 77_600.0, std_rel_depth=0.04, edition="2010",
                          safety_class="normal", measurement_method="relative")
    assert r.allowable_pressure_psi == pytest.approx(0.74 * r.intact_pressure_psi, rel=1e-12)


def test_ratios_do_not_depend_on_size_or_grade(table):
    by_key = {}
    for r in table:
        k = (r["d_t"], r["L_ratio"])
        by_key.setdefault(k, []).append(r)
    for rows in by_key.values():
        for col in cc.RATIOS:
            vals = [r[col] for r in rows]
            assert max(vals) - min(vals) <= 1e-12 * max(abs(vals[0]), 1.0)


def test_flags_flip_at_the_validity_limits():
    inside = cc.cell(0.8, 1.0, 30.0, 24.0, 65_000.0)
    above = cc.cell(0.8 * (1 + cc.PROBE), 1.0, 30.0, 24.0, 65_000.0)
    assert not inside["b31g_flagged"] and above["b31g_flagged"]
    inside = cc.cell(0.85, 1.0, 30.0, 24.0, 65_000.0)
    above = cc.cell(0.85 * (1 + cc.PROBE), 1.0, 30.0, 24.0, 65_000.0)
    assert not inside["dnv_flagged"] and above["dnv_flagged"]
    r = math.sqrt(20.0)
    assert not cc.cell(0.5, r * (1 - cc.PROBE), 30.0, 24.0, 65_000.0)["b31g_long"]
    assert cc.cell(0.5, r * (1 + cc.PROBE), 30.0, 24.0, 65_000.0)["b31g_long"]


@pytest.mark.parametrize("inputs, col, expected", HAND)
def test_hand_cells(inputs, col, expected):
    assert cc.cell(*inputs)[col] == pytest.approx(expected, rel=1e-10, abs=0)


def test_summary_matches_the_code():
    doc = json.loads((DOCS / "summary.json").read_text(encoding="utf-8"))
    for row in doc["hand_cells"]:
        inputs = {k: row[k] for k in ("d_t", "L_ratio", "D_t", "D_in", "smys_psi")}
        direct = cc.cell(**inputs)
        for col in ("b31g_pf_psi", "mb31g_pf_psi", "dnvb_cap_psi", "dnva_normal_psi"):
            assert row[col] == pytest.approx(direct[col], rel=1e-12, abs=0), col
    assert doc["total_cells"] == doc["full_table"]["cells"] + doc["ratio_table"]["cells"]
    for name in doc["full_table"]["violations"]:
        assert name in cc.KNOWN_CAUSES


def test_deckhand_capture_matches_the_module():
    doc = json.loads((DOCS / "deckhand_capture.json").read_text(encoding="utf-8"))
    res = cc.tool_check(doc["cases"])
    assert res["cases"] == 43
    assert res["mismatches"] == []
    assert res["max_rel_difference"] <= 1e-12
    # The tool refuses d/t above 0.85, where the module returns a flagged number.
    refused = [c for c in doc["cases"] if c.get("refused")]
    assert len(refused) == 3
    for c in refused:
        a = c["args"]
        assert a["defect_depth_in"] / a["wall_thickness_in"] > 0.85


def test_range_probes_behave_as_expected():
    unexpected = [p for p in cc.run_range_probes() if p["expected"] != p["got"]]
    assert unexpected == []


def test_numpy_inputs_match_floats():
    assert all(v == 0.0 for v in cc.numpy_probe().values())
    a = cc.cell(np.float64(0.4), np.int64(3), np.int64(30), np.int64(24), np.int64(65_000))
    b = cc.cell(0.4, 3.0, 30.0, 24.0, 65_000.0)
    for col in ("b31g_pf_psi", "mb31g_pf_psi", "dnvb_cap_psi", "dnva_normal_psi"):
        assert a[col] == b[col]


@pytest.mark.parametrize("args", [
    (math.nan, 1.0, 30.0, 24.0, 65_000.0),
    (-0.1, 1.0, 30.0, 24.0, 65_000.0),
    (1.1, 1.0, 30.0, 24.0, 65_000.0),
    (True, 1.0, 30.0, 24.0, 65_000.0),
    (0.5, 0.0, 30.0, 24.0, 65_000.0),
    (0.5, math.inf, 30.0, 24.0, 65_000.0),
    (0.5, 1.0, 1.0, 24.0, 65_000.0),
    (0.5, 1.0, math.nan, 24.0, 65_000.0),
    (0.5, 1.0, 30.0, 0.0, 65_000.0),
    (0.5, 1.0, 30.0, 24.0, 64_000.0),
    (0.5, 1.0, 30.0, 24.0, math.nan),
])
def test_unusual_cell_inputs_are_refused(args):
    with pytest.raises(ValueError):
        cc.cell(*args)


def test_lookup_on_a_node_and_nan_point(table):
    pt = {"d_t": 0.3, "L_ratio": 1.0, "D_t": 30.0, "D_in": 48.0, "smys_psi": 65_000.0}
    lr = lookup(table, pt, ["mb31g_pf_psi"])
    assert lr.values["mb31g_pf_psi"] == pytest.approx(cc.cell(**pt)["mb31g_pf_psi"], rel=1e-12)
    with pytest.raises(ValueError):
        lookup(table, dict(pt, d_t=math.nan), ["mb31g_pf_psi"])
    s = spread(table, pt, "mb31g_pf_psi", hold=("smys_psi", "D_in"))
    assert s["min"] <= s["value"] <= s["max"]
    across = lookup(table, dict(pt, d_t=0.8 + 2e-9), ["b31g_pf_psi"])
    assert "b31g_flagged" in across.flag_boundary


def test_ratio_table_is_two_dimensional():
    rt = cc.build_ratio_table(max_cells=1_000, max_passes=2)
    assert {k: len(v) for k, v in rt.axes.items() if len(v) > 1}.keys() == {"d_t", "L_ratio"}
    report = check(rt, cc.invariants())
    assert {v.invariant for v in report.violations} <= set(cc.KNOWN_CAUSES)
