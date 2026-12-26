"""Tests of the bending with external pressure lookup tables (P14 module 20).

The tests ask that every invariant break and every accepted probe has a known
cause, not that the breaks exist, so they stay green once the module is fixed.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import bending_pressure as bp
from digitalmodel.lookup.invariants import Violation, check
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as pd

ROOT = Path(__file__).resolve().parents[2]
DECKHAND = Path(__file__).parent / "data" / "bending_pressure_deckhand_cells.json"
SUMMARY = ROOT / "docs" / "lookup" / "bending_pressure" / "summary.json"

# Hand calculations of docs/lookup/bending_pressure/README.md (6 significant figures).
HAND_F101 = [
    ((20.0, 0.0, 400.0, 0.0, 448.0), "normal", 0.762030, 0.795176),
    ((20.0, 20.0, 0.0, 0.0, 448.0), "normal", 0.537209, 0.704281),
    ((30.0, 0.0, 0.0, 3000.0, 358.0), "high", 1.18691, 1.41846),
    ((15.0, 30.0, 700.0, -1000.0, 482.0), "low", 1.03347, 1.12054),
    ((2.2, 0.0, 50.0, -1000.0, 358.0), "low", 0.0550207, 0.0396770),
    ((2.5, 0.0, 50.0, -1000.0, 358.0), "low", 0.0546185, 0.0374946),
    ((20.0, 20.0, 400.0, 0.0, 448.0), "normal", 0.932353, 1.06222),
]
HAND_API = [
    ((20.0, 10.0, 0.002, 0.005, 448.0), "seamless_installation", 0.739575),
    ((40.0, 5.0, 0.001, 0.01, 358.0), "dsaw_in_place", 1.70563),
]

SMALL_F101 = {
    "D_t": [2.2, 2.5, 3.0, 4.0, 20.0, 45.0, 100.0],
    "p_e_mpa": [0.0, 10.0, 30.0],
    "m_knm": [0.0, 50.0, 400.0, 1500.0],
    "s_kn": [-3000.0, 0.0, 1000.0, 6000.0],
    "smys_mpa": [358.0, 482.0],
}
SMALL_API = {
    "D_t": [5.0, 20.0, 50.0],
    "p_e_mpa": [0.0, 10.0, 40.0],
    "strain": [0.0, 0.002, 0.01],
    "ovality": [0.0, 0.03],
    "smys_mpa": [358.0, 482.0],
}


@pytest.fixture(scope="module")
def f101_small():
    return bp.build_f101_table(SMALL_F101, refine=False)


@pytest.fixture(scope="module")
def api_small():
    return bp.build_api_table(SMALL_API, refine=False)


@pytest.mark.parametrize("values, sc, util, ref", HAND_F101)
def test_f101_cell_matches_hand(values, sc, util, ref):
    row = bp.f101_cell(*values)
    assert row[f"util_{sc}"] == pytest.approx(util, rel=1e-5, abs=0)
    assert row[f"ref_util_{sc}"] == pytest.approx(ref, rel=1e-5, abs=0)
    assert row[f"pass_{sc}"] == (util <= 1.0)


@pytest.mark.parametrize("values, col, util", HAND_API)
def test_api_cell_matches_hand(values, col, util):
    assert bp.api_cell(*values)[f"util_{col}"] == pytest.approx(util, rel=1e-5, abs=0)


def test_every_f101_break_has_a_known_cause(f101_small):
    rep = check(f101_small, bp.f101_invariants())
    unknown = [(v.invariant, v.cells) for v in rep.violations if bp.known_cause(v) is None]
    assert unknown == []
    assert sum(rep.checked.values()) > 0


def test_thin_wall_cause_needs_a_cell_below_d_t_3():
    cells = [{"D_t": 3.0}, {"D_t": 4.0}]
    v = Violation("util_low non-decreasing in D/t (thinner wall)", cells, "")
    assert bp.known_cause(v) is None
    v = Violation("util_low non-decreasing in D/t (thinner wall)", [{"D_t": 2.5}, {"D_t": 3.0}], "")
    assert bp.known_cause(v) == "thin_wall_plastic_moment"


def test_module_plastic_moment_falls_with_wall_only_below_d_t_3():
    mat = pp.MATERIAL_LIBRARY["X65"]
    mp = [pd.dnv_combined_loading_check(bp.D_M, bp.D_M / r, mat, 0.0, 0.0, 0.0, 0.0)["M_p"]
          for r in (2.2, 2.5, 2.9, 3.1, 4.0, 20.0)]
    assert mp[0] < mp[1] < mp[2]  # thinner wall, larger M_p: below D/t 3
    assert mp[3] > mp[4] > mp[5]  # above D/t 3, thinner wall, smaller M_p


def test_disagreements_are_explained_by_the_four_differences(f101_small):
    split = bp.split_disagreements(f101_small)
    assert split["check"] < 1e-12
    for sc in bp.SAFETY_CLASSES:
        c = split["by_class"][sc]
        assert c["cells"] == sum(1 for r in f101_small if r[f"pass_{sc}"] and not r[f"ref_pass_{sc}"])


def test_api_table_has_no_break(api_small):
    rep = check(api_small, bp.api_invariants())
    assert rep.ok, rep.counts()


def test_deckhand_cells_equal_the_module():
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    assert doc["tool"] == "pipe_bending_external_pressure"
    assert len(doc["cells"]) >= 24
    for c in doc["cells"]:
        row = bp.api_cell(**c["inputs"])
        assert c["tool_result"]["utilisation"] == pytest.approx(row[f"util_{c['column']}"], rel=1e-12, abs=0)
        assert (c["tool_result"]["pass_fail"] == "PASS") == row[f"pass_{c['column']}"]


def test_f101_cell_scales_with_diameter():
    """A cell holds at another D with M scaled by (D'/D)^3 and S by (D'/D)^2."""
    D2 = 0.762
    k = D2 / bp.D_M
    row = bp.f101_cell(20.0, 15.0, 400.0, -1000.0, 448.0)
    r2 = pd.dnv_combined_loading_check(D2, D2 / 20.0, pp.MATERIAL_LIBRARY["X65"], 400e3 * k ** 3,
                                       -1000e3 * k ** 2, 0.0, 15.0, "normal")
    assert r2["utilization"] == pytest.approx(row["util_normal"], rel=1e-9, abs=0)


def test_numpy_inputs_give_the_same_cell():
    a = bp.f101_cell(20.0, 10.0, 400.0, 1000.0, 448.0)
    b = bp.f101_cell(np.int64(20), np.float64(10.0), np.int64(400), np.int64(1000), np.int64(448))
    assert a == b
    c = bp.api_cell(20.0, 10.0, 0.002, 0.005, 448.0)
    d = bp.api_cell(np.int64(20), np.int64(10), np.float64(0.002), np.float64(0.005), np.int64(448))
    assert c == d


def test_lookup_checked_refuses_bad_points(f101_small):
    good = {"D_t": 20.0, "p_e_mpa": 10.0, "m_knm": 400.0, "s_kn": 0.0, "smys_mpa": 358.0}
    res = bp.lookup_checked(f101_small, ["util_normal"], **good)
    assert res.values["util_normal"] == pytest.approx(f101_small[f101_small.index[
        (20.0, 10.0, 400.0, 0.0, 358.0)]]["util_normal"], rel=1e-12, abs=0)
    np_point = dict(good, D_t=np.int64(20), m_knm=np.int64(400))
    assert bp.lookup_checked(f101_small, ["util_normal"], **np_point).values == res.values
    for axis, bad in (("D_t", math.nan), ("p_e_mpa", math.inf), ("m_knm", True),
                      ("D_t", 0.0), ("p_e_mpa", -1.0), ("smys_mpa", np.bool_(True))):
        with pytest.raises(ValueError):
            bp.lookup_checked(f101_small, ["util_normal"], **dict(good, **{axis: bad}))
    with pytest.raises(KeyError):
        bp.lookup_checked(f101_small, ["util_normal"], D_t=20.0)


def test_unknown_axis_is_refused():
    with pytest.raises(KeyError):
        bp.build_f101_table({"diameter": [1.0]}, refine=False)


def test_every_accepted_probe_has_a_known_cause():
    for rec in bp.range_probes():
        if not rec["refused"]:
            assert rec["cause"] in bp.KNOWN_CAUSES, rec


def test_summary_matches_the_hand_cells_and_deckhand():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    for h in s["f101"]["hand_cells"] + s["api"]["hand_cells"]:
        assert h["rel_diff"] < 1e-5 and h["table_node"]
    assert s["api"]["deckhand"]["max_rel_diff_utilisation"] == 0.0
    assert s["api"]["deckhand"]["pass_fail_agree"] == s["api"]["deckhand"]["cells"]
    assert set(s["f101"]["breaks_by_cause"]) <= set(bp.KNOWN_CAUSES)
    assert s["api"]["breaks_total"] == 0


# -- Every boolean column is categorical (review round 2, point 1) -------------
def _bool_columns(table):
    return {c for r in table for c, v in r.items() if isinstance(v, (bool, np.bool_))}


def test_every_boolean_column_is_a_flag(f101_small, api_small):
    for table in (f101_small, api_small):
        bools = _bool_columns(table)
        assert bools <= set(table.flags), bools - set(table.flags)
        assert not bools & set(table.outputs)
    assert {"ref_pass_low", "ref_pass_normal", "ref_pass_high", "in_lcc_d_t_range"} <= set(f101_small.flags)


def test_changing_reference_verdict_is_not_trusted():
    """All module flags pass at 10 and 12.5 MPa; the high-class reference flips."""
    t = bp.build_f101_table(dict(D_t=[30], p_e_mpa=[10, 12.5], m_knm=[0], s_kn=[0], smys_mpa=[448]),
                            refine=False)
    p = dict(D_t=30, p_e_mpa=11, m_knm=0, s_kn=0, smys_mpa=448)
    direct = bp.f101_cell(**p)
    assert direct["pass_high"] and not direct["ref_pass_high"]
    q = bp.lookup_checked(t, **p)
    assert not q.trusted
    assert "ref_pass_high" in q.flag_boundary
    assert "ref_pass_high" not in q.values  # never averaged into a fraction
    assert q.flags["pass_high"] is True  # the module flag is uniform over the cell


def test_changing_range_flag_is_not_trusted():
    """D/t 46 lies between 45 (inside the criterion) and sqrt(45 x 60) (outside)."""
    hi = math.sqrt(45.0 * 60.0)
    t = bp.build_f101_table(dict(D_t=[45.0, hi], p_e_mpa=[0], m_knm=[0], s_kn=[0], smys_mpa=[448]),
                            refine=False)
    q = bp.lookup_checked(t, D_t=46.0, p_e_mpa=0, m_knm=0, s_kn=0, smys_mpa=448)
    assert not q.trusted and "in_lcc_d_t_range" in q.flag_boundary
    assert "in_lcc_d_t_range" not in q.values
    q = bp.lookup_checked(t, D_t=np.int32(45), p_e_mpa=np.int32(0), m_knm=0, s_kn=0, smys_mpa=448)
    assert q.trusted and q.flags["in_lcc_d_t_range"] is True


def test_lookup_checked_refuses_flag_and_missing_outputs(f101_small):
    p = {"D_t": 20.0, "p_e_mpa": 10.0, "m_knm": 400.0, "s_kn": 0.0, "smys_mpa": 358.0}
    with pytest.raises(ValueError, match="flag"):
        bp.lookup_checked(f101_small, ["ref_pass_high"], **p)
    with pytest.raises(KeyError):
        bp.lookup_checked(f101_small, ["no_such_column"], **p)
    with pytest.raises(ValueError):
        bp.lookup_checked(f101_small, ["util_normal"], **dict(p, s_kn=np.float32("nan")))


# -- Worst case of the form disagreement (review round 2, point 2) -------------
def test_worst_case_cell_reference_values():
    """At D/t 30, 15 MPa, X65 and no load the module passes every class at q = 0.998394."""
    row = bp.f101_cell(30, 15, 0, 0, 448)
    q = 15.0 / row["p_c_mpa"]
    assert row["p_c_mpa"] == pytest.approx(15.0241313, rel=1e-8, abs=0)
    assert q == pytest.approx(0.99839383, rel=1e-7, abs=0)
    assert all(row[f"pass_{sc}"] for sc in bp.SAFETY_CLASSES)
    assert row["ref_util_normal"] == pytest.approx(1.311 * q, rel=1e-6, abs=0)  # 1.308894
    assert row["ref_util_high"] == pytest.approx(1.449 * q, rel=1e-6, abs=0)  # 1.446673


def test_summary_reports_overall_and_restricted_maxima():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))["f101"]
    overall = s["max_reference_util_where_module_passes"]
    restricted = s["max_reference_util_where_module_passes_in_criterion_range"]
    for sc in bp.SAFETY_CLASSES:
        assert restricted[sc]["value"] <= overall[sc] + 1e-15
        row = bp.f101_cell(**restricted[sc]["inputs"])
        assert row[f"ref_util_{sc}"] == pytest.approx(restricted[sc]["value"], rel=1e-12, abs=0)
        assert row[f"pass_{sc}"] and 15.0 <= restricted[sc]["inputs"]["D_t"] <= 45.0
    assert overall["high"] == pytest.approx(1.446673, abs=1e-6)
