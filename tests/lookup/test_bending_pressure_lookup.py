"""Tests of the bending with external pressure lookup tables (P14 module 20).

The tests ask that every invariant break and every accepted probe has a known
cause. Since #6415 the F101 function evaluates the DNV-OS-F101 (October 2013)
Sec. 5 D607 external-overpressure form and refuses D/t below 15, so the F101
table has no break; the legacy screen is kept only in ``split_disagreements``.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import bending_pressure as bp
from digitalmodel.lookup.invariants import Violation, check
from digitalmodel.lookup.table import read_csv, save
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as pd

ROOT = Path(__file__).resolve().parents[2]
DECKHAND = Path(__file__).parent / "data" / "bending_pressure_deckhand_cells.json"
SUMMARY = ROOT / "docs" / "lookup" / "bending_pressure" / "summary.json"

# Hand calculations of docs/lookup/bending_pressure/README.md (6 significant
# figures): UF of the D607 form, which the module and the reference now share.
HAND_F101 = [
    ((20.0, 0.0, 400.0, 0.0, 448.0), "normal", 0.632305, 0.632305),
    ((20.0, 20.0, 0.0, 0.0, 448.0), "normal", 0.496011, 0.496011),
    ((30.0, 0.0, 0.0, 3000.0, 358.0), "high", 2.01202, 2.01202),
    ((15.0, 30.0, 700.0, -1000.0, 482.0), "low", 1.25560, 1.25560),
    ((20.0, 20.0, 400.0, 0.0, 448.0), "normal", 1.12832, 1.12832),
]
HAND_API = [
    ((20.0, 10.0, 0.002, 0.005, 448.0), "seamless_installation", 0.739575),
    ((40.0, 5.0, 0.001, 0.01, 358.0), "dsaw_in_place", 1.70563),
]

SMALL_F101 = {
    "D_t": [15.0, 20.0, 45.0, 100.0],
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
    assert rep.ok, rep.counts()  # no break since #6415


def test_thin_wall_cause_needs_a_cell_below_d_t_3():
    cells = [{"D_t": 3.0}, {"D_t": 4.0}]
    v = Violation("util_low non-decreasing in D/t (thinner wall)", cells, "")
    assert bp.known_cause(v) is None
    v = Violation("util_low non-decreasing in D/t (thinner wall)", [{"D_t": 2.5}, {"D_t": 3.0}], "")
    assert bp.known_cause(v) == "thin_wall_plastic_moment"


def test_module_refuses_d_t_below_15_and_m_p_falls_with_thinner_wall():
    """#6369: the thin-wall cells (D/t 2.2, 2.5) are refused; above 15, M_p falls with t."""
    mat = pp.MATERIAL_LIBRARY["X65"]
    for r in (2.2, 2.5, 14.9):
        with pytest.raises(ValueError, match="D/t"):
            bp.f101_cell(r, 0.0, 50.0, -1000.0, 358.0)
    mp = [pd.dnv_combined_loading_check(bp.D_M, bp.D_M / r, mat, 0.0, 0.0, 0.0, 0.0)["M_p"]
          for r in (15.0, 20.0, 45.0, 100.0)]
    assert mp[0] > mp[1] > mp[2] > mp[3]


def test_disagreements_are_explained_by_the_four_differences(f101_small):
    """The legacy terms with all four differences equal the module and reference UF."""
    split = bp.split_disagreements(f101_small)
    assert split["check"] < 1e-12
    for sc in bp.SAFETY_CLASSES:
        assert all(r[f"pass_{sc}"] == r[f"ref_pass_{sc}"] for r in f101_small)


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


def test_default_strength_axes_follow_pipeline_grades():
    assert bp.F101_AXES["smys_mpa"] == bp.API_AXES["smys_mpa"] == [360, 415, 450, 485]


def test_f101_cell_scales_with_diameter():
    """A cell holds at another D with M scaled by (D'/D)^3 and S by (D'/D)^2."""
    D2 = 0.762
    k = D2 / bp.D_M
    row = bp.f101_cell(20.0, 15.0, 400.0, -1000.0, 450.0)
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


def test_every_probe_is_refused():
    """#6370 and #6371: since #6415 the function refuses every probe."""
    assert all(rec["refused"] for rec in bp.range_probes())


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


def test_changing_verdict_is_not_trusted():
    """High class at D/t 30, X65: UF = (1.449 p_e/15.0241)^2 crosses 1 at 10.37 MPa.

    It passes at 10 MPa and fails at 12.5 MPa; the module and reference flags
    flip together, so a point between them is not trusted.
    """
    t = bp.build_f101_table(dict(D_t=[30], p_e_mpa=[10, 12.5], m_knm=[0], s_kn=[0], smys_mpa=[448]),
                            refine=False)
    p = dict(D_t=30, p_e_mpa=11, m_knm=0, s_kn=0, smys_mpa=448)
    direct = bp.f101_cell(**p)
    assert not direct["pass_high"] and not direct["ref_pass_high"]
    q = bp.lookup_checked(t, **p)
    assert not q.trusted
    assert {"pass_high", "ref_pass_high"} <= set(q.flag_boundary)
    assert "ref_pass_high" not in q.values  # never averaged into a fraction
    assert q.flags["pass_low"] is True  # low class: UF 0.634 and 0.990, uniform over the cell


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
    """#6368 worst cell, D/t 30, 15 MPa, X65, no load: the legacy q = 0.998394 passed.

    The module now gives UF = (gamma_m gamma_SC q)^2 and fails every class.
    """
    row = bp.f101_cell(30, 15, 0, 0, 448)
    q = 15.0 / row["p_c_mpa"]
    assert row["p_c_mpa"] == pytest.approx(15.0241313, rel=1e-8, abs=0)
    assert q == pytest.approx(0.99839383, rel=1e-7, abs=0)
    assert not any(row[f"pass_{sc}"] for sc in bp.SAFETY_CLASSES)
    assert row["util_normal"] == pytest.approx((1.311 * q) ** 2, rel=1e-6, abs=0)
    assert row["util_high"] == pytest.approx((1.449 * q) ** 2, rel=1e-6, abs=0)
    assert row["ref_util_high"] == pytest.approx(row["util_high"], rel=1e-14, abs=0)


def test_summary_reports_no_disagreement_and_the_legacy_split():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))["f101"]
    assert s["breaks_total"] == 0
    assert s["axes"]["D_t"]["min"] == 15.0
    for sc in bp.SAFETY_CLASSES:
        assert s["module_pass_reference_fail"][sc] == 0
        assert s["reference_pass_module_fail"][sc] == 0
        assert s["pass_cells"][sc] == s["reference_pass_cells"][sc]
        assert s["disagreement_split"]["by_class"][sc]["cells"] > 0  # the legacy screen's record
    assert s["disagreement_split"]["check"] < 1e-12

@pytest.mark.parametrize("cell,build,point", [
    (bp.f101_cell, bp.build_f101_table, dict(D_t=20, p_e_mpa=0, m_knm=0, s_kn=-1000, smys_mpa=448)),
    (bp.api_cell, bp.build_api_table, dict(D_t=20, p_e_mpa=0, strain=0, ovality=0, smys_mpa=448)),
])
def test_cells_grids_and_lookups_validate_before_conversion(cell, build, point):
    grid = {k: [v] for k, v in point.items()}
    table = build(grid, refine=False)
    assert bp.lookup_checked(table, **point).trusted
    for axis, value in point.items():
        invalid = [True, np.bool_(False), None, str(value), "", [], math.nan, math.inf, 10**500]
        if axis != "s_kn":
            invalid.append(-1)
        if axis in ("D_t", "smys_mpa"):
            invalid.append(0)
        for bad in invalid:
            p = {**point, axis: bad}
            with pytest.raises(ValueError, match=axis):
                cell(**p)
            with pytest.raises(ValueError, match=axis):
                build({**grid, axis: [bad]}, refine=False)
            with pytest.raises(ValueError, match=axis):
                bp.lookup_checked(table, **p)
    with pytest.raises(ValueError, match="p_i_mpa"):
        bp.lookup_checked(table, **point, p_i_mpa=20)
    assert not bp.lookup_checked(table, **dict(point, p_e_mpa=1e308)).trusted


@pytest.mark.parametrize("strength", [1e308, 1e-323, 1e-320])
def test_api_cannot_pass_with_invalid_capacity_or_nonfinite_result(strength):
    with pytest.raises(ValueError):
        bp.api_cell(20, 40, 0, 0, strength)


@pytest.mark.parametrize("ovality", [1, 2])
def test_api_ovality_requires_positive_minor_diameter(ovality):
    # (Dmax - Dmin) / (Dmax + Dmin) < 1 for positive diameters.
    point = dict(D_t=20, p_e_mpa=0, strain=0.0001, ovality=0.01, smys_mpa=448)
    grid = {key: [value] for key, value in point.items()}
    table = bp.build_api_table(grid, refine=False)
    # Eq. 13 at zero pressure, 3.33 * 0.0001 / 0.025 * (1 + 20 * 0.01).
    assert table[0]["util_seamless_installation"] == pytest.approx(0.015984)
    bad = dict(point, ovality=ovality)
    with pytest.raises(ValueError, match="ovality"):
        bp.api_cell(**bad)
    with pytest.raises(ValueError, match="ovality"):
        bp.build_api_table(dict(grid, ovality=[ovality]), refine=False)
    with pytest.raises(ValueError, match="ovality"):
        bp.lookup_checked(table, **bad)


@pytest.mark.parametrize("build,loads,flag", [
    (bp.build_api_table, dict(strain=[0], ovality=[0]), "pass_seamless_installation"),
    (bp.build_f101_table, dict(m_knm=[0], s_kn=[0]), "pass_normal"),
])
@pytest.mark.parametrize("bad", [{0: 40}, None, False, 0, np.array(0.0)])
def test_pressure_grid_requires_coordinates(build, loads, flag, bad):
    grid = dict(D_t=[20], smys_mpa=[448], **loads)
    # 40 MPa exceeds both collapse pressures: API 35.19159 MPa at zero ovality,
    # F101 37.22948 MPa at its fixed ovality f_0 = 0.005. Row index 0 would pass.
    assert not build(dict(grid, p_e_mpa=[40]), refine=False)[0][flag]
    with pytest.raises(ValueError, match="p_e_mpa"):
        build(dict(grid, p_e_mpa=bad), refine=False)


def test_assumed_api_factors_under_separate_loads():
    # At D/t = 20, epsilon_b = 1/40. Zero ovality removes the reduction.
    bending = bp.api_cell(20, 0, 0.001, 0, 448)
    assert bending["util_seamless_installation"] == pytest.approx(3.33 * 0.001 / 0.025)
    assert bending["util_seamless_in_place"] == pytest.approx(2.0 * 0.001 / 0.025)

    # Pressure alone isolates the assumed collapse factors at nonzero ovality.
    pressure = bp.api_cell(20, 40, 0, 0.01, 448)
    ratio = 40 / 35.191590 * (1 + 20 * 0.01)
    assert pressure["util_seamless_installation"] == pytest.approx(ratio / 0.7)
    assert pressure["util_dsaw_installation"] == pytest.approx(ratio / 0.6)


def test_api_geometry_limits_and_pressure_sign():
    assert bp.api_cell(50, 0, 0, 0, 448)["pass_seamless_installation"]
    for ratio in (2, 50.01):
        with pytest.raises(ValueError):
            bp.api_cell(ratio, 0, 0, 0, 448)
    with pytest.raises(ValueError, match="p_e_mpa"):
        bp.api_cell(20, -5, 0, 0, 448)


def test_axial_limit_excludes_equality_and_invalid_capacities():
    for ratio in (15, 45):
        row = dict(D_t=ratio, s_p_kn=1000, s_kn=-390)
        assert bp.in_criterion_range(row)
        for force in (-400, 400):
            assert not bp.in_criterion_range(dict(row, s_kn=force))
        for capacity in (0, -1, math.inf, True, "1000"):
            with pytest.raises(ValueError, match="s_p_kn"):
                bp.in_criterion_range(dict(row, s_p_kn=capacity))


def test_disagreements_count_each_class_in_a_single_pass():
    # H6 passes the legacy screen and fails the normal-class reference.
    row = dict(D_t=20, p_e_mpa=20, m_knm=400, s_kn=0, smys_mpa=448)
    row.update(bp.f101_cell(**row))
    split = bp.split_disagreements(iter([row]))
    assert split["by_class"]["normal"]["cells"] == 1
    assert split["by_class"]["normal"]["P"] == 1


def test_invalid_controls_cannot_disable_checks_or_cell_cap():
    for bad in (math.nan, math.inf, True, -1, "1"):
        with pytest.raises(ValueError):
            bp.AbsMonotone("util_normal", "s_kn", rel_tol=bad)
        for build, grid in ((bp.build_f101_table, SMALL_F101), (bp.build_api_table, SMALL_API)):
            with pytest.raises(ValueError, match="max_cells"):
                build(grid, refine=False, max_cells=bad)
    with pytest.raises(ValueError, match="refine"):
        bp.build_api_table(SMALL_API, refine="False")
    with pytest.raises(ValueError, match="with_reference"):
        bp.f101_invariants(with_reference=None)


def test_accuracy_requires_positive_sample_size(api_small):
    from scripts.lookup import build_bending_pressure_tables as builder

    for n in (0, -1, False):
        with pytest.raises(ValueError, match="positive"):
            builder.accuracy(api_small, bp.api_cell, "util_seamless_installation", n, None)

def test_axial_limit_excludes_equality_after_rounding():
    # The saved capacity already includes alpha_U. Equality is excluded even one ulp below.
    row = bp.f101_cell(15, 0, 0, 0, 413)
    for sign in (-1, 1):
        assert bp.in_criterion_range(dict(row, D_t=15, s_kn=sign * 0.39 * row["s_p_kn"]))
        force = sign * math.nextafter(0.4 * row["s_p_kn"], 0.0)
        assert not bp.in_criterion_range(dict(row, D_t=15, s_kn=force))


def test_axial_range_refuses_pre_change_csv(tmp_path):
    """The old SMYS capacity puts 3,000 kN on the wrong side of the D607 limit."""
    grid = dict(D_t=[20], p_e_mpa=[10], m_knm=[400], s_kn=[3000], smys_mpa=[482])
    table = bp.build_f101_table(grid, refine=False)
    current = read_csv(save(table, tmp_path / "current")["csv"])[0]
    # DNV-OS-F101 (October 2013), Sec. 5 D605 Eq. 5.20 and Table 5-4.
    d, t = 0.3239, 0.3239 / 20
    old_sp = 482e3 * math.pi * (d - t) * t
    assert current["s_p_kn"] == pytest.approx(0.96 * old_sp, rel=1e-12)
    assert 3000 / old_sp < 0.4 < 3000 / current["s_p_kn"]
    assert not bp.in_criterion_range(current)

    # Change only S_p so an unrelated column cannot account for the refusal.
    table[0]["s_p_kn"] = old_sp
    legacy = read_csv(save(table, tmp_path / "legacy")["csv"])[0]
    with pytest.raises(ValueError, match="s_p_kn.*rebuild"):
        bp.in_criterion_range(legacy)


def test_axial_range_requires_valid_strength_on_table_rows():
    point = dict(D_t=20, p_e_mpa=10, m_knm=400, s_kn=-1000, smys_mpa=482)
    row = {**{k: np.int32(v) for k, v in point.items()}, **bp.f101_cell(**point)}
    assert bp.in_criterion_range(row)
    for bad in (None, math.nan, math.inf, 0, -1, True, np.bool_(False), np.ma.masked,
                np.timedelta64(1, "D"), np.datetime64("2020-01-01"), 1j, "bad"):
        with pytest.raises(ValueError, match="smys_mpa"):
            bp.in_criterion_range({**row, "smys_mpa": bad})
    missing = {k: v for k, v in row.items() if k != "smys_mpa"}
    with pytest.raises(KeyError, match="smys_mpa"):
        bp.in_criterion_range(missing)


def test_disagreement_check_cannot_report_zero_error_for_missing_data():
    row = dict(D_t=20, p_e_mpa=20, m_knm=400, s_kn=0, smys_mpa=448)
    row.update(bp.f101_cell(**row))
    for field in ("p_c_mpa", "s_p_kn", "util_normal", "ref_util_normal", "m_knm"):
        with pytest.raises(ValueError, match=field):
            bp.split_disagreements([{**row, field: math.nan}])


def test_disagreements_refuse_pre_change_csv(tmp_path):
    """Reproduce the old SMYS capacities and square-root columns through CSV."""
    grid = dict(D_t=[15], p_e_mpa=[1.25], m_knm=[550], s_kn=[-1000], smys_mpa=[358])
    table = bp.build_f101_table(grid, refine=False)
    row = table[0]
    assert row["util_normal"] == pytest.approx(1.2064887304)
    current = read_csv(save(table, tmp_path / "current")["csv"])
    assert bp.split_disagreements(current)["by_class"]["normal"]["cells"] == 0

    # Before #6415, M_p = SMYS (D-t)^2 t and S_p = SMYS pi (D-t) t.
    d, t = 0.3239, 0.3239 / 15
    row["m_p_knm"] = 358e3 * (d - t) ** 2 * t
    row["s_p_kn"] = 358e3 * math.pi * (d - t) * t
    for sc, gamma in zip(bp.SAFETY_CLASSES, (1.046, 1.138, 1.308)):
        g = 1.15 * gamma
        u = math.hypot(g * 550 / row["m_p_knm"], g * 1000 / row["s_p_kn"], 1.25 / row["p_c_mpa"])
        row[f"util_{sc}"] = u
        row[f"pass_{sc}"] = u <= 1
        row[f"ref_util_{sc}"] = math.sqrt(row[f"ref_util_{sc}"])
    row["util_normal_capped"] = row["util_normal"]
    old = read_csv(save(table, tmp_path / "legacy")["csv"])
    assert old[0]["util_normal"] == pytest.approx(1.0347144810)
    assert old[0]["ref_pass_normal"] is False
    with pytest.raises(ValueError, match="rebuild"):
        bp.split_disagreements(old)


def test_disagreements_validate_each_row_before_counting():
    point = dict(D_t=20, p_e_mpa=20, m_knm=400, s_kn=0, smys_mpa=448)
    row = {**{k: np.int32(v) for k, v in point.items()}, **bp.f101_cell(**point)}
    assert bp.split_disagreements([row])["by_class"]["normal"]["cells"] == 1
    invalid = (True, np.bool_(True), np.ma.masked, math.nan, math.inf, None,
               np.timedelta64(1, "D"), np.datetime64("2020-01-01"), 1j, "bad")
    for key in (*point, "m_p_knm", "s_p_kn", "p_c_mpa", "util_normal", "ref_util_normal"):
        for bad in invalid:
            with pytest.raises(ValueError, match=key):
                bp.split_disagreements([row, {**row, key: bad}])
    for key in ("m_p_knm", "s_p_kn"):
        with pytest.raises(ValueError, match="rebuild"):
            bp.split_disagreements([{**row, key: row[key] / 0.96}])
    for bad in (None, math.nan, np.ma.masked, 0, "False"):
        with pytest.raises(ValueError, match="ref_pass_normal"):
            bp.split_disagreements([{**row, "ref_pass_normal": bad}])
    missing = {k: v for k, v in row.items() if k != "smys_mpa"}
    with pytest.raises(KeyError, match="smys_mpa"):
        bp.split_disagreements([missing, missing])


def test_axial_range_validates_force_even_outside_wall_range():
    row = dict(D_t=np.int32(50), s_p_kn=np.int32(1000), s_kn=np.int32(390))
    assert not bp.in_criterion_range(row)
    for key in row:
        for bad in (None, math.nan, True, np.bool_(False), np.ma.masked, np.timedelta64(1, "D"),
                    np.datetime64("2020-01-01"), 1j, "bad"):
            with pytest.raises(ValueError, match=key):
                bp.in_criterion_range({**row, key: bad})
