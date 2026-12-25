"""DNV-ST-F101 collapse, propagation and combined-loading lookup tables (pilot P14).

The small grids below run in well under a second. Collapse and propagation
break no invariant, and the two implementations agree in every cell. Since
#5984 (gamma_m gamma_SC on the external-pressure term) and #6112 (gamma_SC for
the other limit states on the moment term), the combined-loading check breaks
no invariant either: with no moment it equals the collapse check, and it agrees
with ``local_buckling_lcc`` in every cell (docs/lookup/f101_collapse/README.md).
Any break fails.
"""

from __future__ import annotations

import warnings

import pytest

from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.lookup import check, lookup, spread
from digitalmodel.lookup import f101_collapse as fc


# Hand calculation in docs/lookup/f101_collapse/README.md (Table 4): f_y = 0.96 SMYS,
# p_el = 2E/(1-nu^2) (t/D)^3, p_p = 2 f_y alpha_fab t/D, p_c the root of
# (p - p_el)(p^2 - p_p^2) = p p_el p_p f0 D/t in (0, min(p_el, p_p)),
# p_pr = 35 f_y alpha_fab (t/D)^2.5; utilisations at p_e = 10 MPa, gamma 1.15 x 1.14.
HAND = [
    # D/t, f0, SMYS, alpha_fab: p_c, p_pr, collapse util, propagation util
    ((20.0, 0.005, 450.0, 1.0), (37.3599, 8.4523, 0.3509, 1.5511)),
    ((30.0, 0.01, 360.0, 0.93), (12.4301, 2.2820, 1.0547, 5.7449)),
    ((45.0, 0.02, 450.0, 0.85), (3.8651, 0.9461, 3.3919, 13.8568)),
    ((12.0, 0.03, 555.0, 1.0), (69.6844, 37.3834, 0.1881, 0.3507)),
    ((60.0, 0.0025, 245.0, 0.93), (1.9267, 0.2745, 6.8043, 47.7521)),
]


@pytest.fixture(scope="module")
def collapse_table():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return fc.build_collapse_table(
            [10.0, 20.0, 45.0, 60.0], [0.0, 0.005, 0.03], [245.0, 555.0], [0.85, 1.0],
            refine=False)


@pytest.fixture(scope="module")
def combined_table():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return fc.build_combined_table([15.0, 30.0, 45.0], [0.0, 10.0, 30.0],
                                       [0.0, 0.4, 1.0], refine=False)


def _broken(report):
    return {name for name, n in report.counts().items() if n}


def test_collapse_and_propagation_break_no_invariant(collapse_table):
    report = check(collapse_table, fc.collapse_invariants())
    assert _broken(report) == set(), _broken(report)
    assert report.checked["p_c_mpa non-increasing in D/t"] > 0


def test_combined_breaks_no_invariant(combined_table):
    report = check(combined_table, fc.combined_invariants())
    assert _broken(report) == set(), _broken(report)
    assert report.checked[fc.COMBINED_VS_COLLAPSE] > 0


def test_combined_without_moment_equals_the_collapse_check(collapse_table):
    # Before #5984 the ratio was 1 / (1.15 x 1.14) = 0.7628 in every cell.
    for r in collapse_table:
        assert r["combined_util_no_moment"] == pytest.approx(r["collapse_util"], rel=1e-12)


@pytest.mark.parametrize("cell, expected", HAND)
def test_hand_calculated_cells(cell, expected):
    D_t, f0, smys, af = cell
    r = fc.collapse_cell(D_t, f0, smys, af)
    got = (r["p_c_mpa"], r["p_pr_mpa"], r["collapse_util"], r["propagation_util"])
    for g, e in zip(got, expected):
        assert g == pytest.approx(e, abs=6e-5)
    assert r["p_c_st_mpa"] == pytest.approx(r["p_c_mpa"], abs=2e-6)
    assert r["f_0_used"] == max(f0, 0.005)


def test_hand_calculated_combined_cell():
    r = fc.combined_cell(30.0, 10.0, 0.4)
    # p_c 15.0359 MPa on t2; module and reference both
    # sqrt((1.311*0.4)^2 + (1.311*10/15.0359)^2) = 1.0175, a fail. Before #5984
    # the module gave sqrt((1.311*0.4)^2 + (10/15.0359)^2) = 0.8469, a pass.
    assert r["p_c_mpa"] == pytest.approx(15.0359, abs=6e-5)
    assert r["reference_util"] == pytest.approx(1.0175, abs=6e-5)
    assert r["module_util"] == pytest.approx(r["reference_util"], rel=1e-12)
    assert not r["module_pass"] and not r["reference_pass"]


def test_cell_is_a_direct_call():
    r = fc.collapse_cell(25.0, 0.01, 450.0, 0.93)
    t = fc.D_M / 25.0
    assert r["p_c_mpa"] == cc.collapse_pressure(fc.D_M, t, 0.96 * 450.0, fc.E_MPA, 0.01,
                                                fc.NU, 0.93)
    assert r["p_pr_mpa"] == cc.propagation_pressure(fc.D_M, t, 0.96 * 450.0, 0.93)


def test_lookup_and_spread_bracket_the_direct_call(collapse_table):
    point = {"D_t": 15.0, "ovality": 0.015, "smys_mpa": 245.0, "alpha_fab": 1.0}
    res = lookup(collapse_table, point, ["p_c_mpa"])
    # Propagation fails between D/t 10 and 20 here; collapse passes at both corners.
    assert not res.outside_grid and "collapse_pass" not in res.flag_boundary
    assert res.flags["collapse_pass"]
    across = lookup(collapse_table, dict(point, D_t=30.0), ["p_c_mpa"])
    assert "collapse_pass" in across.flag_boundary and not across.trusted
    direct = fc.collapse_cell(**point)["p_c_mpa"]
    s = spread(collapse_table, point, "p_c_mpa", hold=("smys_mpa", "alpha_fab"))
    assert s["min"] <= direct <= s["max"]
    assert s["min"] <= res.values["p_c_mpa"] <= s["max"]


def test_refinement_adds_cells_where_the_pass_flag_flips():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        t = fc.build_collapse_table([20.0, 40.0], [0.005], [450.0], [1.0], max_cells=40)
    assert len(t) > 2 and t.meta["refine_passes"] >= 1
    flips = [d for d in t.axes["D_t"] if 20.0 < d < 40.0]
    assert flips  # collapse at 10 MPa passes at D/t 20 and fails at 40


# --- Review round 2: the disagreement split and the solver precision ---

# Before #5984 and #6112 the strategy passed these three cells, which
# local_buckling_lcc fails, even with its pressure term carrying 1.15 x 1.14
# (0.999210, 0.999882, 0.999271), because its moment multiplier was
# 1.15 x 1.138. Now it gives the comparator's utilisation.
MOMENT_CELLS = [
    # D/t, p_e, M/M_p: p_c MPa, comparator util
    ((16.25, 15.0, 0.7), (49.285881, 1.000686)),
    ((17.5, 13.75, 0.7), (44.989249, 1.001358)),
    ((18.75, 12.5, 0.7), (41.055834, 1.000747)),
]


def _bisect_pc(D_t, f0, smys, af, n=80):
    """Characteristic collapse by plain bisection, written without the repository code."""
    f_y = 0.96 * smys
    p_el = 2 * fc.E_MPA / (1 - fc.NU ** 2) / D_t ** 3
    p_p = 2 * f_y * af / D_t
    k = p_el * p_p * max(f0, 0.005) * D_t
    lo, hi = 0.0, min(p_el, p_p)
    for _ in range(n):
        mid = 0.5 * (lo + hi)
        if (mid - p_el) * (mid * mid - p_p * p_p) - k * mid > 0:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


@pytest.mark.parametrize("cell, expected", MOMENT_CELLS)
def test_former_moment_disagreements_now_agree(cell, expected):
    r = dict(zip(("D_t", "p_e_mpa", "m_ratio"), cell), **fc.combined_cell(*cell))
    p_c, u_ref = expected
    assert r["p_c_mpa"] == pytest.approx(p_c, abs=1e-6)
    assert r["reference_util"] == pytest.approx(u_ref, abs=1e-6)
    assert r["module_util"] == pytest.approx(r["reference_util"], rel=1e-9)
    assert not r["module_pass"] and not r["reference_pass"]
    s = fc.split_disagreements([r])
    assert s["cells"] == 0
    assert s["moment_multiplier_strategy"] == pytest.approx(1.15 * 1.14, rel=1e-12)
    assert s["multiplier_comparator"] == pytest.approx(1.15 * 1.14, rel=1e-12)


def test_hand_combined_cell_is_no_longer_a_disagreement():
    r = dict(D_t=30.0, p_e_mpa=10.0, m_ratio=0.4, **fc.combined_cell(30.0, 10.0, 0.4))
    assert fc.split_disagreements([r])["cells"] == 0


def test_split_disagreements_unusual_inputs():
    np = pytest.importorskip("numpy")
    base = {"module_pass": np.bool_(True), "reference_pass": np.bool_(False),
            "m_ratio": np.int32(0), "pe_over_pc": np.float64(0.8)}
    s = fc.split_disagreements([base, dict(base, pe_over_pc=float("nan")),
                                dict(base, module_pass=False)])
    # 1.311 x 0.8 = 1.0488 > 1, so the pressure term alone explains the first row.
    assert (s["cells"], s["pressure_factor_explains"], s["not_evaluated"]) == (2, 1, 1)
    with pytest.raises(KeyError, match="pe_over_pc"):
        fc.split_disagreements([{"module_pass": True, "reference_pass": False, "m_ratio": 0.1}])
    assert fc.split_disagreements([])["cells"] == 0


def test_split_disagreements_needs_both_flags_on_every_row():
    # Second-reader repro: zero moment and pressure give utilisation 0 in both
    # checks, so a row without reference_pass is not a disagreement.
    good = dict(module_pass=True, reference_pass=True, m_ratio=0, pe_over_pc=0)
    incomplete = dict(module_pass=True, m_ratio=0, pe_over_pc=0)
    s = fc.split_disagreements([good, incomplete])
    assert (s["cells"], s["moment_factor_also_needed"], s["not_evaluated"]) == (0, 0, 1)
    flip = dict(module_pass=True, reference_pass=False, m_ratio=0, pe_over_pc=0.8)
    bad = [dict(flip, reference_pass=None), dict(flip, reference_pass=float("nan")),
           dict(flip, module_pass="True"), dict(flip, reference_pass=0.0),
           dict(flip, module_pass=2), {k: v for k, v in flip.items() if k != "module_pass"}]
    s = fc.split_disagreements([flip, good] + bad)
    assert (s["cells"], s["pressure_factor_explains"], s["not_evaluated"]) == (1, 1, 6)


def test_split_disagreements_accepts_numpy_and_integer_flags():
    np = pytest.importorskip("numpy")
    rows = [dict(module_pass=np.bool_(True), reference_pass=np.int32(0),
                 m_ratio=np.int32(0), pe_over_pc=np.float32(0.8)),
            dict(module_pass=1, reference_pass=np.int64(0), m_ratio=0.0, pe_over_pc=0.5)]
    s = fc.split_disagreements(rows)
    # 1.311 x 0.8 = 1.0488 > 1; 1.311 x 0.5 = 0.6555 <= 1.
    assert (s["cells"], s["pressure_factor_explains"], s["moment_factor_also_needed"],
            s["not_evaluated"]) == (2, 1, 1, 0)
    with pytest.raises(KeyError, match="reference_pass"):
        fc.split_disagreements([{"module_pass": True, "m_ratio": 0, "pe_over_pc": 0}])


def test_cubic_root_and_strategy_precision_are_reported_separately():
    rows = [fc.collapse_cell(*cell) for cell, _ in HAND]
    for (cell, _), r in zip(HAND, rows):
        exact = _bisect_pc(*cell)
        assert abs(r["p_c_mpa"] / exact - 1) < 1e-13  # cubic root: rounding level
        assert abs(r["p_c_st_mpa"] / exact - 1) < 1e-7  # strategy: 1 Pa bracket
    # Fifth cell: 80 bisections give 1.926719306314600, the strategy 1.926719410952195 MPa.
    assert _bisect_pc(*HAND[4][0]) == pytest.approx(1.926719306314600, rel=1e-14)
    assert rows[4]["p_c_st_mpa"] == pytest.approx(1.926719410952195, rel=1e-12)
    a = fc.solver_agreement(rows)
    assert a["cells"] == 5 and a["decision_changes"] == 0
    assert 5.4e-8 < a["max_rel"] < 5.5e-8 and a["max_abs_mpa"] < 2e-6


def test_solver_agreement_unusual_inputs():
    np = pytest.importorskip("numpy")
    rows = [{"p_c_mpa": np.int32(13), "p_c_st_mpa": np.float64(13.1)},
            {"p_c_mpa": float("nan"), "p_c_st_mpa": 1.0},
            {"p_c_mpa": 0, "p_c_st_mpa": 0}]
    a = fc.solver_agreement(rows)
    # Demand 10 x 1.311 = 13.11 MPa: 13 fails, 13.1 fails, so no decision change.
    assert (a["cells"], a["not_evaluated"], a["decision_changes"]) == (1, 2, 0)
    assert a["max_abs_mpa"] == pytest.approx(0.1)
    flip = fc.solver_agreement([{"p_c_mpa": 13.0, "p_c_st_mpa": 13.2}])
    assert flip["decision_changes"] == 1
    with pytest.raises(KeyError, match="p_c_st_mpa"):
        fc.solver_agreement([{"p_c_mpa": 1.0}])


def test_committed_summary_matches_the_current_code():
    # The committed summary.json is public text; it went stale once (#6113
    # round 4: 19,635 breaks and a passing hand cell after #5984 was fixed).
    import json
    from pathlib import Path

    path = Path(__file__).resolve().parents[2] / "docs/lookup/f101_collapse/summary.json"
    summary = json.loads(path.read_text(encoding="utf-8"))
    for table in ("collapse", "combined"):
        for grid in ("base_grid", "refined_grid"):
            assert summary[table][grid]["violating_cells"] == 0, (table, grid)
    assert summary["combined_module_pass_reference_fail"]["cells"] == 0
    for x in summary["combined_over_collapse_util_no_moment"]:
        assert x == pytest.approx(1.0, rel=1e-12)
    hand = summary["hand_combined"]
    live = fc.combined_cell(hand["D_t"], hand["p_e_mpa"], hand["m_ratio"])
    for key in ("module_util", "reference_util", "collapse_util", "p_c_mpa"):
        assert hand[key] == pytest.approx(live[key], rel=1e-12), key
    assert hand["module_pass"] == live["module_pass"]
    for cell in summary["hand_cells"]:
        args = (cell["D_t"], cell["ovality"], cell["smys_mpa"], cell["alpha_fab"])
        assert cell["combined_util_no_moment"] == pytest.approx(
            fc.collapse_cell(*args)["combined_util_no_moment"], rel=1e-12)
    split = summary["combined_disagreement_split"]["refined"]
    assert split["moment_multiplier_strategy"] == pytest.approx(1.15 * 1.14, rel=1e-12)
