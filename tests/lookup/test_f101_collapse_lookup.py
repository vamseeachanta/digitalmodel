"""DNV-ST-F101 collapse, propagation and combined-loading lookup tables (pilot P14).

The small grids below run in well under a second. On main, collapse and
propagation break no invariant, and the two implementations agree in every
cell. The combined-loading check breaks two invariants, because its
external-pressure term has no gamma_m gamma_SC (see
docs/lookup/f101_collapse/README.md). Those two are allowed to break; any other
break fails. When the combined check is fixed the allowed set is still a
superset, so the tests stay green.
"""

from __future__ import annotations

import math
import warnings

import pytest

from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.lookup import check, lookup, spread
from digitalmodel.lookup import f101_collapse as fc

COMBINED_FORM = "module passes only where the Eq. 5.28 form passes"
KNOWN_COMBINED = {fc.COMBINED_VS_COLLAPSE, COMBINED_FORM}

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
    assert _broken(report) <= {fc.COMBINED_VS_COLLAPSE}, _broken(report)
    assert report.checked["p_c_mpa non-increasing in D/t"] > 0


def test_combined_breaks_only_the_known_invariants(combined_table):
    report = check(combined_table, fc.combined_invariants())
    assert _broken(report) <= KNOWN_COMBINED, _broken(report)


def test_combined_without_moment_is_collapse_over_gamma_while_the_defect_stands(collapse_table):
    ratios = {r["combined_util_no_moment"] / r["collapse_util"] for r in collapse_table}
    if all(math.isclose(x, 1.0, rel_tol=1e-6) for x in ratios):
        pytest.skip("combined pressure term now carries gamma_m gamma_SC")
    for x in ratios:
        assert x == pytest.approx(1.0 / (1.15 * 1.14), rel=1e-9)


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
    # p_c 15.0359 MPa on t2; module sqrt((1.14*1.15*0.4)^2 + (10/15.0359)^2)
    # since #6112 (gamma_SC for the other limit states on the moment term),
    # reference sqrt((1.311*0.4)^2 + (1.311*10/15.0359)^2).
    assert r["p_c_mpa"] == pytest.approx(15.0359, abs=6e-5)
    assert r["reference_util"] == pytest.approx(1.0175, abs=6e-5)
    if r["module_pass"] == r["reference_pass"]:
        pytest.skip("combined pressure term now carries gamma_m gamma_SC")
    assert r["module_util"] == pytest.approx(0.8469, abs=6e-5)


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


# --- Review round 2: the split of the 348 disagreements and the solver precision ---

# On the original grid: the strategy passes, local_buckling_lcc fails, and the
# strategy still passes once its pressure term carries 1.15 x 1.14.
MOMENT_CELLS = [
    # D/t, p_e, M/M_p: p_c MPa, pressure-corrected util, comparator util
    ((16.25, 15.0, 0.7), (49.285881, 0.999210, 1.000686)),
    ((17.5, 13.75, 0.7), (44.989249, 0.999882, 1.001358)),
    ((18.75, 12.5, 0.7), (41.055834, 0.999271, 1.000747)),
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
def test_three_disagreements_need_the_moment_multiplier_too(cell, expected):
    r = dict(zip(("D_t", "p_e_mpa", "m_ratio"), cell), **fc.combined_cell(*cell))
    p_c, u_corr, u_ref = expected
    assert r["p_c_mpa"] == pytest.approx(p_c, abs=1e-6)
    assert r["reference_util"] == pytest.approx(u_ref, abs=1e-6)
    if r["module_pass"] == r["reference_pass"]:
        pytest.skip("combined check now agrees with local_buckling_lcc")
    s = fc.split_disagreements([r])
    assert s["moment_factor_also_needed"] == 1 and s["pressure_factor_explains"] == 0
    assert s["moment_cells"][0]["util_pressure_corrected"] == pytest.approx(u_corr, abs=1e-6)
    assert s["moment_multiplier_strategy"] == pytest.approx(1.15 * 1.138, rel=1e-12)
    assert s["multiplier_comparator"] == pytest.approx(1.15 * 1.14, rel=1e-12)


def test_pressure_multiplier_alone_explains_the_hand_combined_cell():
    r = dict(D_t=30.0, p_e_mpa=10.0, m_ratio=0.4, **fc.combined_cell(30.0, 10.0, 0.4))
    s = fc.split_disagreements([r])
    if s["cells"] == 0:
        pytest.skip("combined check now agrees with local_buckling_lcc")
    assert s["pressure_factor_explains"] == 1 and s["moment_factor_also_needed"] == 0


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
