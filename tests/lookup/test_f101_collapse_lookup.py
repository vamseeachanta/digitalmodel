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
    # p_c 15.0359 MPa on t2; module sqrt((1.138*1.15*0.4)^2 + (10/15.0359)^2),
    # reference sqrt((1.311*0.4)^2 + (1.311*10/15.0359)^2).
    assert r["p_c_mpa"] == pytest.approx(15.0359, abs=6e-5)
    assert r["reference_util"] == pytest.approx(1.0175, abs=6e-5)
    if r["module_pass"] == r["reference_pass"]:
        pytest.skip("combined pressure term now carries gamma_m gamma_SC")
    assert r["module_util"] == pytest.approx(0.8464, abs=6e-5)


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
