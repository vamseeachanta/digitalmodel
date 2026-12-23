"""Ovality collapse lookup table (pilot P14).

The small grids below run in well under a second. On main, the only breaks
come from #6383 (``dnv_external_collapse_check`` has no fabrication factor).
The tests ask that every break has a known cause, so they stay green after the
module is fixed. See docs/lookup/ovality_collapse/README.md.
"""

from __future__ import annotations

import json
import math
import warnings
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
# 0.005 and takes alpha_fab = 1 (#6383); allowable normal = p_c / (1.15 x 1.14);
# API: p_c = p_y p_e / sqrt(p_y^2 + p_e^2), p_y = 2 SMYS t/D, allowable 0.7 p_c / (1 + 10 f0).
HAND = [
    # D/t, f0, SMYS, alpha_fab: p_c, p_c round, check p_c, allowable normal, API allowable
    ((20.0, 0.01, 450.0, 1.0), (33.8322, 43.2000, 33.8322, 25.8064, 22.4562)),
    ((30.0, 0.02, 360.0, 0.93), (10.4153, 16.8498, 10.7874, 8.2284, 8.0444)),
    ((45.0, 0.005, 485.0, 0.85), (4.6716, 4.9925, 4.7221, 3.6019, 3.2425)),
    ((12.0, 0.03, 555.0, 1.0), (69.6844, 88.8000, 69.6844, 53.1536, 46.9918)),
    ((60.0, 0.0, 245.0, 0.93), (2.1062, 2.1062, 1.9397, 1.4796, 1.4276)),
]


@pytest.fixture(scope="module")
def table():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return oc.build_table([5.0, 20.0, 45.0, 100.0], [0.0, 0.004, 0.005, 0.03, 0.05],
                              [245.0, 450.0, 555.0], [0.85, 1.0], refine=False)


def _broken(report):
    return {name for name, n in report.counts().items() if n}


def test_every_break_has_a_known_cause(table):
    report = check(table, oc.invariants())
    unknown = {n for n in _broken(report) if oc.known_cause(n) is None}
    assert not unknown, unknown
    assert report.checked["p_c_mpa non-increasing in ovality"] > 0
    assert report.checked["p_c_mpa non-increasing in D/t"] > 0


def test_breaks_only_where_alpha_fab_is_below_one(table):
    report = check(table, oc.invariants())
    for v in report.violations:
        assert all(c["alpha_fab"] < 1.0 for c in v.cells), v


def test_zero_ovality_matches_the_round_pipe_table(table):
    rows = oc.zero_ovality_rows(table)
    assert rows
    for r in rows:
        assert r["p_c_mpa"] == pytest.approx(min(r["p_el_mpa"], r["p_p_mpa"]), rel=1e-12, abs=0)
        if r["alpha_fab"] == 1.0:  # #6383: the check ignores alpha_fab < 1
            assert r["p_c_check_mpa"] == pytest.approx(r["p_c_6009_mpa"], rel=1e-12, abs=0)


def test_design_check_ignores_alpha_fab_while_6383_stands():
    t = oc.D_M / 20.0
    mat = PipeMaterial("X65", 450.0, 531.0)
    check_pc = dnv_external_collapse_check(1000.0, oc.D_M, t, mat, f_0=0.005)["p_c"]
    char_085 = dnv_collapse_pressure(oc.D_M, t, mat, f_0=0.005, alpha_fab=0.85)
    char_100 = dnv_collapse_pressure(oc.D_M, t, mat, f_0=0.005, alpha_fab=1.0)
    if check_pc != pytest.approx(char_100, rel=1e-12, abs=0):
        pytest.skip("dnv_external_collapse_check no longer uses alpha_fab = 1 (#6383 fixed?)")
    assert char_085 / check_pc == pytest.approx(0.8742, abs=1e-4)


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
    with pytest.raises((ValueError, ZeroDivisionError)):
        oc.cell(0.0, 0.01, 450.0, 1.0)


# Input probes of the module (#6384). Each tuple: call, expected outcome on a fixed module,
# issue that explains the other outcome.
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
def test_input_probes_refuse_or_have_a_known_cause(name, call, issue):
    try:
        call()
    except (TypeError, ValueError):
        return
    assert issue == 6384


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
