"""DNV-RP-F101 Part A lookup table and its invariants on main (c143 pilot).

The small grid below runs in well under a second. Before #5749 it broke the
invariants at the cells listed in ``data/f101_known_violations_main.json``
(the factored-depth region; see docs/lookup/f101/README.md). #5749 is on main,
and test_factored_depth_guard_leaves_no_invariant_violation now requires no
violation at all; the list remains as the record of the pre-#5749 region.

Regenerate the list (only after a reviewed change to the F101 code):
    DM_REGEN_F101_KNOWN=1 python -m pytest tests/lookup/test_f101_lookup.py
"""

from __future__ import annotations

import json
import math
import os
import warnings
from pathlib import Path

import pytest

from digitalmodel.asset_integrity.dnv_rp_f101 import dnv_f101_psf
from digitalmodel.lookup import check, lookup, spread
from digitalmodel.lookup import f101

KNOWN = Path(__file__).parent / "data" / "f101_known_violations_main.json"
DIGITS = 12


def small_grid():
    p = f101.boundary_probes()
    d_t = [0.0, 0.3, 0.6, 0.7, p["factored_depth_1_above"], 0.75, 0.8, 0.85, 0.9,
           p["adjusted_1_minus_ulp"], 0.95]
    return d_t, [0.1, 0.3, 1.0, 3.0, 20.0], [15.0, 60.0]


@pytest.fixture(scope="module")
def table():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return f101.build_table(*small_grid(), refine=False)


@pytest.fixture(scope="module")
def report(table):
    return check(table, f101.f101_invariants())


def _keys(report):
    return {
        (v.invariant, tuple(tuple(round(c[a], DIGITS) for a in ("d_t", "L_ratio", "D_t"))
                            for c in v.cells))
        for v in report.violations
    }


def _load_known():
    doc = json.loads(KNOWN.read_text(encoding="utf-8"))
    return {(e["invariant"], tuple(tuple(c) for c in e["cells"])) for e in doc["violations"]}


def test_regenerate_known_list(report):
    if not os.environ.get("DM_REGEN_F101_KNOWN"):
        pytest.skip("set DM_REGEN_F101_KNOWN=1 to rewrite the known-violation list")
    entries = sorted(_keys(report))
    KNOWN.write_text(json.dumps({
        "note": "Cells of the tests/lookup small grid where main breaks the F101 "
                "invariants; all have gamma_d (d/t)* >= 1. #5749 fixes them.",
        "violations": [{"invariant": i, "cells": [list(c) for c in cells]}
                       for i, cells in entries],
    }, indent=1) + "\n", encoding="utf-8")


def test_no_new_invariant_violation(report):
    new = _keys(report) - _load_known()
    assert not new, f"new F101 invariant violations: {sorted(new)}"


def test_every_violation_is_beyond_the_factored_depth_limit(table, report):
    for v in report.violations:
        for c in v.cells:
            row = table[table.index[table.key(c)]]
            # A monotone pair may start just below the limit (zero) and end beyond it.
            if v.invariant.startswith("non-increasing") and c is v.cells[0]:
                continue
            assert row["beyond_depth_limit"], (v.invariant, c)


def test_no_nan_and_intact_matches_the_hoop_formula(table, report):
    assert report.counts()["no NaN"] == 0
    for r in table:
        t = f101.D_IN / r["D_t"]
        assert r["p_intact_psi"] == pytest.approx(2 * t * f101.SMTS / (f101.D_IN - t))


def test_factored_depth_guard_leaves_no_invariant_violation(report):
    """The #5749 guard is on main, so the old skip here always fired, and the
    known-violation list let the listed cells break again unnoticed: a guard
    that applied only above gamma_d (d/t)* = 1.1 kept (0.8, 0.3, 15) at zero, so
    the skip still fired, while the d/t 0.75 cells (1.0619) lost their guard.

    Hand value at d/t = 0.8, L/sqrt(Dt) = 0.3, D/t = 15 (relative measurement,
    std 0.08, normal safety class): gamma_d = 1.27904, epsilon_d = 1.00312, so
    gamma_d (d/t)* = 1.27904 x (0.8 + 1.00312 x 0.08) = 1.12587 >= 1. The Part A
    numerator 1 - gamma_d (d/t)* is then <= 0 and the allowable pressure is 0.
    """
    cell = f101.f101_cell(0.8, 0.3, 15.0)
    assert cell["factored_depth"] == pytest.approx(1.27904 * (0.8 + 1.00312 * 0.08), rel=1e-12)
    assert cell["p_allow_psi"] == 0.0
    assert cell["beyond_depth_limit"]
    assert _keys(report) == set()


def test_review_counterexamples_are_caught_whenever_they_break_an_invariant():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        cases = f101.review_cases()
    rep = check(cases, f101.f101_invariants(with_axes=False))
    by_case = {r["case_name"]: r for r in cases}
    hit = {cases[int(v.cells[0]["case"])]["case_name"] for v in rep.violations}
    deep = by_case["deep_fixture_4380"]
    assert deep["p_intact_psi"] == pytest.approx(3457.17, abs=0.01)
    assert deep["factored_depth"] == pytest.approx(1.115625)
    for name, r in by_case.items():
        assert r["beyond_depth_limit"], name
        broken = r["p_allow_psi"] > r["p_intact_psi"] or (
            r["p_allow_psi"] > f101.ZERO_FRACTION * r["p_intact_psi"] and not r["flagged"])
        assert (name in hit) == broken, name
    # The adjusted depth of the roundoff case is one binary step below 1.
    assert by_case["round2_adjusted_1_minus_ulp"]["d_t_star"] == math.nextafter(1.0, 0.0)
    assert by_case["round2_adjusted_1"]["d_t_star"] == 1.0


def test_cell_is_a_direct_call(table):
    r = table[table.index[(0.3, 1.0, 15.0)]]
    t = f101.D_IN / 15.0
    direct = dnv_f101_psf(f101.D_IN, t, 0.3 * t, math.sqrt(f101.D_IN * t), f101.SMTS,
                          std_rel_depth=0.08, edition="2010", safety_class="normal",
                          measurement_method="relative")
    assert r["p_allow_psi"] == direct.allowable_pressure_psi
    assert (r["gamma_m"], r["gamma_d"]) == (0.74, pytest.approx(1.27904))


def test_lookup_and_spread_below_the_limit(table):
    point = {"d_t": 0.45, "L_ratio": 1.0, "D_t": 15.0}
    res = lookup(table, point, ["p_allow_psi"])
    assert res.trusted and res.flags == {"flagged": False, "beyond_depth_limit": False,
                                         "applicability_flags": ""}
    direct = f101.f101_cell(**point)["p_allow_psi"]
    # The test grid is coarse (d/t 0.3 to 0.6): the interpolated value is 9 % low,
    # but both it and the direct call lie inside the spread band.
    s = spread(table, point, "p_allow_psi", hold=("D_t",))
    assert s["min"] <= direct <= s["max"]
    assert s["min"] <= res.values["p_allow_psi"] <= s["max"]
    assert res.values["p_allow_psi"] == pytest.approx(direct, rel=0.10)
    across = lookup(table, {"d_t": 0.7005, "L_ratio": 1.0, "D_t": 15.0})
    assert "beyond_depth_limit" in across.flag_boundary and not across.trusted
