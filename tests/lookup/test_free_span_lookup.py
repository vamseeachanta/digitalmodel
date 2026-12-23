"""Free-span (DNV-RP-F105 screening) lookup tables and their invariants on main (P14).

Small grids that run in a few seconds. The full tables are built by
``scripts/lookup/build_free_span_table.py``; see docs/lookup/free_span/README.md.

Invariant tests assert that every break has a known cause, not that a break
exists, so they stay green after the module is fixed. The hand calculations
below use the formulas written out in the README, not the module.
"""

from __future__ import annotations

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.lookup import check, lookup
from digitalmodel.lookup import free_span as fs
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency

E, RHO_S, RHO_C, RHO_W = 207e9, 7850.0, 900.0, 1025.0


def _section(D, e_D):
    """EI, m_e and Ca by hand: wall D/20, Ca = 0.68 + 1.6/(1 + 5 e/D) below e/D 0.8."""
    t = D / 20.0
    d = D - 2.0 * t
    EI = E * math.pi / 64.0 * (D**4 - d**4)
    Ca = 1.0 if e_D >= 0.8 else 0.68 + 1.6 / (1.0 + 5.0 * e_D)
    m = (RHO_S * math.pi / 4.0 * (D**2 - d**2) + RHO_C * math.pi / 4.0 * d**2
         + Ca * RHO_W * math.pi / 4.0 * D**2)
    return EI, m, Ca


ONSET_GRID = {
    "L_m": [2.0, 8.0, 20.0, 50.0, 120.0, 400.0],
    "od_m": [0.1, 0.3, 1.0],
    "S_kN": [-1000.0, -200.0, 0.0, 500.0, 2000.0],
    "e_D": [0.0, 0.5, 1.5],
    "Uc": [0.0, 0.3, 1.0],
    "Uw": [0.0, 0.5],
}
ALLOW_GRID = {
    "od_m": [0.1, 0.3, 1.0],
    "S_kN": [-1000.0, 0.0, 1000.0],
    "e_D": [0.0, 0.8, 1.5],
    "Uc": [0.05, 0.3, 1.5],
    "Uw": [0.0, 0.5],
}


@pytest.fixture(scope="module")
def onset():
    return fs.build_table(ONSET_GRID, refine=False)


@pytest.fixture(scope="module")
def allow():
    return fs.build_allowable_table(ALLOW_GRID, refine=False)


# -- invariants --------------------------------------------------------------
def test_onset_table_breaks_only_with_known_cause(onset):
    report = check(onset, fs.free_span_invariants())
    unknown = [v for v in report.violations if fs.classify(v, onset) == "unexplained"]
    assert not unknown, unknown[:5]
    assert len(report.checked) == 61


def test_allowable_table_breaks_only_with_known_cause(allow):
    report = check(allow, fs.allowable_invariants())
    unknown = [v for v in report.violations if fs.classify(v, allow) == "unexplained"]
    assert not unknown, unknown[:5]


def test_refinement_adds_cells_at_flag_flips():
    t = fs.build_table({**ONSET_GRID, "od_m": [0.3], "Uw": [0.0]}, max_cells=3000)
    assert len(t) > 6 * 5 * 3 * 3
    assert t.meta["refine_passes"] >= 1


def test_tangency_probes_disagree_only_as_known_cause():
    rows = fs.tangency_probes((0.3,), (1.5,), n=41, rel=2e-5)
    windows = [r for r in rows if math.isfinite(r["L_IL_check"])]
    assert windows
    for r in windows:
        if not fs._close(r["L_IL"], r["L_IL_check"]):
            # Known cause: the module's 2 % search stepped over the window.
            assert r["L_IL"] > r["L_IL_check"]


def test_tangency_speed_by_hand():
    # alpha = (a / 1.4) / (U 1.1 / D (250 D)^2) = 4/27 at the tangency speed.
    EI, m, _ = _section(0.3, 1.5)
    a = 9.87 / (2 * math.pi) * math.sqrt(EI / m)
    U = (a / 1.4) / ((4 / 27) * 1.1 / 0.3 * 75.0**2)
    assert fs.il_tangency_speed(0.3, 1.5, "pp") == pytest.approx(U, rel=1e-12)


# -- hand calculations (README "Spot checks") --------------------------------
def test_spot_1_frequency_and_onset_pinned():
    # D 0.3 m, e/D 1.5 (Ca 1), S 0, Uc 0.5 m/s, L 20 m, pinned-pinned.
    EI, m, Ca = _section(0.3, 1.5)
    assert (EI, m, Ca) == pytest.approx((2.83046e7, 229.411, 1.0), rel=1e-5)
    fn = 9.87 / (2 * math.pi * 20.0**2) * math.sqrt(EI / m)
    Ks = 4 * math.pi * m * 0.015 / (RHO_W * 0.3**2) / 1.15
    Ur = 0.5 / (fn * 0.3)
    assert fn == pytest.approx(1.37943, rel=1e-5)
    assert Ks == pytest.approx(0.407616, rel=1e-5)
    assert Ur == pytest.approx(1.20823, rel=1e-5)
    row = fs.free_span_cell(20.0, 0.3, 0.0, 1.5, 0.5, 0.0)
    assert row["fn_pp"] == pytest.approx(fn, rel=1e-12)
    assert row["Ks"] == pytest.approx(Ks, rel=1e-12)
    assert row["Vr_onset_IL"] == pytest.approx((0.6 + Ks) / 1.1, rel=1e-12)
    assert row["Vr_onset_CF"] == pytest.approx(3.0 / 1.2, rel=1e-12)
    assert row["il_onset_pp"] is True and row["cf_onset_pp"] is False


def test_spot_2_tension_raises_fixed_fixed_frequency():
    EI, m, _ = _section(0.3, 1.5)
    factor = math.sqrt(1 + 5e5 * 20.0**2 / (4 * math.pi**2 * EI))
    fn = 22.4 / (2 * math.pi * 20.0**2) * math.sqrt(EI / m) * factor
    assert factor == pytest.approx(1.08581, rel=1e-5)
    assert fn == pytest.approx(3.39925, rel=1e-5)
    row = fs.free_span_cell(20.0, 0.3, 500.0, 1.5, 0.5, 0.0)
    assert row["fn_ff"] == pytest.approx(fn, rel=1e-12)
    assert row["fn_ff"] > fs.free_span_cell(20.0, 0.3, 0.0, 1.5, 0.5, 0.0)["fn_ff"]


def test_spot_3_compression_euler_length_pinned():
    EI, _, _ = _section(0.3, 1.5)
    L_ax = math.sqrt(math.pi**2 * EI / 2e5)
    assert L_ax == pytest.approx(37.3735, rel=1e-5)
    row = fs.allowable_cell(0.3, -200.0, 1.5, 0.5, 0.0)
    assert row["L_ax_pp"] == pytest.approx(L_ax, rel=1e-11)
    assert fs.free_span_cell(37.0, 0.3, -200.0, 1.5, 0.5, 0.0)["stable_pp"] is True
    assert fs.free_span_cell(37.5, 0.3, -200.0, 1.5, 0.5, 0.0)["stable_pp"] is False


def test_spot_4_cross_flow_allowable_on_seabed():
    # D 0.5 m, e/D 0 (Ca 2.28, psi 0.8), U 1 m/s: fn/1.4 = U/(V_CF D), V_CF = 3 x 0.8 / 1.2.
    EI, m, Ca = _section(0.5, 0.0)
    assert Ca == pytest.approx(2.28)
    a = 9.87 / (2 * math.pi) * math.sqrt(EI / m)
    L_cf = math.sqrt(a * 2.0 * 0.5 / (1.4 * 1.0))
    assert L_cf == pytest.approx(23.5439, rel=1e-5)
    row = fs.allowable_cell(0.5, 0.0, 0.0, 1.0, 0.0)
    assert row["L_CF_pp"] == pytest.approx(L_cf, rel=1e-9)


def test_spot_5_in_line_allowable():
    # D 0.3 m, e/D 1.5, U 0.5 m/s: a / (1.4 L^2) = 0.5 x 1.1 / 0.3 x (1 - L/75), first root.
    EI, m, _ = _section(0.3, 1.5)
    a = 9.87 / (2 * math.pi) * math.sqrt(EI / m)

    def g(L):
        return a / (1.4 * L * L) - 0.5 * 1.1 / 0.3 * (1 - L / 75.0)

    lo, hi = 1.0, 30.0
    assert g(lo) > 0 > g(hi)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        lo, hi = (lo, mid) if g(mid) < 0 else (mid, hi)
    assert lo == pytest.approx(16.6183, rel=1e-5)
    row = fs.allowable_cell(0.3, 0.0, 1.5, 0.5, 0.0)
    assert row["L_IL_pp"] == pytest.approx(lo, rel=1e-9)
    assert row["gov_pp"] == "IL"
    assert row["L_allow_pp"] == pytest.approx(lo, rel=1e-9)


def test_spot_6_lookup_matches_direct_call_at_a_node(allow):
    p = {"od_m": 0.3, "S_kN": 0.0, "e_D": 1.5, "Uc": 0.3, "Uw": 0.5}
    lr = lookup(allow, p, ["L_allow_ff"])
    assert lr.values["L_allow_ff"] == pytest.approx(fs.allowable_cell(**p)["L_allow_ff"],
                                                    rel=1e-12)


# -- the in-line window the module steps over (#6261) -------------------------
def test_module_steps_over_narrow_in_line_window():
    u0 = fs.il_tangency_speed(0.3, 1.5, "pp")
    inp = replace(fs.span_input(10.0, 0.3, 0.0, 1.5, u0 * 1.00005, 0.0), gamma_CF=1.0)
    fn50 = SpanNaturalFrequency(replace(inp, span_length_m=50.0)).fn_IL()
    il_margin_50 = fn50 / 1.4 - inp.current_velocity_ms * 1.1 / 0.3 * (1 - 50.0 / 75.0)
    assert il_margin_50 < 0.0  # the in-line screen fails at 50 m
    allowable = SpanAllowableLength(inp, 0.0).max_span_m()
    if allowable > 50.0:
        pytest.xfail("#6261: allowable span above a span that fails the in-line screen")
    assert allowable <= 50.0


# -- unusual inputs ------------------------------------------------------------
def test_numpy_integer_inputs_match_floats():
    a = fs.free_span_cell(np.int64(20), np.float64(0.3), np.int32(0), np.int64(1), 0.5, 0)
    b = fs.free_span_cell(20.0, 0.3, 0.0, 1.0, 0.5, 0.0)
    assert a == b
    assert fs.allowable_cell(np.int64(1), np.int64(0), np.int64(0), np.int64(1),
                             np.int64(0)) == fs.allowable_cell(1.0, 0.0, 0.0, 1.0, 0.0)


@pytest.mark.parametrize("kw", [
    {"L_m": math.nan}, {"od_m": math.nan}, {"Uc": math.nan}, {"S_kN": math.nan},
    {"L_m": 0.0}, {"od_m": 0.0}, {"Uc": -0.1}, {"L_m": math.inf},
])
def test_bad_inputs_are_refused(kw):
    args = {"L_m": 20.0, "od_m": 0.3, "S_kN": 0.0, "e_D": 0.5, "Uc": 0.5, "Uw": 0.0, **kw}
    with pytest.raises(ValueError):
        fs.free_span_cell(**args)


def test_zero_flow_has_no_screen_limit():
    row = fs.allowable_cell(0.3, 0.0, 0.5, 0.0, 0.0)
    assert math.isinf(row["L_allow_pp"]) and row["gov_pp"] == "none"
    row = fs.allowable_cell(0.3, -200.0, 0.5, 0.0, 0.0)
    assert row["gov_pp"] == "axial"


def test_lookup_refuses_nan_point(allow):
    with pytest.raises(ValueError):
        lookup(allow, {"od_m": math.nan, "S_kN": 0.0, "e_D": 0.0, "Uc": 0.3, "Uw": 0.0})
