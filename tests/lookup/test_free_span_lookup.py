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

from digitalmodel.lookup import check, lookup, read_csv, save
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
    assert len(report.checked) == 64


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


# -- review round 2 ------------------------------------------------------------
EULER_GRID = {"od_m": [0.1, 0.2], "S_kN": [-300.0, -100.0], "e_D": [0.8],
              "Uc": [0.05, 0.1], "Uw": [0.0]}
EULER_POINT = {"od_m": 0.1, "S_kN": -200.0, "e_D": 0.8, "Uc": 0.05, "Uw": 0.0}


@pytest.fixture(scope="module")
def euler_table():
    # The same corner nodes as the refined allowable table around EULER_POINT.
    return fs.build_allowable_table(EULER_GRID, refine=False)


def test_r2_p1_interpolated_limit_beyond_euler_length_is_not_trusted(euler_table, tmp_path):
    EI, _, _ = _section(0.1, 0.8)
    assert EI == pytest.approx(349439.842, rel=1e-8)
    L_euler = math.sqrt(math.pi**2 * EI / 2e5)
    assert L_euler == pytest.approx(4.152609, rel=1e-6)
    for t in (euler_table, None):
        if t is None:  # the check survives a save and a reload
            save(euler_table, tmp_path / "allow")
            t = read_csv(tmp_path / "allow.csv")
        lr = lookup(t, EULER_POINT, ["L_allow_pp"])
        # Both corners IL-governed: 3.387665 and 5.837461 m, midpoint 4.612563 m.
        assert lr.values["L_allow_pp"] == pytest.approx((3.387665 + 5.837461) / 2, abs=1e-6)
        assert lr.values["L_allow_pp"] > L_euler
        assert not lr.flag_boundary
        assert not lr.trusted
        assert any(c.startswith("L_allow_pp ") for c in lr.checks_failed)
        # A 4.5 m span cannot pass the lookup.
        assert not (lr.trusted and 4.5 <= lr.values["L_allow_pp"])
    assert fs.allowable_cell(**EULER_POINT)["L_allow_pp"] == pytest.approx(4.145126, rel=1e-6)


def test_r2_p1_check_accepts_numpy_integers_and_tension(euler_table):
    p = {**EULER_POINT, "S_kN": np.int32(-200), "Uw": np.int64(0)}
    assert lookup(euler_table, p, ["L_allow_pp"]).checks_failed
    # Under tension and with no flow there is no limit, so the check is silent.
    assert fs.lookup_check({**EULER_POINT, "S_kN": 100.0, "Uc": 0.0}, {"L_allow_pp": 1e6}) == []
    # A NaN or infinite value is not a length to test.
    assert fs.lookup_check(EULER_POINT, {"L_allow_pp": math.nan}) == []
    # No flow: an infinite in-line or cross-flow limit is "no screen", but an
    # infinite allowable length under compression is past the Euler length.
    no_flow = {**EULER_POINT, "Uc": 0.0}
    assert fs.lookup_check(no_flow, {"L_CF_pp": math.inf, "L_IL_ff": math.inf}) == []
    assert fs.lookup_check(no_flow, {"L_allow_pp": math.inf})
    assert fs.lookup_check(no_flow, {"L_ax_pp": math.inf})
    # A length below the Euler length at the point passes the check.
    assert fs.lookup_check(EULER_POINT, {"L_allow_pp": 4.10}) == []


def test_r2_p2_buckled_span_fails_both_screens_at_any_flow():
    EI, _, _ = _section(0.3, 1.5)
    assert math.sqrt(math.pi**2 * EI / 2e5) == pytest.approx(37.373485, rel=1e-7)
    for U in (0.0, 0.3, 1.0):
        row = fs.free_span_cell(94.298841253093, 0.3, -200.0, 1.5, U, 0.0)
        for k in fs.BCS:
            assert row[f"stable_{k}"] is False
            assert math.isnan(row[f"fn_{k}"])
            assert row[f"il_screen_{k}"] is False and row[f"cf_screen_{k}"] is False
            assert row[f"pass_{k}"] is False


def test_r2_p3_mixed_finite_and_infinite_limits_are_not_trusted():
    # S = 0 (no compression): Uc 0 has no limit, Uc 0.1 a finite one.
    t = fs.build_table({"L_m": [2.0, 3.0], "od_m": [0.3], "S_kN": [0.0], "e_D": [1.5],
                        "Uc": [0.0, 0.1], "Uw": [0.0]}, refine=False)
    p = {"L_m": 2.0, "od_m": 0.3, "S_kN": 0.0, "e_D": 1.5, "Uc": 0.05, "Uw": 0.0}
    lr = lookup(t, p, ["L_allow_pp"])
    # The 12 declared flags agree at Uc 0 and 0.1; the governing-screen text
    # columns differ, and text outputs are flags too (#6527).
    assert lr.flag_boundary == ["gov_pp", "gov_fp", "gov_ff"]
    assert math.isinf(lr.values["L_allow_pp"])
    assert lr.nonfinite_mix == ["L_allow_pp"] and not lr.trusted
    EI, m, _ = _section(0.3, 1.5)
    a = 9.87 / (2 * math.pi) * math.sqrt(EI / m)
    assert a == pytest.approx(551.771166, rel=1e-8)
    L_cf = math.sqrt(a * 2.5 * 0.3 / (1.4 * 0.05))
    assert L_cf == pytest.approx(76.888451, rel=1e-7)
    assert fs.allowable_cell(0.3, 0.0, 1.5, 0.05, 0.0)["L_allow_pp"] == pytest.approx(L_cf, rel=1e-9)
    # At a node the infinite value is not a mix and stays trusted.
    lr0 = lookup(t, {**p, "Uc": 0.0}, ["L_allow_pp"])
    assert lr0.trusted and math.isinf(lr0.values["L_allow_pp"])


def test_r2_lookup_refuses_a_missing_column(allow):
    p = {"od_m": 0.3, "S_kN": 0.0, "e_D": 1.5, "Uc": 0.3, "Uw": 0.5}
    with pytest.raises(KeyError):
        lookup(allow, p, ["no_such_column"])


def test_r2_p4_onset_constants_kept_when_pinned_buckles():
    EI, m, _ = _section(0.3, 1.5)
    Ks = 4 * math.pi * m * 0.015 / (RHO_W * 0.3**2) / 1.15
    assert Ks == pytest.approx(0.40761571, rel=1e-7)
    assert (0.6 + Ks) / 1.1 == pytest.approx(0.91601428, rel=1e-7)
    row = fs.free_span_cell(45.78566628716916, 0.3, -200.0, 1.5, 0.3, 0.0)
    assert row["stable_pp"] is False and row["stable_fp"] is True and row["stable_ff"] is True
    assert row["L_ax_fp"] == pytest.approx(53.455170, rel=1e-7)
    assert row["L_ax_ff"] == pytest.approx(74.746970, rel=1e-7)
    assert row["Ks"] == pytest.approx(Ks, rel=1e-12)
    assert row["Vr_onset_IL"] == pytest.approx((0.6 + Ks) / 1.1, rel=1e-12)
    assert row["Vr_onset_CF"] == pytest.approx(2.5, rel=1e-12)
    # Every support buckled: the three values are still there.
    allb = fs.free_span_cell(94.298841253093, 0.3, -200.0, 1.5, 0.3, 0.0)
    assert (allb["Ks"], allb["Vr_onset_IL"], allb["Vr_onset_CF"]) == (
        row["Ks"], row["Vr_onset_IL"], row["Vr_onset_CF"])


def test_r2_ld_140_flag_includes_equality():
    assert fs.free_span_cell(14.0, 0.1, 0.0, 1.5, 0.3, 0.0)["beyond_L_D_140"] is True
    assert fs.free_span_cell(13.9, 0.1, 0.0, 1.5, 0.3, 0.0)["beyond_L_D_140"] is False


# -- review round 3 ------------------------------------------------------------
@pytest.mark.parametrize("col, metres", [
    ("L_allow_pp", (3.38766546 + 5.83746072) / 2),
    ("L_allow_over_D_pp", (3.38766546 + 5.83746072) / 2),
    ("log10_L_allow_pp", math.sqrt(3.38766546 * 5.83746072)),  # 10 to the mean log
    ("L_ax_pp", (3.39059139 + 5.87267656) / 2),
])
def test_r3_p1_every_length_column_is_checked(euler_table, tmp_path, col, metres):
    EI, _, _ = _section(0.1, 0.8)
    L_euler = math.sqrt(math.pi**2 * EI / 2e5)  # 4.152609 m
    save(euler_table, tmp_path / "allow")
    for t in (euler_table, read_csv(tmp_path / "allow.csv")):
        for p in (EULER_POINT, {**EULER_POINT, "S_kN": np.int32(-200), "Uw": np.int64(0)}):
            lr = lookup(t, p, [col])
            v = lr.values[col]
            L = v * 0.1 if col.endswith("over_D_pp") else 10**v if col.startswith("log10") else v
            assert L == pytest.approx(metres, rel=1e-8)
            assert L > L_euler and not lr.flag_boundary and not lr.nonfinite_mix
            assert not lr.trusted
            assert any(c.startswith(col + " ") for c in lr.checks_failed)


def test_r3_p1_node_values_stay_trusted(euler_table):
    # At a node every representation equals the direct limit, so nothing is refused.
    p = {**EULER_POINT, "S_kN": -300.0}
    cols = ["L_allow_pp", "L_allow_over_D_pp", "log10_L_allow_pp", "L_ax_pp", "L_IL_pp",
            "L_CF_pp", "L_IL_check_pp", "L_CF_check_pp", "L_allow_ff", "L_ax_fp"]
    lr = lookup(euler_table, p, cols)
    assert lr.trusted, lr.checks_failed


R3_IL_GRID = {"od_m": [0.1, 0.2], "S_kN": [0.0], "e_D": [0.8], "Uc": [0.6, 0.8], "Uw": [0.0]}
R3_IL_POINT = {"od_m": 0.1, "S_kN": 0.0, "e_D": 0.8, "Uc": 0.7, "Uw": 0.0}


def test_r3_p2_interpolated_limit_failing_in_line_at_zero_force_is_not_trusted(tmp_path):
    t = fs.build_allowable_table(R3_IL_GRID, refine=False)
    save(t, tmp_path / "il")
    EI, m, _ = _section(0.1, 0.8)
    a = 9.87 / (2 * math.pi) * math.sqrt(EI / m)
    assert a == pytest.approx(183.923722, rel=1e-8)

    def margin(L):  # in-line screen by hand, S = 0, U = Uc = 0.7 m/s
        return a / (1.4 * L**2) - 0.7 * 1.1 / 0.1 * (1 - L / 25.0)

    assert margin(4.59) == pytest.approx(-0.050593, abs=1e-6)
    direct = fs.allowable_cell(**R3_IL_POINT)["L_allow_pp"]
    assert direct == pytest.approx(4.569160, rel=1e-6) and abs(margin(direct)) < 1e-6
    assert fs.free_span_cell(4.59, 0.1, 0.0, 0.8, 0.7, 0.0)["il_screen_pp"] is False
    for tab in (t, read_csv(tmp_path / "il.csv")):
        for col, scale in (("L_allow_pp", 1.0), ("L_allow_over_D_pp", 0.1), ("L_IL_pp", 1.0)):
            lr = lookup(tab, R3_IL_POINT, [col])
            assert lr.values[col] * scale == pytest.approx((4.98644158 + 4.24004341) / 2, rel=1e-8)
            assert not lr.flag_boundary and not lr.nonfinite_mix
            assert not lr.trusted and "IL screen" in lr.checks_failed[0]
            # A 4.59 m span, which fails in-line, cannot pass on a trusted lookup.
            assert not (lr.trusted and 4.59 <= lr.values[col] * scale)
    # A length below the direct limit passes; one above fails, at any force sign.
    assert fs.lookup_check(R3_IL_POINT, {"L_allow_pp": 4.56}) == []
    assert fs.lookup_check(R3_IL_POINT, {"L_allow_pp": 4.58})
    assert fs.lookup_check({**R3_IL_POINT, "S_kN": 300.0}, {"L_allow_pp": 1e3})


def test_r3_check_ignores_values_that_are_not_lengths():
    p = R3_IL_POINT
    assert fs.lookup_check(p, {}) == []  # a column not requested is not judged
    assert fs.lookup_check(p, {"L_allow_pp": None, "L_IL_pp": True, "gov_pp": "IL",
                               "L_CF_pp": math.nan, "L_allow_over_D_pp": 0.0,
                               "log10_L_allow_pp": -math.inf}) == []
    assert fs.lookup_check(p, {"L_allow_pp": np.float32(5.0)})  # NumPy float: judged
    assert fs.lookup_check(p, {"L_CF_pp": math.inf})  # infinite at positive flow: refused


R3_CF_POINT = {"L_m": 2.5446160854950204, "od_m": 0.1, "S_kN": -500.0, "e_D": 0.5,
               "Uc": 1.25, "Uw": 0.0}


def test_r3_p3_screen_booleans_are_not_interpolated(tmp_path):
    t = fs.build_table({"L_m": [R3_CF_POINT["L_m"]], "od_m": [0.1], "S_kN": [-500.0],
                        "e_D": [0.5], "Uc": [1.0, 1.5], "Uw": [0.0]}, refine=False)
    save(t, tmp_path / "cf")
    row = fs.free_span_cell(**R3_CF_POINT)
    psi = 0.2 * (4.0 + 1.25 * 0.5)
    demand = 1.25 / (3.0 * psi / 1.2 * 0.1)
    assert demand == pytest.approx(5.405405, rel=1e-6)
    assert row["fn_pp"] / 1.4 == pytest.approx(4.916647, rel=1e-6)
    assert row["fn_pp"] / 1.4 < demand
    assert row["cf_screen_pp"] is False
    for tab in (t, read_csv(tmp_path / "cf.csv")):
        lr = lookup(tab, R3_CF_POINT, ["cf_screen_pp", "il_screen_pp", "wave_check_required",
                                       "beyond_L_D_140"])
        # The 12 declared flags agree at 1.0 and 1.5 m/s; cf_screen_pp flips,
        # and a boolean output is a flag too (#6527).
        assert lr.flag_boundary == ["cf_screen_pp"]
        assert lr.values["cf_screen_pp"] is None and "cf_screen_pp" in lr.bool_mix
        assert not lr.trusted
        assert lr.values["wave_check_required"] is False
        assert lr.values["beyond_L_D_140"] is False
        node = lookup(tab, {**R3_CF_POINT, "Uc": 1.5}, ["cf_screen_pp"])
        assert node.values["cf_screen_pp"] is False and node.trusted
