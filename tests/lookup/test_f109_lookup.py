"""DNV-RP-F109 absolute lateral static stability as a lookup table (P14 module 7).

Small grids run in a few seconds. The hand-calculated cells are worked in
docs/lookup/f109/README.md; here they are recomputed by an independent chain
(own JONSWAP integration, own dispersion solver, own arithmetic). The Deckhand
cells are outputs of the MCP tool ``stability_weight`` recorded in
data/f109_deckhand_cells.json.

Invariant tests assert that every break has a known cause, not that a break
exists, so they stay green once the module is fixed.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import f109 as F

DATA = Path(__file__).parent / "data" / "f109_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "f109" / "summary.json"
_trapz = getattr(np, "trapezoid", None) or np.trapz

SMALL = {
    "W_s": [50.0, 5000.0],
    "D": [0.1, 0.5, 1.5],
    "Hs": [0.5, 1.0, 4.0, 10.0],
    "Tp": [4.0, 6.0, 11.0, 20.0],
    "V_ref": [0.0, 0.5, 1.5],
    "mu": [0.1, 0.6, 1.0],
}


@pytest.fixture(scope="module")
def small():
    return F.build_table(SMALL, refine=False)


def test_small_grid_per_cell_invariants_hold(small):
    report = check(small, F.f109_invariants(with_axes=False))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert len(small) == 2 * 3 * 4 * 4 * 3 * 3


def test_small_grid_every_break_has_a_known_cause(small):
    report = check(small, F.f109_invariants())
    assert all(n > 0 for n in report.checked.values()), report.checked
    causes = {F.break_cause(small, v) for v in report.violations}
    assert causes <= {"low_kc_current"}, [
        (v.invariant, v.cells, v.detail) for v in report.violations
        if F.break_cause(small, v) != "low_kc_current"][:5]
    # Weight, current, friction and the soil order never break.
    assert all("larger waves" in v.invariant for v in report.violations)


# ---------------------------------------------------------------------------
# Independent hand chain (README, "Hand checks")
# ---------------------------------------------------------------------------
G = 9.80665


def _jonswap_us_tu(Hs, Tp, depth, z):
    phi = Tp / math.sqrt(Hs)
    gam = 5.0 if phi <= 3.6 else (1.0 if phi >= 5.0 else math.exp(5.75 - 1.15 * phi))
    wp = 2 * math.pi / Tp
    w = np.linspace(0.2 * wp, 10 * wp, 8001)
    sig = np.where(w <= wp, 0.07, 0.09)
    S = ((1 - 0.287 * math.log(gam)) * 5 / 16 * Hs**2 * wp**4 * w**-5
         * np.exp(-1.25 * (wp / w) ** 4) * gam ** np.exp(-0.5 * ((w - wp) / (sig * wp)) ** 2))
    k = w * w / G
    for _ in range(200):
        k = w * w / (G * np.tanh(k * depth))
    Sv = S * (w * np.cosh(k * z) / np.sinh(k * depth)) ** 2
    m0, m2 = _trapz(Sv, w), _trapz(w**2 * Sv, w)
    return 2 * math.sqrt(m0), 2 * math.pi * math.sqrt(m0 / m2)


def _hand_ratio(W_s, D, Hs, Tp, V_ref, mu, soil):
    Us, Tu = _jonswap_us_tu(Hs, Tp, 40.0, D / 2)
    r = math.sqrt(2 * math.log(10800.0 / Tu))
    U = 0.5 * (r + 0.5772 / r) * Us
    KC = U * Tu / D
    CH = 2.5 * 4.0 / KC if KC < 4.0 else 2.5
    z0 = {"clay": 5e-6, "fine_sand": 1e-5, "medium_sand": 4e-5, "coarse_sand": 1e-4}[soil]
    x = D / z0
    V = V_ref * ((1 + 1 / x) * math.log(1 + x) - 1) / math.log(1 + 3.0 / z0)
    q = 0.5 * 1025.0 * D * (U + V) ** 2
    FH, FZ = CH * q, 1.5 * q
    return W_s / max(FH / mu + FZ, FZ)


HAND = [
    # (inputs, soil, ratio worked by hand in the README to 6 figures)
    (dict(W_s=500.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6), "clay", 0.218473),
    (dict(W_s=5000.0, D=1.0, Hs=7.0, Tp=15.0, V_ref=0.0, mu=0.2), "clay", 0.153478),
    (dict(W_s=500.0, D=0.25, Hs=2.0, Tp=8.0, V_ref=1.0, mu=0.4), "coarse_sand", 0.645794),
    (dict(W_s=500.0, D=0.5, Hs=0.5, Tp=6.0, V_ref=1.0, mu=0.6), "clay", 0.0492823),
    (dict(W_s=500.0, D=0.5, Hs=1.0, Tp=6.0, V_ref=1.0, mu=0.6), "clay", 0.0917937),
    (dict(W_s=20000.0, D=1.5, Hs=10.0, Tp=20.0, V_ref=1.5, mu=1.0), "clay", 0.268109),
]


@pytest.mark.parametrize("point,soil,hand", HAND)
def test_hand_cells(point, soil, hand):
    cell = F.f109_cell(**point)[f"ratio_{soil}"]
    assert cell == pytest.approx(hand, rel=5e-6, abs=0)  # hand value to 6 figures
    assert cell == pytest.approx(_hand_ratio(soil=soil, **point), rel=1e-6, abs=0)


@pytest.mark.parametrize("point,soil,hand", HAND)
def test_hand_cells_wave_chain_agrees_to_3e_10(point, soil, hand):
    # README "Hand checks": the module's Us and Tu against the independent chain.
    # H5 has the largest difference, 2.07e-10 relative in Tu.
    cell = F.f109_cell(**point)
    Us, Tu = _jonswap_us_tu(point["Hs"], point["Tp"], 40.0, point["D"] / 2)
    assert cell["Us"] == pytest.approx(Us, rel=3e-10, abs=0)
    assert cell["Tu"] == pytest.approx(Tu, rel=3e-10, abs=0)


@pytest.mark.parametrize("Hs,Tp,D", [(4.0, 8.0, 0.5), (7.0, 8.0, 0.5), (10.0, 11.0, 1.0)])
def test_wave_velocity_with_peaked_spectrum(Hs, Tp, D):
    # gamma 3.2 to 5: the independent chain normalises with 1 - 0.287 ln(gamma).
    cell = F.f109_cell(W_s=500.0, D=D, Hs=Hs, Tp=Tp, V_ref=0.0, mu=0.6)
    Us, Tu = _jonswap_us_tu(Hs, Tp, 40.0, D / 2)
    assert cell["Us"] == pytest.approx(Us, rel=2e-3, abs=0)
    assert cell["Tu"] == pytest.approx(Tu, rel=1e-6, abs=0)


def test_low_kc_pair_break_has_its_cause():
    a = F.f109_cell(**HAND[3][0])
    b = F.f109_cell(**HAND[4][0])
    if b["ratio_clay"] > a["ratio_clay"]:  # the break of the open issue
        assert a["low_kc"] and a["M_clay"] > 1.0
    # Without current the same waves lower the ratio.
    a0 = F.f109_cell(**{**HAND[3][0], "V_ref": 0.0})
    b0 = F.f109_cell(**{**HAND[4][0], "V_ref": 0.0})
    assert b0["ratio_clay"] <= a0["ratio_clay"]


# ---------------------------------------------------------------------------
# Deckhand MCP tool stability_weight at table nodes
# ---------------------------------------------------------------------------
def test_deckhand_cells_match_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) >= 10
    for c in doc["cells"]:
        assert "error" not in c, c
        row = F.f109_cell(**c["inputs"])
        s, r = c["soil"], c["result"]
        assert c["tool_args"]["horizontal_peak_n_per_m"] == pytest.approx(row[f"F_H_{s}"], rel=1e-12)
        assert r["required_weight_n_per_m"] == pytest.approx(row[f"required_{s}"], rel=1e-12)
        assert r["weight_margin_ratio"] == pytest.approx(row[f"ratio_{s}"], rel=1e-12)
        assert r["governing_check"] == row[f"governing_{s}"]
        if r["is_stable"] is not None:  # null: verdict withheld by a unit check
            assert r["is_stable"] == row[f"stable_{s}"]


# ---------------------------------------------------------------------------
# Unusual inputs
# ---------------------------------------------------------------------------
BASE = dict(W_s=500.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6)


def test_numpy_scalars_give_the_same_cell():
    ref = F.f109_cell(**BASE)
    got = F.f109_cell(W_s=np.int64(500), D=np.float64(0.5), Hs=np.int64(4), Tp=np.int32(11),
                      V_ref=np.float64(0.5), mu=np.float64(0.6))
    assert got["ratio_clay"] == ref["ratio_clay"]
    assert got["required_coarse_sand"] == ref["required_coarse_sand"]


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_non_finite_input_is_refused(name, bad):
    with pytest.raises(ValueError):
        F.f109_cell(**{**BASE, name: bad})


@pytest.mark.parametrize("name", ["D", "Hs", "Tp", "mu"])
def test_zero_input_is_refused(name):
    with pytest.raises(ValueError):
        F.f109_cell(**{**BASE, name: 0.0})


def test_zero_current_and_zero_weight():
    assert F.f109_cell(**{**BASE, "V_ref": 0.0})["V_star_clay"] == 0.0
    row = F.f109_cell(**{**BASE, "W_s": 0.0})
    assert row["ratio_clay"] == 0.0 and row["stable_clay"] is False


def test_lookup_refuses_nan_and_is_exact_in_weight(small):
    with pytest.raises(ValueError):
        F.lookup_stability(small, ["ratio_clay"], **{**BASE, "W_s": math.nan})
    point = dict(W_s=1234.5, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6)
    res = F.lookup_stability(small, ["ratio_clay", "util_clay", "required_clay"], **point)
    direct = F.f109_cell(**point)
    assert res.values["ratio_clay"] == pytest.approx(direct["ratio_clay"], rel=1e-12)
    assert res.values["util_clay"] == pytest.approx(direct["util_clay"], rel=1e-12)
    assert res.trusted


def test_k_u_factor():
    assert F.k_u_factor(1000.0) == pytest.approx(
        0.5 * (math.sqrt(2 * math.log(1000.0)) + 0.5772 / math.sqrt(2 * math.log(1000.0))))
    for bad in (1.0, 0.5, math.nan, math.inf):
        with pytest.raises(ValueError):
            F.k_u_factor(bad)


def test_summary_records_only_known_causes():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert set(s["refined"]["breaks"]["causes"]) <= {"low_kc_current"}
    assert s["refined"]["violations"] == sum(s["refined"]["breaks"]["causes"].values())
    assert s["deckhand"]["max_rel_diff"] < 1e-12 and s["deckhand"]["errors"] == 0
    assert all(h["rel_diff"] < 2e-5 for h in s["hand_checks"])


# ---------------------------------------------------------------------------
# lookup_stability: no unconfirmed pass, no interpolated verdict, no ignored input
# ---------------------------------------------------------------------------
FALSE_PASSES = [
    # (point, interpolated clay ratio on SMALL, direct clay ratio): one per regime.
    (dict(W_s=93.25, D=0.44, Hs=0.68, Tp=4.26, V_ref=0.11, mu=0.73), True),  # 22.57 vs 0.1526
    (dict(W_s=556.37, D=0.27, Hs=2.31, Tp=13.09, V_ref=0.25, mu=0.45), False),  # 1.600 vs 0.8775
]


@pytest.mark.parametrize("point,low_kc", FALSE_PASSES)
def test_lookup_never_returns_an_unconfirmed_pass(small, point, low_kc):
    raw = F.lookup_stability(small, ["ratio_clay"], verify=False, **point)
    direct = F.f109_cell(**point)
    assert raw.trusted and raw.flags["low_kc"] is low_kc
    assert raw.values["ratio_clay"] >= 1 > direct["ratio_clay"]  # interpolation passes a failing pipe
    res = F.lookup_stability(small, ["ratio_clay", "util_clay", "required_clay"], **point)
    assert res.verified
    for c in ("ratio_clay", "util_clay", "required_clay"):
        assert res.values[c] == direct[c]


REQUIRED_ALONE = [["required_clay"], ["log10_required_clay"]]


@pytest.mark.parametrize("cols", REQUIRED_ALONE)
@pytest.mark.parametrize("point,low_kc", FALSE_PASSES)
def test_required_weight_alone_never_implies_an_unconfirmed_pass(small, point, low_kc, cols):
    # Demand below the supplied weight is a pass; it is confirmed like a ratio >= 1.
    direct = F.f109_cell(**point)
    raw = F.lookup_stability(small, cols, verify=False, **point)
    req = raw.values[cols[0]] if cols[0] == "required_clay" else 10.0 ** raw.values[cols[0]]
    assert req <= point["W_s"] < direct["required_clay"]  # raw demand implies a false pass
    res = F.lookup_stability(small, cols, **point)
    assert res.verified and res.values[cols[0]] == direct[cols[0]]


@pytest.fixture(scope="module")
def full():
    return F.build_table()


@pytest.mark.slow
@pytest.mark.parametrize("cols", REQUIRED_ALONE)
def test_required_weight_alone_on_full_table_matches_direct(full, cols):
    # The second reader's two repros on the full table, demand requested alone.
    for x in [(3040, .5, 4, 11, .75, .6), (50, .1, .5, 4, .0625, .2)]:
        point = dict(zip(full.inputs, x))
        direct = F.f109_cell(**point)
        assert direct["stable_clay"] is False
        res = F.lookup_stability(full, cols, **point)
        assert res.verified and res.values[cols[0]] == direct[cols[0]]


def test_required_weight_check_accepts_numpy_ints_and_ignores_fails(small):
    point = dict(W_s=np.int32(1234), D=0.5, Hs=np.int32(4), Tp=np.int64(11), V_ref=0.5, mu=0.6)
    res = F.lookup_stability(small, ["required_clay"], **point)
    assert res.values["required_clay"] > 1234 and not res.verified


@pytest.mark.parametrize("cols", REQUIRED_ALONE + [["ratio_clay"], ["util_clay"]])
def test_missing_demand_column_is_confirmed_not_returned_as_nan(small, cols):
    # A fully missing (NaN) demand column is neither a pass nor a fail: confirm it.
    holed = F.Table([{**r, "log10_required_clay": float("nan")} for r in small],
                    axes=small.axes, outputs=small.outputs, flags=small.flags,
                    fixed=small.fixed, meta=small.meta)
    point = dict(W_s=1234.5, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6)
    assert math.isnan(F.lookup_stability(holed, ["log10_required_clay"], verify=False,
                                         **point).values["log10_required_clay"])
    res = F.lookup_stability(holed, cols, **point)
    assert res.verified and res.values[cols[0]] == F.f109_cell(**point)[cols[0]]


def test_lookup_interpolated_fail_is_returned_unverified(small):
    point = dict(W_s=1234.5, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6)
    res = F.lookup_stability(small, ["ratio_clay"], **point)
    assert res.values["ratio_clay"] < 1 and not res.verified


def test_lookup_default_outputs_keep_verdicts_and_checks(small):
    point = dict(W_s=1234.5, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6)
    res = F.lookup_stability(small, **point)
    direct = F.f109_cell(**point)
    verdicts = [f"{k}_{s}" for s in F.SOILS for k in ("stable", "governing")]
    assert res.verified and set(res.values) == set(small.outputs) | set(verdicts)
    assert set(res.flags) == {"low_kc"} and not res.flag_boundary
    for s in F.SOILS:
        assert res.values[f"stable_{s}"] is direct[f"stable_{s}"] is False
        assert res.values[f"governing_{s}"] == "absolute_lateral"
    assert res.flags["low_kc"] is False
    assert not any(isinstance(v, float) and math.isnan(v) for v in res.values.values())
    with pytest.raises(ValueError):
        F.lookup_stability(small, ["stable_clay"], verify=False, **point)


@pytest.mark.parametrize("extra", [{"gamma_SC": 1.2}, {"depth_m": 60.0}, {"C_H": 3.0},
                                   {"soils": {"clay": 1e-6}}, {"hs": 4.0}])
def test_lookup_refuses_inputs_the_table_fixes(small, extra):
    with pytest.raises(ValueError, match="unsupported inputs"):
        F.lookup_stability(small, ["ratio_clay"], **BASE, **extra)


def test_lookup_refuses_zero_weight_missing_axis_and_unknown_output(small):
    with pytest.raises(ValueError, match="W_s must be positive"):
        F.lookup_stability(small, ["ratio_clay"], **{**BASE, "W_s": 0.0})
    with pytest.raises(ValueError, match="W_s must be positive"):
        F.lookup_stability(small, ["util_clay"], **{**BASE, "W_s": -1.0})
    with pytest.raises(KeyError):
        F.lookup_stability(small, ["ratio_clay"], **{k: v for k, v in BASE.items() if k != "mu"})
    with pytest.raises(KeyError):
        F.lookup_stability(small, ["ratio_gravel"], **BASE)


def test_lookup_accepts_numpy_scalars(small):
    point = dict(W_s=np.int32(1234), D=np.float64(0.5), Hs=np.int32(4), Tp=np.int64(11),
                 V_ref=np.float32(0.5), mu=np.float64(0.6))
    res = F.lookup_stability(small, ["ratio_clay", "stable_clay"], **point)
    direct = F.f109_cell(**{k: float(v) for k, v in point.items()})
    assert res.values["ratio_clay"] == direct["ratio_clay"]
    assert res.values["stable_clay"] is False
    with pytest.raises(ValueError):
        F.lookup_stability(small, ["ratio_clay"], **{**point, "Hs": np.float32("nan")})


def test_verdicts_are_flags_of_the_core_but_not_of_the_lookup(small):
    # The lookup core (#6527) holds bool and text outputs as flags. A verdict that
    # changes over the cell is no regime change: verdicts come only from a direct call.
    verdicts = {f"{k}_{s}" for s in F.SOILS for k in ("stable", "governing")}
    assert verdicts <= set(small.flags) and not verdicts & set(small.outputs)
    for point, _ in FALSE_PASSES:  # cells that span pass and fail for clay
        res = F.lookup_stability(small, ["ratio_clay"], verify=False, **point)
        assert res.trusted and set(res.flags) == {"low_kc"}
        assert not set(res.flag_boundary) & verdicts


BOOLS = [True, np.bool_(True), np.array(True), False]
NOT_REAL = BOOLS + ["7", np.timedelta64(7), np.complex128(0.5 + 3j), complex(1, 0),
                    np.array([0.6]), None]


@pytest.mark.parametrize("bad", NOT_REAL, ids=repr)
@pytest.mark.parametrize("name", list(BASE))
def test_cell_refuses_booleans_and_non_real_inputs(name, bad):
    # float(True) is 1.0, which got past the module's refusal of booleans (#6334):
    # mu=True gave clay ratio 3.095 and a pass for a pipe that fails at mu 0.2.
    with pytest.raises(TypeError):
        F.f109_cell(**{**BASE, name: bad})


@pytest.mark.parametrize("bad", NOT_REAL, ids=repr)
@pytest.mark.parametrize("name", list(BASE))
def test_lookup_refuses_booleans_and_non_real_inputs(small, name, bad):
    with pytest.raises(TypeError):
        F.lookup_stability(small, ["ratio_clay", "stable_clay"], **{**BASE, name: bad})


def test_bool_friction_repro_is_refused(small):
    p = dict(W_s=5000.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5)
    assert F.f109_cell(mu=0.2, **p)["stable_clay"] is False
    with pytest.raises(TypeError, match="mu must be a real number"):
        F.f109_cell(mu=True, **p)
    with pytest.raises(TypeError, match="mu must be a real number"):
        F.lookup_stability(small, ["ratio_clay", "stable_clay"], mu=np.bool_(True), **p)


@pytest.mark.parametrize("ok", [np.int32(1), np.int64(1), np.float32(1.0), np.array(1.0), 1])
def test_real_numpy_and_int_inputs_are_accepted(ok):
    row = F.f109_cell(**{**BASE, "mu": ok})
    assert row["ratio_clay"] == F.f109_cell(**{**BASE, "mu": 1.0})["ratio_clay"]


def test_lookup_refuses_a_string_as_outputs(small):
    with pytest.raises(TypeError, match="list of column names"):
        F.lookup_stability(small, "ratio_clay", **BASE)
