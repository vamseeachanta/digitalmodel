"""fatpack matched cases for pilot P15 (scripts/oss_pilots/fatpack_matched_cases.py).

fatpack and digitalmodel compute the same quantity from the same input:
rainflow cycle tables, DNV-RP-C203 (2011) endurances and Miner sums. The
module skips when the optional package ``fatpack`` is absent; it is not a
dependency of digitalmodel. Report: docs/oss-landscape/fatpack-matched-cases.md.

Hand values:

* ASTM E1049-85 Fig. 6 history: (range, mean, count) from
  ``counting_contract.CONTRACT_EXACT``: full (4, 1); halves (3, -0.5),
  (4, -1), (6, 1), (8, 0), (8, 1), (9, 0.5).
* Constant and one-point histories: no reversal, no cycle, damage 0.
* D air, blocks 2e5 x 120 MPa, 1e6 x 60 MPa, 5e7 x 30 MPa:
  D = 2e5 * 120^3 / 10^12.164 + 1e6 * 60^3 / 10^12.164 + 5e7 * 30^5 / 10^15.606
  = 0.236904731 + 0.148065457 + 0.301006780 = 0.685976968.
* Broadband, Gaussian 1e5 samples (seed 10, standard deviation 20 MPa):
  three-point count in the script, tabulated segments. D air 0.002426188463,
  E air 0.003551821742, F with CP 0.011393782445, F free corrosion
  0.016030631535.
"""

from __future__ import annotations

import importlib.util
import inspect
import math
import sys
from pathlib import Path

import numpy as np
import pytest

fatpack = pytest.importorskip("fatpack")

_PATH = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "fatpack_matched_cases.py"
_spec = importlib.util.spec_from_file_location("fatpack_matched_cases", _PATH)
mc = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("fatpack_matched_cases", mc)
_spec.loader.exec_module(mc)

#: Largest life change from the one-knee curve against the tabulated
#: segments, DNV-RP-C203 (2011) Tables 2-1 and 2-2 (#5433): extrema -0.15339 % and +0.15362 %, rounded up.
KNEE_ROUNDING = 0.00154


# -- counting ---------------------------------------------------------------


def test_astm_fig6_both_reproduce_the_contract_ranges_and_means():
    ref = mc.astm_contract_table()
    assert mc.tables_equal(mc.table_with_means(mc.ours_rows(mc.ASTM_FIG6)), ref)
    assert mc.tables_equal(mc.table_with_means(mc.fatpack_exact(mc.ASTM_FIG6)), ref)
    assert mc.tables_equal(mc.table_with_means(mc.astm_three_point_rows(mc.ASTM_FIG6)), ref)
    assert mc.tables_equal(mc.table(mc.ours_rows(mc.ASTM_FIG6)), mc.ASTM_FIG6_TABLE)


def test_astm_comparison_detects_a_wrong_mean():
    """(4, 1, 1) replaced by (4, 99, 1): the range-only table misses it, the contract does not."""
    rows = [(4.0, 99.0, 1.0) if r == (4.0, 1.0, 1.0) else r for r in mc.fatpack_exact(mc.ASTM_FIG6)]
    assert rows != mc.fatpack_exact(mc.ASTM_FIG6)
    assert mc.tables_equal(mc.table(rows), mc.ASTM_FIG6_TABLE)
    assert not mc.tables_equal(mc.table_with_means(rows), mc.astm_contract_table())


def test_fatpack_default_call_uses_other_conventions_on_astm_fig6():
    """Binned ranges, residue closed as full cycles (repeated history).

    fatpack 1.x bins each value to the nearest point of -4 + c * 9 / k on this
    history (minimum -4, maximum 5). Hand values: k = 5000 gives step 0.0018,
    -2 -> -2.0002, 1 -> 1.0004, -1 -> -0.9994, 3 -> 3.0002, -3 -> -2.9992,
    4 -> 3.9992, so ranges 3.0006, 3.9996, 6.9984, 9 (largest shift 0.0016).
    k = 64 gives step 0.140625 and ranges 3.09375, 4.078125, 7.03125, 9.
    Each shift is at most one class width 9 / k.
    """
    k_default = inspect.signature(fatpack.find_rainflow_ranges).parameters["k"].default
    binned, full = mc.astm_fatpack_default()
    np.testing.assert_allclose(full, [3.0, 4.0, 7.0, 9.0])
    shift = np.max(np.abs(binned - full))
    width = 9.0 / k_default
    assert 0.0 < shift and (shift < width or math.isclose(shift, width, rel_tol=1e-9))
    if k_default == 5000:
        np.testing.assert_allclose(binned, [3.0006, 3.9996, 6.9984, 9.0], rtol=0, atol=1e-9)
        assert shift == pytest.approx(0.0016, abs=1e-9)
    k64, full64 = mc.astm_fatpack_default(k=64)
    np.testing.assert_array_equal(full64, full)
    np.testing.assert_allclose(k64, [3.09375, 4.078125, 7.03125, 9.0], rtol=0, atol=1e-9)
    assert np.max(np.abs(k64 - full)) == pytest.approx(0.09375, abs=1e-9)


@pytest.mark.parametrize("k", [0, -1, 2.5, True, np.bool_(True), None, "64", float("nan")])
def test_astm_fatpack_default_refuses_bad_k(k):
    """k must be a positive integer; None means fatpack's own default (accepted)."""
    if k is None:
        assert mc.astm_fatpack_default(k=None)[0].size == 4
        return
    with pytest.raises((TypeError, ValueError), match="^k must"):
        mc.astm_fatpack_default(k=k)


def test_astm_fatpack_default_accepts_numpy_int32_k():
    k64, _ = mc.astm_fatpack_default(k=np.int32(64))
    np.testing.assert_allclose(k64, [3.09375, 4.078125, 7.03125, 9.0], rtol=0, atol=1e-9)


@pytest.mark.parametrize("name", list(mc.random_histories()))
def test_random_histories_give_identical_range_mean_count_tables(name):
    y = mc.random_histories()[name]
    ours = mc.table_with_means(mc.ours_rows(y))
    theirs = mc.table_with_means(mc.fatpack_exact(y))
    assert mc.tables_equal(ours, theirs)
    assert mc.tables_equal(ours, mc.table_with_means(mc.astm_three_point_rows(y)))


def test_int32_history_counts_like_float():
    y = mc.random_histories()["integer-valued 1e4 (ties), seed 4"]
    yi = y.astype(np.int32)
    ref = mc.table_with_means(mc.ours_rows(y))
    assert mc.tables_equal(mc.table_with_means(mc.fatpack_exact(yi)), ref)
    assert mc.tables_equal(mc.table_with_means(mc.astm_three_point_rows(yi)), ref)
    assert mc.tables_equal(mc.table_with_means(mc.ours_rows(yi)), ref)


@pytest.mark.parametrize("y", [[0.0, 5.0, np.nan, -3.0, 2.0], [0.0, np.inf, 1.0], [np.nan] * 4])
def test_script_reversal_finder_refuses_non_finite(y):
    with pytest.raises(ValueError):
        mc.exact_reversals(y)
    with pytest.raises(ValueError):
        mc.astm_three_point_rows(y)


@pytest.mark.parametrize("name", ["two points (0, 10)", "monotonic 0..9", "plateaus", "empty"])
def test_pathological_histories_match_the_hand_count(name):
    """(range, mean) -> cycles, so a wrong mean fails; the three-point counter agrees too."""
    y, hand = mc.PATHOLOGICAL[name]
    assert all(isinstance(k, tuple) for k in hand)
    assert mc.tables_equal(mc.table_with_means(mc.ours_rows(y)), hand)
    assert mc.tables_equal(mc.table_with_means(mc.fatpack_exact(y)), hand)
    assert mc.tables_equal(mc.table_with_means(mc.astm_three_point_rows(y)), hand)


def test_plateau_hand_count_keeps_the_two_range_5_halves_apart():
    """Reversals 0, 5, -3, 2: halves (5, 2.5), (8, 1), (5, -0.5)."""
    assert mc.PATHOLOGICAL["plateaus"][1] == {(5.0, -0.5): 0.5, (5.0, 2.5): 0.5, (8.0, 1.0): 0.5}


@pytest.mark.parametrize("name,bad", [("two points (0, 10)", [(10.0, 99.0, 0.5)]),
                                      ("plateaus", [(5.0, 2.5, 0.5), (8.0, 1.0, 0.5), (5.0, 2.5, 0.5)])])
def test_pathological_report_row_detects_a_wrong_mean(name, bad, monkeypatch):
    """Same ranges and counts, wrong mean: the report row must disagree and say so."""
    original = mc.fatpack_exact
    y = mc.PATHOLOGICAL[name][0]

    def wrong_mean(h):
        return bad if list(h) == list(y) else original(h)

    monkeypatch.setattr(mc, "fatpack_exact", wrong_mean)
    row = next(r for r in mc.counting_rows() if r.case == name)
    assert not row.agree
    assert "fatpack differs from the hand count" in row.note


@pytest.mark.parametrize("name", ["two points (0, 10)", "monotonic 0..9", "plateaus", "empty"])
def test_pathological_report_rows_agree_on_the_real_counts(name):
    row = next(r for r in mc.counting_rows() if r.case == name)
    assert row.agree and "differs" not in row.note


@pytest.mark.parametrize("name", ["constant (10 x 5.0)", "one point"])
def test_no_reversal_histories_adapter_counts_nothing(name):
    y, hand = mc.PATHOLOGICAL[name]
    assert hand == {}
    assert mc.fatpack_exact(y) == []
    # digitalmodel emits one zero-range half cycle at the constant value (counting_contract treats it as inert).
    assert mc.table_with_means(mc.ours_rows(y)) == {(0.0, y[0]): 0.5}


def test_int32_plateau_history_keeps_the_means():
    y, hand = mc.PATHOLOGICAL["plateaus"]
    yi = np.asarray(y, np.int32)
    for rows in (mc.ours_rows(yi), mc.fatpack_exact(yi), mc.astm_three_point_rows(yi)):
        assert mc.tables_equal(mc.table_with_means(rows), hand)


@pytest.mark.parametrize("name", ["constant (10 x 5.0)", "one point", "empty"])
def test_no_reversal_rows_come_from_the_adapter_not_fatpack(name, monkeypatch):
    """With fewer than two reversals fatpack's kernel is never called."""

    def refuse(*_a, **_k):
        raise AssertionError("fatpack kernel called")

    monkeypatch.setattr(fatpack, "find_rainflow_cycles", refuse)
    assert mc.fatpack_exact(mc.PATHOLOGICAL[name][0]) == []


#: #5965 while open: range 0 binned at (1/20)/2 = 0.025 MPa, D air second segment,
#: 0.5 * 0.025^5 / 10^15.606 = 1.20967873908e-24.
ZERO_RANGE_DAMAGE = 1.20967873908e-24


def test_zero_range_half_cycle_damage_value():
    """#5965: hand arithmetic; abs=0 so that 0 or 1e-13 cannot pass."""
    assert 0.5 * 0.025**5 / 10**15.606 == pytest.approx(ZERO_RANGE_DAMAGE, rel=1e-5, abs=0.0)
    assert 0.0 != pytest.approx(ZERO_RANGE_DAMAGE, rel=1e-5, abs=0.0)
    assert 1e-13 != pytest.approx(ZERO_RANGE_DAMAGE, rel=1e-5, abs=0.0)


@pytest.mark.parametrize("y", [np.full(100, 50.0), np.array([50.0]), np.full(10, 5, np.int32)],
                         ids=["constant", "one point", "constant int32"])
def test_no_reversal_fatigue_life_damage_while_5965_open(y):
    """Records the defect's actual magnitude; when #5965 is fixed this fails with the xfail below."""
    from digitalmodel.fatigue.rainflow import fatigue_life

    assert fatigue_life(y, "D")["damage"] == pytest.approx(ZERO_RANGE_DAMAGE, rel=1e-5, abs=0.0)


@pytest.mark.xfail(strict=True, reason="#5965: zero range binned at 0.025 MPa gives non-zero damage")
def test_constant_history_fatigue_life_damage_is_zero():
    from digitalmodel.fatigue.rainflow import fatigue_life

    assert fatigue_life(np.full(100, 50.0), "D")["damage"] == 0.0


@pytest.mark.parametrize("y", [[0.0, 5.0, np.nan, -3.0, 2.0], [0.0, np.inf, 1.0]])
def test_non_finite_history_refused_by_both(y):
    with pytest.raises(ValueError):
        mc.ours_rows(y)
    # fatpack's find_reversals turns inf into NaN (numpy RuntimeWarning) before refusing.
    with np.errstate(invalid="ignore"), pytest.raises(ValueError):
        fatpack.find_rainflow_ranges(np.asarray(y))


@pytest.mark.parametrize(
    "y, index", [([0.0, 5.0, np.nan, -3.0, 2.0], 2), ([0.0, np.inf, 1.0], 1)]
)
def test_time_series_components_count_cycles_refuses_nan(y, index):
    """The entry point named in #5966, called directly; fixed on main by #6086."""
    from digitalmodel.signal_processing.time_series.time_series_components import (
        TimeSeriesComponents,
    )

    with pytest.raises(ValueError, match=f"first at index {index}"):
        TimeSeriesComponents().count_cycles(np.array(y))


def test_time_series_components_count_cycles_int32_matches_hand():
    """int32 input is accepted; (0, 5, -3, 2): halves (5, 2.5), (8, 1), (5, -0.5)."""
    from digitalmodel.signal_processing.time_series.time_series_components import (
        TimeSeriesComponents,
    )

    _, d = TimeSeriesComponents().count_cycles(np.array([0, 5, -3, 2], dtype=np.int32))
    rows = sorted(zip(d["range"].values(), d["mean"].values(), d["count"].values()))
    assert rows == [(5.0, -0.5, 0.5), (5.0, 2.5, 0.5), (8.0, 1.0, 0.5)]


@pytest.mark.xfail(strict=True, reason="registry adapter calls rainflow.extract_cycles, which accepts NaN")
def test_registered_pypi_rainflow_path_refuses_nan():
    """Registry sweep, kept separate: ``pypi_rainflow`` calls ``rainflow.extract_cycles`` itself."""
    assert mc.registered_paths_nonfinite()["pypi_rainflow"] == "ValueError"


def test_long_history_counts_identical():
    """3e5 samples: digitalmodel, fatpack and the script's three-point counter (99 829 cycles)."""
    y = mc.gaussian(300_000, 12)
    ours = mc.table_with_means(mc.ours_rows(y))
    assert mc.tables_equal(ours, mc.table_with_means(mc.fatpack_exact(y)))
    assert mc.tables_equal(ours, mc.table_with_means(mc.astm_three_point_rows(y)))
    assert sum(ours.values()) == pytest.approx(99_829, abs=1e-6)


# -- S-N curves -------------------------------------------------------------


@pytest.mark.parametrize("env", mc.ENVIRONMENTS)
@pytest.mark.parametrize("detail", list(mc.c203.CLASSES))
def test_sn_endurance_against_tabulated_segments(detail, env):
    s = mc.stress_grid(detail, env)
    hand = np.array([mc.hand_endurance(detail, env, v) for v in s])
    ours = mc.ours_endurance(detail, env, s)
    theirs = np.asarray(mc.fatpack_curve(detail, env).get_endurance(s), float)
    # digitalmodel: never above the tabulated life, at most 0.15339 % below.
    assert np.all(ours <= hand * (1 + 1e-12))
    assert np.all(ours >= hand * (1 - KNEE_ROUNDING))
    # fatpack: within the same band, either side.
    assert np.all(np.abs(theirs / hand - 1) <= KNEE_ROUNDING)
    if env == "free_corrosion":
        np.testing.assert_allclose(ours, theirs, rtol=1e-12)


def test_d_air_second_segment_fatpack_is_longer_than_the_table():
    """At 30 MPa (below the 52.63 MPa limit) fatpack's rebuilt log a2 exceeds 15.606."""
    hand = 10**15.606 / 30.0**5
    n_fp = float(mc.fatpack_curve("D", "air").get_endurance(30.0))
    n_ours = float(mc.ours_endurance("D", "air", 30.0)[0])
    assert n_ours == pytest.approx(hand, rel=1e-12)
    assert hand == pytest.approx(166_109_215.21, abs=0.01)
    assert n_fp == pytest.approx(166_364_398.09, abs=0.01)
    assert n_fp / hand - 1 == pytest.approx(10 ** (2 / 3000) - 1, rel=1e-9)  # +0.153624 %


def test_sn_agreement_tally_by_environment():
    """Program-to-program agreement: air 7/14, CP 7/14, free corrosion 14/14 = 28/42."""
    rows = mc.sn_rows()
    tally = {env: sum(r.agree for r in rows if r.case.endswith(env)) for env in mc.ENVIRONMENTS}
    assert tally == {"air": 7, "seawater_cp": 7, "free_corrosion": 14}
    differ = {r.case.split()[0] for r in rows if not r.agree}
    assert differ == {"B1", "B2", "C1", "D", "F", "F3", "W1"}
    # F1 and W3 agree with each other but not with the tabulated second segment.
    for case in ("F1 air", "W3 seawater_cp"):
        detail, env = case.split()
        s = mc.stress_grid(detail, env)
        hand = np.array([mc.hand_endurance(detail, env, v) for v in s])
        assert (mc.ours_endurance(detail, env, s) / hand - 1).min() == pytest.approx(
            10 ** (-1 / 3000) - 1, rel=1e-6)  # -0.076723 %


def test_cp_grid_anchor_is_the_extrapolated_first_segment():
    """F with CP: anchor 30.549 MPa; the curve gives 41.515 MPa at 1e7, knee 65.816 MPa at 1e6."""
    s = mc.stress_grid("F", "seawater_cp")
    assert s[0] / 0.5 == pytest.approx(30.549211, rel=1e-6)
    assert float(mc.ours_endurance("F", "seawater_cp", 41.514518)[0]) == pytest.approx(1e7, rel=1e-5)
    knee = 10 ** ((11.455 - 6) / 3)
    assert knee == pytest.approx(65.816280, rel=1e-6)
    assert s.min() < knee < s.max()


# -- Miner sums -------------------------------------------------------------


def test_miner_hand_blocks_d_air():
    hand = mc.miner_hand_d_air()
    terms = [n * s**3 / 10**12.164 for s, n in mc.MINER_HAND_BLOCKS[:2]]
    terms.append(5e7 * 30.0**5 / 10**15.606)
    np.testing.assert_allclose(terms, [0.236904731, 0.148065457, 0.301006780], atol=5e-10)
    assert hand == pytest.approx(0.685976968, abs=5e-10)
    assert mc.hand_miner("D", "air", *zip(*mc.MINER_HAND_BLOCKS)) == pytest.approx(hand, rel=1e-12)
    r, n = zip(*mc.MINER_HAND_BLOCKS)
    d_ours = mc.ours_miner("D", "air", r, n)
    d_fp = mc.fatpack_miner("D", "air", r, n)
    # q = 10^(2/3000): digitalmodel q*H + L, fatpack H + L/q (H above, L below the knee).
    assert d_ours == pytest.approx(0.686568373, abs=5e-10)
    assert d_fp == pytest.approx(0.685515260, abs=5e-10)
    assert hand <= d_ours <= hand * (1 + KNEE_ROUNDING)
    assert abs(d_fp / hand - 1) <= KNEE_ROUNDING


def test_hand_miner_unusual_inputs():
    """int32 ranges and counts, zero ranges and an empty history."""
    r32, n32 = np.array([120, 60, 30], np.int32), np.array([200_000, 1_000_000, 50_000_000], np.int32)
    hand = mc.miner_hand_d_air()
    assert mc.hand_miner("D", "air", r32, n32) == pytest.approx(hand, rel=1e-12)
    assert mc.ours_miner("D", "air", r32, n32) == pytest.approx(0.686568373, abs=5e-10)
    assert mc.fatpack_miner("D", "air", r32, n32) == pytest.approx(0.685515260, abs=5e-10)
    assert mc.hand_miner("D", "air", [0.0, 0.0], [0.5, 1.0]) == 0.0
    assert mc.hand_miner("D", "air", [], []) == 0.0


#: Report length (1e5 samples, seed 10): hand, digitalmodel, fatpack.
BROADBAND = {
    ("D", "air"): (0.002426188463, 0.002429406496, 0.002425680080),
    ("E", "air"): (0.003551821742, 0.003551821742, 0.003551821742),
    ("F", "seawater_cp"): (0.011393782445, 0.011406690552, 0.011389194068),
    ("F", "free_corrosion"): (0.016030631535, 0.016030631535, 0.016030631535),
}


@pytest.fixture(scope="module")
def broadband_counts():
    y = mc.gaussian(100_000, 10)
    return mc.ours_rows(y), mc.fatpack_exact(y), mc.astm_three_point_rows(y)


@pytest.mark.parametrize("detail,env", list(BROADBAND))
def test_broadband_miner_against_the_hand_sum(detail, env, broadband_counts):
    a, b, h = broadband_counts
    d_hand = mc.hand_miner(detail, env, [x[0] for x in h], [x[2] for x in h])
    d_ours = mc.ours_miner(detail, env, [x[0] for x in a], [x[2] for x in a])
    d_mixed = mc.ours_miner(detail, env, [x[0] for x in b], [x[2] for x in b])
    d_fp = mc.fatpack_miner(detail, env, [x[0] for x in b], [x[2] for x in b])
    want_hand, want_ours, want_fp = BROADBAND[(detail, env)]
    assert d_hand == pytest.approx(want_hand, abs=5e-13)
    assert d_ours == pytest.approx(want_ours, abs=5e-13)
    assert d_fp == pytest.approx(want_fp, abs=5e-13)
    # Counting adds nothing: fatpack's counts on digitalmodel's curve give digitalmodel's sum.
    assert d_mixed == pytest.approx(d_ours, rel=1e-12)
    # Neither mixed-segment total is exact: digitalmodel overstates, fatpack understates.
    assert d_fp <= d_hand * (1 + 1e-12) <= d_ours * (1 + 2e-12)
    assert math.isclose(d_fp, d_ours, rel_tol=1e-9) is (want_fp == want_ours)
