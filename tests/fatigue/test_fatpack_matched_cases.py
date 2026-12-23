"""fatpack matched cases for pilot P15 (scripts/oss_pilots/fatpack_matched_cases.py).

fatpack and digitalmodel compute the same quantity from the same input:
rainflow cycle tables, DNV-RP-C203 (2011) endurances and Miner sums. The
module skips when the optional package ``fatpack`` is absent; it is not a
dependency of digitalmodel. Report: docs/oss-landscape/fatpack-matched-cases.md.

Hand values:

* ASTM E1049-85 Fig. 6 history: range 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0,
  9: 0.5 cycles (Sec. 5.4.4 table).
* Constant and one-point histories: no reversal, no cycle, damage 0.
* D air, blocks 2e5 x 120 MPa, 1e6 x 60 MPa, 5e7 x 30 MPa:
  D = 2e5 * 120^3 / 10^12.164 + 1e6 * 60^3 / 10^12.164 + 5e7 * 30^5 / 10^15.606
  = 0.236877 + 0.148067 + 0.301033 = 0.685977.
"""

from __future__ import annotations

import importlib.util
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
#: segments, DNV-RP-C203 (2011) Tables 2-1 and 2-2 (#5433), 0.15363 % rounded up.
KNEE_ROUNDING = 0.00154


# -- counting ---------------------------------------------------------------


def test_astm_fig6_both_reproduce_the_hand_table():
    assert mc.tables_equal(mc.table(mc.ours_rows(mc.ASTM_FIG6)), mc.ASTM_FIG6_TABLE)
    assert mc.tables_equal(mc.table(mc.fatpack_exact(mc.ASTM_FIG6)), mc.ASTM_FIG6_TABLE)


def test_fatpack_default_call_uses_other_conventions_on_astm_fig6():
    """k = 64 load classes shift ranges; the residue is closed as full cycles."""
    k64, full = mc.astm_fatpack_default()
    np.testing.assert_allclose(full, [3.0, 4.0, 7.0, 9.0])
    assert np.max(np.abs(k64 - full)) > 0.05


@pytest.mark.parametrize("name", list(mc.random_histories()))
def test_random_histories_give_identical_range_mean_count_tables(name):
    y = mc.random_histories()[name]
    ours = mc.table_with_means(mc.ours_rows(y))
    theirs = mc.table_with_means(mc.fatpack_exact(y))
    assert mc.tables_equal(ours, theirs)


@pytest.mark.parametrize("name", ["two points (0, 10)", "monotonic 0..9", "plateaus", "empty"])
def test_pathological_histories_match_the_hand_count(name):
    y, hand = mc.PATHOLOGICAL[name]
    assert mc.tables_equal(mc.table(mc.ours_rows(y)), hand)
    assert mc.tables_equal(mc.table(mc.fatpack_exact(y)), hand)


@pytest.mark.parametrize("name", ["constant (10 x 5.0)", "one point"])
def test_no_reversal_histories_fatpack_counts_nothing(name):
    y, hand = mc.PATHOLOGICAL[name]
    assert hand == {}
    assert mc.fatpack_exact(y) == []
    # digitalmodel emits one zero-range half cycle (counting_contract treats it as inert).
    assert mc.table(mc.ours_rows(y)) == {0.0: 0.5}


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


@pytest.mark.xfail(strict=True, reason="#5966: count_cycles accepts NaN and drops ranges")
def test_registered_pypi_rainflow_path_refuses_nan():
    assert mc.registered_paths_nonfinite()["pypi_rainflow"] == "ValueError"


def test_long_history_counts_identical():
    y = mc.gaussian(300_000, 12)
    assert mc.tables_equal(mc.table_with_means(mc.ours_rows(y)), mc.table_with_means(mc.fatpack_exact(y)))


# -- S-N curves -------------------------------------------------------------


@pytest.mark.parametrize("env", mc.ENVIRONMENTS)
@pytest.mark.parametrize("detail", list(mc.c203.CLASSES))
def test_sn_endurance_against_tabulated_segments(detail, env):
    s = mc.stress_grid(detail, env)
    hand = np.array([mc.hand_endurance(detail, env, v) for v in s])
    ours = mc.ours_endurance(detail, env, s)
    theirs = np.asarray(mc.fatpack_curve(detail, env).get_endurance(s), float)
    # digitalmodel: never above the tabulated life, at most 0.1536 % below.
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
    assert n_fp / hand - 1 == pytest.approx(0.001536, abs=1e-6)


# -- Miner sums -------------------------------------------------------------


def test_miner_hand_blocks_d_air():
    hand = mc.miner_hand_d_air()
    assert hand == pytest.approx(0.685977, abs=1e-6)
    r, n = zip(*mc.MINER_HAND_BLOCKS)
    d_ours = mc.ours_miner("D", "air", r, n)
    d_fp = mc.fatpack_miner("D", "air", r, n)
    assert hand <= d_ours <= hand * (1 + KNEE_ROUNDING)
    assert abs(d_fp / hand - 1) <= KNEE_ROUNDING


@pytest.mark.parametrize("detail,env,same", [("D", "air", False), ("E", "air", True),
                                             ("F", "seawater_cp", False), ("F", "free_corrosion", True)])
def test_broadband_miner_difference_comes_only_from_the_curve(detail, env, same):
    y = mc.gaussian(50_000, 10)
    a, b = mc.ours_rows(y), mc.fatpack_exact(y)
    d_ours = mc.ours_miner(detail, env, [x[0] for x in a], [x[2] for x in a])
    d_mixed = mc.ours_miner(detail, env, [x[0] for x in b], [x[2] for x in b])
    d_fp = mc.fatpack_miner(detail, env, [x[0] for x in b], [x[2] for x in b])
    assert d_mixed == pytest.approx(d_ours, rel=1e-12)
    assert math.isclose(d_fp, d_ours, rel_tol=1e-9) is same
    assert d_fp <= d_ours
