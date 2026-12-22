"""fatpack pilot (scripts/oss_pilots/fatpack_pilot.py) against pinned values.

Skips cleanly when the optional package ``fatpack`` is absent; it is not a
dependency of digitalmodel. Hand values:

* E air, 1e7 cycles at 46 MPa: N = 10^15.350 / 46^5 = 1.08695e7, D = 0.920003
  (tests/fatigue/test_c203_variable_amplitude.py).
* D air, 100 MPa: N = 10^12.164 / 100^3 = 1,458,814 (DNV-RP-C203 2011 Table 2-1).
* ASTM E1049 Fig. 6 history: CONTRACT_EXACT hand table.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

fatpack = pytest.importorskip("fatpack")

_PATH = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "fatpack_pilot.py"
_spec = importlib.util.spec_from_file_location("fatpack_pilot", _PATH)
pilot = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("fatpack_pilot", pilot)
_spec.loader.exec_module(pilot)


def test_fatpack_counts_astm_fig6_exactly():
    from digitalmodel.fatigue.counting_contract import (
        CONTRACT_EXACT,
        ResidualPolicy,
        check_counting_contract,
        check_exact_distribution,
    )

    sig = np.asarray(CONTRACT_EXACT["signal"], dtype=float)
    cc = pilot.fatpack_cycle_count(sig)
    assert check_exact_distribution(cc, CONTRACT_EXACT["expected"]) == []
    assert check_counting_contract(cc, sig, ResidualPolicy.RETAIN) == []


def test_fatpack_e_air_46_mpa_matches_hand_value():
    d = pilot.fatpack_damage(pilot.dnv_c203_air_curve("E"), [46.0], [1e7])
    assert d == pytest.approx(1e7 / (10**15.350 / 46.0**5), rel=1e-9)
    assert d == pytest.approx(0.920003, abs=1e-6)


def test_fatpack_d_air_100_mpa_matches_table_first_segment():
    n = float(pilot.dnv_c203_air_curve("D").get_endurance(100.0))
    assert n == pytest.approx(1_458_814, rel=1e-6)


def test_broadband_counts_identical_and_damage_gap_is_the_knee_correction():
    """Cycle tables agree exactly; the damage gap (<= 0.1536 %, #5433) comes
    from the S-N curve, not from counting."""
    from digitalmodel.fatigue.rainflow import rainflow_count

    y = pilot.broadband_signal(n=20_000)
    df = rainflow_count(y)
    cc = pilot.fatpack_cycle_count(y)
    ours = np.sort(df["stress_range"].to_numpy() * 2 * df["cycles"].to_numpy())
    theirs = np.sort(cc.ranges * 2 * cc.counts)
    np.testing.assert_allclose(ours, theirs, rtol=0, atol=1e-9)
    d_ours = pilot.ours_damage("D", df["stress_range"], df["cycles"])
    assert pilot.ours_damage("D", cc.ranges, cc.counts) == pytest.approx(d_ours, rel=1e-12)
    d_fp = pilot.fatpack_damage(pilot.dnv_c203_air_curve("D"), cc.ranges, cc.counts)
    assert d_fp <= d_ours
    assert (d_ours - d_fp) / d_ours <= 0.001536
