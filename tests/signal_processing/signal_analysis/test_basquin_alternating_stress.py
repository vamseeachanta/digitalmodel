"""Basquin damage uses the alternating stress, half the range (#6072).

Basquin: S_a = sigma_f * (2N)^b, with S_a = range / 2, so
N = 0.5 * (S_a / sigma_f)^(1/b). Hand value for range 500 MPa,
sigma_f 1000 MPa, b -0.1: S_a = 250, 2N = 0.25^-10 = 1,048,576,
N = 524,288, D = 1/524288 = 1.9073486328125e-06.
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
    FatigueDamageCalculator,
)

CURVE = {"type": "basquin", "sigma_f": 1000.0, "b": -0.1}
EXPECTED_DAMAGE = 1.0 / 524288.0  # 1.9073486328125e-06


def _damage(cycles, method="miners", curve=CURVE, **kwargs):
    calc = FatigueDamageCalculator(method=method)
    return calc.calculate_damage(cycles, dict(curve), **kwargs)["total_damage"]


def _one_cycle(dtype=float):
    return pd.DataFrame(
        {"range": [500], "mean": [0], "count": [1]}
    ).astype(dtype)


def test_allowable_cycles_use_half_the_range():
    n_allowable = FatigueDamageCalculator()._calculate_allowable_cycles(500.0, CURVE)
    assert n_allowable == pytest.approx(524288.0, rel=1e-12, abs=0)


@pytest.mark.parametrize("method", ["miners", "modified_miners"])
def test_single_cycle_damage_matches_hand_value(method):
    damage = _damage(_one_cycle(), method=method)
    assert damage == pytest.approx(EXPECTED_DAMAGE, rel=1e-12, abs=0)


def test_round_trip_through_basquin_amplitude():
    # A range of 2 * sigma_f * (2N)^b must give exactly N allowable cycles.
    # For N = 1e6 that is about 468.73458231842 MPa; keep full precision,
    # since a rounded 468.73 MPa gives about 1,000,097.76 cycles.
    n_target = 1.0e6
    stress_range = 2.0 * 1000.0 * (2.0 * n_target) ** -0.1
    cycles = pd.DataFrame({"range": [stress_range], "mean": [0.0], "count": [1.0]})
    assert _damage(cycles) == pytest.approx(1.0 / n_target, rel=1e-12, abs=0)


def test_zero_mean_goodman_correction_leaves_damage_unchanged():
    # The correction treats range / 2 as S_a; at zero mean S_a_eq = S_a.
    damage = _damage(_one_cycle(), mean_stress_correction="goodman")
    assert damage == pytest.approx(EXPECTED_DAMAGE, rel=1e-12, abs=0)


@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32])
def test_numpy_numeric_types_give_same_damage(dtype):
    assert _damage(_one_cycle(dtype)) == pytest.approx(
        EXPECTED_DAMAGE, rel=1e-12, abs=0
    )


def test_missing_mean_column_is_not_needed_without_correction():
    cycles = pd.DataFrame({"range": [500.0], "count": [1.0]})
    assert _damage(cycles) == pytest.approx(EXPECTED_DAMAGE, rel=1e-12, abs=0)


@pytest.mark.parametrize("ranges", [[np.nan], [500.0, np.nan], [np.nan, np.nan]])
def test_nan_range_is_rejected(ranges):
    cycles = pd.DataFrame(
        {"range": ranges, "mean": [0.0] * len(ranges), "count": [1.0] * len(ranges)}
    )
    with pytest.raises(ValueError, match="stress range"):
        _damage(cycles)


# The 2^(-1/b) = 1,024 factor holds only for unclamped life and linear Miner
# damage. These cases pin the three places where the change differs (#6142).


def test_range_at_sigma_f_is_no_longer_clamped_to_one_cycle():
    # Old: N = 0.5 * 1^-10 = 0.5, clamped to 1, so D = 1.
    # New: S_a = 500, N = 0.5 * 0.5^-10 = 512, D = 1/512. Factor 512, not 1,024.
    cycles = pd.DataFrame({"range": [1000.0], "mean": [0.0], "count": [1.0]})
    assert _damage(cycles) == pytest.approx(1.0 / 512.0, rel=1e-12, abs=0)


def test_nonlinear_damage_squares_the_cycle_ratio_at_500_mpa():
    # alpha = 0.4 * 500 / 100 = 2, so D = (1/524288)^2 (old (1/512)^2).
    # Reduction 1,024^2 = 1,048,576.
    damage = _damage(_one_cycle(), method="nonlinear")
    assert damage == pytest.approx((1.0 / 524288.0) ** 2, rel=1e-12, abs=0)


def test_modified_miners_no_longer_crosses_the_30_percent_threshold():
    # Two rows of 160 cycles at 500 MPa. Old: 160/512 = 0.3125 > 0.3, then
    # 1.2 * 160/512, total 0.6875. New: 320/524288 = 0.0006103515625.
    # Reduction 1,126.4.
    cycles = pd.DataFrame(
        {"range": [500.0, 500.0], "mean": [0.0, 0.0], "count": [160.0, 160.0]}
    )
    damage = _damage(cycles, method="modified_miners")
    assert damage == pytest.approx(0.0006103515625, rel=1e-12, abs=0)


def test_modified_miners_int32_counts_match_float():
    cycles = pd.DataFrame(
        {"range": [500, 500], "mean": [0, 0], "count": [160, 160]}
    ).astype(np.int32)
    damage = _damage(cycles, method="modified_miners")
    assert damage == pytest.approx(0.0006103515625, rel=1e-12, abs=0)
