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
        EXPECTED_DAMAGE, rel=1e-6, abs=0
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
