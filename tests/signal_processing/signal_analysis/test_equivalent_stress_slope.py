"""Rainflow equivalent range uses the selected S-N slope (#4275 item 9).

S_eq = (sum(n_i S_i^m) / N_ref)^(1/m) for a single-slope curve.
"""

import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
    FatigueDamageCalculator,
)


def _cycles():
    return pd.DataFrame({"range": [1.0, 2.0], "mean": [0.0, 0.0], "count": [1.0, 1.0]})


def test_equivalent_stress_uses_slope_five():
    # (1^5 + 2^5) / 2 = 16.5; 16.5^(1/5) = 1.751849
    s_eq = FatigueDamageCalculator().calculate_equivalent_stress(
        _cycles(), reference_cycles=2.0, m=5.0
    )
    assert s_eq == pytest.approx(16.5 ** (1.0 / 5.0), rel=1e-12)
    assert s_eq == pytest.approx(1.751849, abs=1e-6)


def test_equivalent_stress_default_slope_three_unchanged():
    # (1 + 8) / 2 = 4.5; 4.5^(1/3) = 1.650964
    s_eq = FatigueDamageCalculator().calculate_equivalent_stress(
        _cycles(), reference_cycles=2.0
    )
    assert s_eq == pytest.approx(4.5 ** (1.0 / 3.0), rel=1e-12)


def test_equivalent_stress_reproduces_miner_damage():
    # A single-slope curve N = A S^-m: n_ref / N(S_eq) equals sum n_i / N(S_i).
    m, a_const, n_ref = 4.0, 1e12, 2e6
    cycles = pd.DataFrame(
        {"range": [50.0, 80.0, 120.0], "mean": [0.0] * 3, "count": [1e5, 3e4, 2e3]}
    )
    calc = FatigueDamageCalculator()
    damage = calc.calculate_damage(cycles, {"A": a_const, "m": m})["total_damage"]
    s_eq = calc.calculate_equivalent_stress(cycles, reference_cycles=n_ref, m=m)
    assert n_ref * s_eq**m / a_const == pytest.approx(damage, rel=1e-12)


def test_equivalent_stress_rejects_nonpositive_slope():
    with pytest.raises(ValueError, match="slope"):
        FatigueDamageCalculator().calculate_equivalent_stress(_cycles(), m=0.0)


def test_equivalent_stress_integer_columns_do_not_overflow():
    # 1e5 * 10000^5 = 1e25 exceeds int64; equal cycles must return the range.
    cycles = pd.DataFrame({"range": [10_000], "mean": [0], "count": [100_000]})
    s_eq = FatigueDamageCalculator().calculate_equivalent_stress(
        cycles, reference_cycles=1e5, m=5
    )
    assert s_eq == pytest.approx(10_000.0, rel=1e-12)
