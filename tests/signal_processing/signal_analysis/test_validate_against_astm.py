"""RainflowCounter.validate_against_astm compares against the hand-derived table.

The expected table is CONTRACT_EXACT in digitalmodel.fatigue.counting_contract:
the ASTM E1049-85 worked signal [-2, 1, -3, 5, -1, 3, -4, 4, -2], whose
counts by range are 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0, 9: 0.5.
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis.core import rainflow
from digitalmodel.signal_processing.signal_analysis.core.rainflow import RainflowCounter


@pytest.mark.parametrize("method", ["astm", "half_cycle"])
def test_correct_counter_passes(method):
    assert RainflowCounter(method=method).validate_against_astm() is True


@pytest.mark.parametrize(
    "corrupt",
    [
        lambda cycles: cycles[:-1],  # one residual half cycle lost
        lambda cycles: cycles + cycles[:1],  # one half cycle counted twice
    ],
    ids=["missing-cycle", "extra-cycle"],
)
def test_wrong_counter_fails(monkeypatch, corrupt):
    real = rainflow.count_astm_cycles
    monkeypatch.setattr(rainflow, "count_astm_cycles", lambda s: corrupt(list(real(s))))
    assert RainflowCounter().validate_against_astm() is False


def test_wrong_mean_fails(monkeypatch):
    real = rainflow.count_astm_cycles

    def shifted(signal):
        return list(real(np.asarray(signal, dtype=float) + 1.0))

    monkeypatch.setattr(rainflow, "count_astm_cycles", shifted)
    assert RainflowCounter().validate_against_astm() is False


def test_stored_cycles_are_kept():
    counter = RainflowCounter()
    mine = counter.count_cycles([0.0, 10.0, 0.0])
    counter.validate_against_astm()
    pd.testing.assert_frame_equal(counter.cycles, mine)


@pytest.mark.parametrize(
    "signal",
    [[-2, 1, -3], np.array([1.0, 2.0]), np.int32(3), float("nan"), True, np.bool_(True), "abc"],
    ids=["list", "array", "int32", "nan", "bool", "numpy-bool", "text"],
)
def test_signal_argument_refused(signal):
    with pytest.raises(TypeError, match="takes no signal"):
        RainflowCounter().validate_against_astm(signal)
