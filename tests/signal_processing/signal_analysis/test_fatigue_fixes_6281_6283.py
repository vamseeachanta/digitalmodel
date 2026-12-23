"""signal_analysis fatigue fixes (#6283, #6282, #6281).

#6283: ``RainflowCounter.validate_against_astm`` compares the count of the
ASTM E1049-85 section 5.4.4 worked example (-2, 1, -3, 5, -1, 3, -4, 4, -2)
with its published count: range 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0, 9: 0.5 cycles.

#6282: ``SNCurve.get_allowable_cycles`` accepts integer stress ranges.

#6281: the API RP 2A WJ curve is the catalogue record 'API-RP-2A:WJ:air'
(API RP 2A-WSD, 21st edition with Supplements 1 to 3, Table 5.5.1-1:
log a = 12.48, m = 3 to 1e7 cycles, then log a = 16.13, m = 5). X and X'
refuse to run as unconfirmed (#4265).
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.sn_library import UnconfirmedSNCurveError, get_library_curve
from digitalmodel.signal_processing.signal_analysis import RainflowCounter
from digitalmodel.signal_processing.signal_analysis.core import rainflow as rainflow_mod
from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
    FatigueDamageCalculator,
)

ASTM_EXAMPLE = [-2, 1, -3, 5, -1, 3, -4, 4, -2]


def _wj():
    return SNCurve("standard", standard="API", **{"class": "WJ"})


# --- #6283 -----------------------------------------------------------------

@pytest.mark.parametrize("method", ["astm", "half_cycle"])
def test_astm_example_count_is_reproduced(method):
    assert RainflowCounter(method=method).validate_against_astm() is True
    assert RainflowCounter(method=method).validate_against_astm(ASTM_EXAMPLE) is True


def test_validation_fails_for_a_wrong_count(monkeypatch):
    """A counter that drops the last residual half cycle must not pass."""
    real = rainflow_mod.count_astm_cycles

    def drop_last(signal):
        return list(real(signal))[:-1]

    monkeypatch.setattr(rainflow_mod, "count_astm_cycles", drop_last)
    assert RainflowCounter().validate_against_astm() is False


def test_validation_refuses_a_history_without_a_published_count():
    with pytest.raises(ValueError, match="ASTM E1049-85 example"):
        RainflowCounter().validate_against_astm([0, 0])


def test_validation_leaves_counted_cycles_unchanged():
    counter = RainflowCounter()
    cycles = counter.count_cycles([0, 100, 0])
    counter.validate_against_astm()
    assert counter.cycles is cycles


# --- #6282 -----------------------------------------------------------------

@pytest.mark.parametrize("stress", [50, np.int64(50), np.array([50, 100], dtype=np.int64)])
def test_integer_stress_matches_float_stress(stress):
    curve = SNCurve("power_law", A=1e12, m=3.0, fatigue_limit=60.0)
    expected = curve.get_allowable_cycles(np.asarray(stress, dtype=float))
    np.testing.assert_array_equal(curve.get_allowable_cycles(stress), expected)
    assert np.isinf(curve.get_allowable_cycles(stress)).any()


@pytest.mark.parametrize("stress", [50, np.int64(50), [30, 50, 100]])
def test_integer_stress_on_standard_curves(stress):
    s = np.asarray(stress, dtype=float)
    for curve in (_wj(), SNCurve("standard", standard="DNV", **{"class": "D"})):
        np.testing.assert_array_equal(curve.get_allowable_cycles(stress),
                                      curve.get_allowable_cycles(s))
    # Continuity-mode bilinear user curve with a cut-off below 40 MPa.
    curve = SNCurve("bilinear", A=1e12, m=3.0, m2=5.0, N_transition=1e7,
                    fatigue_limit=40.0)
    np.testing.assert_array_equal(curve.get_allowable_cycles(stress),
                                  curve.get_allowable_cycles(s))


def test_nan_stress_gives_nan_life():
    power = SNCurve("power_law", A=1e12, m=3.0, fatigue_limit=60.0)
    bilinear = SNCurve("bilinear", A=1e12, m=3.0, m2=5.0, fatigue_limit=40.0)
    for curve in (power, bilinear, _wj()):
        n = curve.get_allowable_cycles([np.nan, 100.0])
        assert np.isnan(n[0]) and np.isfinite(n[1])


# --- #6281 -----------------------------------------------------------------

def test_api_wj_published_curve_values():
    """N = 10**12.48 * S**-3 above the knee, 10**16.13 * S**-5 below it."""
    n = _wj().get_allowable_cycles([30.0, 50.0, 100.0])
    np.testing.assert_allclose(
        n,
        [10**16.13 * 30.0**-5, 10**16.13 * 50.0**-5, 10**12.48 * 100.0**-3],
        rtol=1e-12,
    )
    # 5.55e8, 4.32e7, 3.02e6 cycles (before #6281: 8.81e6, 1.74e6, 1.94e5).
    np.testing.assert_allclose(n, [5.55e8, 4.32e7, 3.02e6], rtol=1e-3)


def test_api_wj_agrees_with_the_fatigue_library():
    record = get_library_curve("API-RP-2A:WJ:air")
    s = np.array([5.0, 20.0, 40.0, 60.0, 66.0, 68.0, 80.0, 150.0, 400.0])
    np.testing.assert_allclose(_wj().get_allowable_cycles(s), record.cycles(s), rtol=1e-12)
    params = _wj().get_curve_parameters()
    assert params["curve_id"] == "API-RP-2A:WJ:air"
    assert "21st edition" in params["standard_edition"]
    assert "Table 5.5.1-1" in params["source"]


def test_api_wj_damage_uses_both_segments():
    """Miner sum for 1e6 cycles at 100 MPa plus 1e7 cycles at 50 MPa."""
    calc = FatigueDamageCalculator()
    cycles = pd.DataFrame({"range": [100.0, 50.0], "mean": [0.0, 0.0],
                           "count": [1e6, 1e7]})
    damage = calc.calculate_damage(cycles, _wj().get_curve_parameters())["total_damage"]
    expected = 1e6 / (10**12.48 * 100.0**-3) + 1e7 / (10**16.13 * 50.0**-5)
    assert damage == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("cls", ["X", "X_prime"])
def test_api_x_curves_refuse_as_unconfirmed(cls):
    with pytest.raises(UnconfirmedSNCurveError):
        SNCurve("standard", standard="API", **{"class": cls})
