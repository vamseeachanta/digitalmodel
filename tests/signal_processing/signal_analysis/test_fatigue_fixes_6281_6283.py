"""signal_analysis fatigue fixes (#6283, #6282, #6281).

#6283: ``RainflowCounter.validate_against_astm`` counts the ASTM E1049-85
section 5.4.4 worked example (-2, 1, -3, 5, -1, 3, -4, 4, -2) with the
receiver's own counter and compares every (range, mean, count) row with
``counting_contract.CONTRACT_EXACT`` (#7096); a missing column, a nonfinite
value or a negative count returns False.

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
from digitalmodel.structural.rainflow_cycles import RainflowCycle

ASTM_EXAMPLE = [-2, 1, -3, 5, -1, 3, -4, 4, -2]


def _wj():
    return SNCurve("standard", standard="API", **{"class": "WJ"})


# --- #6283 -----------------------------------------------------------------

@pytest.mark.parametrize("method", ["astm", "half_cycle"])
def test_astm_example_count_is_reproduced(method):
    assert RainflowCounter(method=method).validate_against_astm() is True


def test_validation_fails_for_a_wrong_count(monkeypatch):
    """A counter that drops the last residual half cycle must not pass."""
    real = rainflow_mod.count_astm_cycles

    def drop_last(signal):
        return list(real(signal))[:-1]

    monkeypatch.setattr(rainflow_mod, "count_astm_cycles", drop_last)
    assert RainflowCounter().validate_against_astm() is False


def test_validation_fails_for_an_extra_nan_half_cycle(monkeypatch):
    """A NaN-range half cycle must not vanish in the groupby (review round 1, point 4)."""
    real = rainflow_mod.count_astm_cycles

    def add_nan(signal):
        return [*real(signal), RainflowCycle(float("nan"), 0.0, 0.5, 0, 1)]

    monkeypatch.setattr(rainflow_mod, "count_astm_cycles", add_nan)
    assert RainflowCounter().validate_against_astm() is False


class _DropsLast(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        return super().count_cycles(*args, **kwargs).iloc[:-1]


class _NanCount(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df["count"] = np.nan
        return df


class _InfRange(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df.loc[df.index[0], "range"] = np.inf
        return df


class _NoCountColumn(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        return super().count_cycles(*args, **kwargs).drop(columns="count")


class _NoRangeColumn(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        return super().count_cycles(*args, **kwargs).drop(columns="range")


class _NoMeanColumn(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        return super().count_cycles(*args, **kwargs).drop(columns="mean")


class _NotAFrame(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        return None


class _NanMean(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df.loc[df.index[-1], "mean"] = np.nan
        return df


class _ShiftedMean(RainflowCounter):
    """Right ranges and counts, every mean +1: the (range, mean) table differs."""

    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df["mean"] = df["mean"] + 1.0
        return df


class _LastCountNan(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df.loc[df.index[-1], "count"] = np.nan
        return df


class _BoolCounts(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df["count"] = True
        return df


class _TimedeltaRanges(RainflowCounter):
    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        df["range"] = pd.to_timedelta(df["range"], unit="s")
        return df


class _Int32Counts(RainflowCounter):
    """A correct count held as int32 ranges and float32 counts still passes."""

    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs).copy()
        return df.astype({"range": np.int32, "count": np.float32})


class _OffsettingCounts(RainflowCounter):
    """Adds +0.5 and -0.5 cycles at the published row (3, -0.5), which net to
    zero, so the summed table still matches (r2 point 3)."""

    def count_cycles(self, *args, **kwargs):
        df = super().count_cycles(*args, **kwargs)
        extra = pd.DataFrame({"range": [3.0, 3.0], "mean": [-0.5, -0.5],
                              "count": [0.5, -0.5]})
        return pd.concat([df, extra], ignore_index=True)


@pytest.mark.parametrize("cls", [_DropsLast, _NanCount, _InfRange, _NoCountColumn,
                                 _NoRangeColumn, _NoMeanColumn, _NotAFrame, _NanMean,
                                 _ShiftedMean, _LastCountNan, _BoolCounts,
                                 _TimedeltaRanges, _OffsettingCounts])
def test_validation_runs_the_receivers_own_counter(cls):
    """A broken subclass fails validation (review round 1, point 3)."""
    assert cls().validate_against_astm() is False


def test_validation_accepts_numpy_integer_ranges():
    assert _Int32Counts().validate_against_astm() is True


def test_subclass_validation_leaves_counted_cycles_unchanged():
    counter = _DropsLast()
    counter.count_cycles([0, 100, 0, 50, 0])
    cycles = counter.cycles
    counter.validate_against_astm()
    assert counter.cycles is cycles


@pytest.mark.parametrize("signal", [[0, 0], ASTM_EXAMPLE, np.array(ASTM_EXAMPLE)])
def test_validation_refuses_a_signal_argument(signal):
    """The check runs on the fixed worked signal only (#7096): even the
    example list itself is refused."""
    with pytest.raises(TypeError, match="takes no signal"):
        RainflowCounter().validate_against_astm(signal)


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


@pytest.mark.parametrize("stress", [50, np.int64(50), np.int32(50), [30, 50, 100],
                                    np.array([30, 50, 100], dtype=np.int32)])
def test_integer_stress_on_standard_curves(stress):
    s = np.asarray(stress, dtype=float)
    for curve in (_wj(), SNCurve("standard", standard="DNV", **{"class": "D"}),
                  SNCurve("standard", standard="BS", **{"class": "C"})):
        np.testing.assert_array_equal(curve.get_allowable_cycles(stress),
                                      curve.get_allowable_cycles(s))
    # Continuity-mode bilinear user curve with a cut-off below 40 MPa.
    curve = SNCurve("bilinear", A=1e12, m=3.0, m2=5.0, N_transition=1e7,
                    fatigue_limit=40.0)
    np.testing.assert_array_equal(curve.get_allowable_cycles(stress),
                                  curve.get_allowable_cycles(s))


@pytest.mark.parametrize("stress", [np.datetime64("2026-12-24"), np.timedelta64(100, "s"),
                                    True, np.True_, [True] * 2, "100", None,
                                    np.array([np.timedelta64(100, "s")], dtype=object),
                                    np.array([True], dtype=object), [None, 100.0]])
def test_non_numeric_stress_is_refused(stress):
    """Dates, times, booleans, text and None raise TypeError on every curve
    rather than being read as MPa (r2 point 2; mirrors #6602)."""
    for curve in _all_curves():
        with pytest.raises(TypeError, match="real numbers"):
            curve.get_allowable_cycles(stress)


def _all_curves():
    return (SNCurve("power_law", A=1e12, m=3.0, fatigue_limit=60.0),
            SNCurve("bilinear", A=1e12, m=3.0, m2=5.0, fatigue_limit=40.0),
            _wj(), SNCurve("standard", standard="BS", **{"class": "C"}),
            SNCurve("standard", standard="BS", **{"class": "D"}),
            SNCurve("standard", standard="DNV", **{"class": "D"}))


def test_nan_stress_gives_nan_life_on_every_curve():
    """NaN life on all curves, including the catalogue records that raise on
    NaN themselves (r2 point 1); 2-D shape kept."""
    for curve in _all_curves():
        for first in ([np.nan, 100.0], [100.0, np.nan]):
            n = curve.get_allowable_cycles(first)
            assert np.isnan(n).tolist() == np.isnan(first).tolist()
            assert np.isfinite(n[~np.isnan(first)]).all()
        grid = curve.get_allowable_cycles([[30.0, 100.0], [np.nan, 50.0]])
        assert grid.shape == (2, 2) and np.isnan(grid[1, 0])
        # Other entries equal their own lives (inf below a fatigue limit).
        np.testing.assert_array_equal(grid[[0, 0, 1], [0, 1, 1]],
                                      curve.get_allowable_cycles([30.0, 100.0, 50.0]))


@pytest.mark.parametrize("stress", [pd.Series([30.0, 100.0], dtype=object),
                                    np.array([30.0, 100.0], dtype=object),
                                    np.array([30, 100], dtype=object),
                                    [30, 100.0, np.int32(50)]])
def test_object_dtype_reals_match_float(stress):
    """Object arrays of real numbers are converted, as in the S-N library (#6626)."""
    s = np.asarray(stress, dtype=float)
    for curve in _all_curves():
        np.testing.assert_array_equal(curve.get_allowable_cycles(stress),
                                      curve.get_allowable_cycles(s))


def test_python_int_beyond_int64_is_converted():
    big = 2**70
    for curve in _all_curves():
        np.testing.assert_array_equal(curve.get_allowable_cycles([big]),
                                      curve.get_allowable_cycles([float(big)]))


def test_object_nan_stress_gives_nan_life():
    for curve in _all_curves():
        n = curve.get_allowable_cycles(np.array([np.nan, 100.0], dtype=object))
        assert np.isnan(n[0]) and np.isfinite(n[1])


def test_nan_stress_gives_nan_life():
    power = SNCurve("power_law", A=1e12, m=3.0, fatigue_limit=60.0)
    bilinear = SNCurve("bilinear", A=1e12, m=3.0, m2=5.0, fatigue_limit=40.0)
    bs_c = SNCurve("standard", standard="BS", **{"class": "C"})
    for curve in (power, bilinear, _wj(), bs_c):
        n = curve.get_allowable_cycles([np.nan, 100.0])
        assert np.isnan(n[0]) and np.isfinite(n[1])
        assert np.isnan(curve.get_allowable_cycles(np.nan))
        assert np.isnan(curve.get_allowable_cycles([np.nan, np.nan])).all()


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


def test_api_wj_ratio_to_the_former_curve():
    """Published multipliers (review round 1, point 1): N_new / N_old with
    N_old = 4.24e11 * S**-3.17. 63.023 at 30, 24.747 at 50, 14.485 at 67,
    15.582 at 100 MPa; minimum 14.449 at the computed knee (67.0914 MPa)."""
    s = np.array([30.0, 50.0, 67.0, 100.0])
    ratio = _wj().get_allowable_cycles(s) / (4.24e11 * s**-3.17)
    np.testing.assert_allclose(ratio, [63.0235, 24.7468, 14.4850, 15.5824], atol=5e-5)
    # Ratio ~ S**-1.83 below the knee and S**0.17 above it, so its lowest value
    # is just below the knee: 10**16.13 * knee**-5 / (4.24e11 * knee**-3.17).
    knee = get_library_curve("API-RP-2A:WJ:air").switch_stress
    below = np.nextafter(knee, 0.0)
    assert _wj().get_allowable_cycles(below) / (4.24e11 * below**-3.17) == (
        pytest.approx(14.44888, abs=5e-6))
    grid = np.linspace(30.0, 100.0, 70001)
    ratio = _wj().get_allowable_cycles(grid) / (4.24e11 * grid**-3.17)
    assert ratio.min() > 14.4488 and ratio.max() == pytest.approx(63.0235, abs=5e-5)


def test_api_wj_at_the_computed_knee_matches_the_library():
    """Knee (10**12.48 / 1e7)**(1/3) = 67.0914 MPa (67.1 is rounded). The two
    modules compute it with different floating-point expressions; at either
    value, and one ulp either side, they choose the same segment."""
    record = get_library_curve("API-RP-2A:WJ:air")
    knees = {(10**12.48 / 1e7) ** (1 / 3), record.switch_stress}
    s = np.array(sorted({x for k in knees for x in
                         (np.nextafter(k, 0), k, np.nextafter(k, 1e3))}))
    np.testing.assert_allclose(_wj().get_allowable_cycles(s), record.cycles(s), rtol=1e-12)
    # Literal 67.1 MPa is above the knee: 10**12.48 * 67.1**-3 = 9,996,142.52.
    assert _wj().get_allowable_cycles(67.1) == pytest.approx(9_996_142.52, abs=0.01)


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
