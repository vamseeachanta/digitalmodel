"""Start and length of each weather window (#5389, PRO-72), worked by hand."""

import math

import pytest

from digitalmodel.weather_window.workflow import assess_weather_window, window_spans


def _pairs(spans):
    return [(w["start_hours"], w["duration_hours"]) for w in spans]


def test_issue_hand_case():
    # 3 h steps, Hs 1, 3, 1, 1, 3, 1 m, limit 1 m: samples 0, 2-3 and 5 are at or
    # below the limit -> (0, 3), (6, 6) and (15, 3) hours, the last touching the end.
    hs = [1.0, 3.0, 1.0, 1.0, 3.0, 1.0]
    assert _pairs(window_spans(hs, 1.0, 3.0)) == [(0.0, 3.0), (6.0, 6.0), (15.0, 3.0)]
    result = assess_weather_window(hs, 1.0, required_duration_hours=6.0, time_step_hours=3.0)
    assert _pairs(result["windows"]) == [(0.0, 3.0), (6.0, 6.0), (15.0, 3.0)]
    # The counts are unchanged: one 6 h window of 18 h -> 33.3 %.
    assert result["num_viable_windows"] == 1
    assert result["workability_pct"] == pytest.approx(100.0 * 6.0 / 18.0)


def test_all_calm_is_one_window_over_the_record():
    assert _pairs(window_spans([0.5] * 4, 1.0, 3.0)) == [(0.0, 12.0)]


def test_none_calm_gives_an_empty_list():
    assert window_spans([2.0, 3.0, 2.5], 1.0, 3.0) == []
    assert assess_weather_window([2.0, 3.0], 1.0, 1.0, 3.0)["windows"] == []


def test_half_hour_steps_use_the_unrounded_step():
    # 0.5 h steps: Hs 2, 1, 1, 1, 2, 1 m, limit 1.5 m -> samples 1-3 and 5:
    # (0.5, 1.5) and (2.5, 0.5) hours.
    hs = [2.0, 1.0, 1.0, 1.0, 2.0, 1.0]
    assert _pairs(window_spans(hs, 1.5, 0.5)) == [(0.5, 1.5), (2.5, 0.5)]


def test_missing_reading_ends_a_window():
    # -99 and NaN are missing readings (#5369): each splits the calm run.
    assert _pairs(window_spans([1.0, -99.0, 1.0, math.nan, 1.0], 2.0, 3.0)) == [
        (0.0, 3.0), (6.0, 3.0), (12.0, 3.0)]


def test_sample_exactly_at_the_limit_is_calm():
    # The shared limit comparison: 1.5 m against a 1.5 m limit is inside.
    assert _pairs(window_spans([1.5, 1.6], 1.5, 3.0)) == [(0.0, 3.0)]


@pytest.mark.parametrize("bad", [math.inf, -math.inf])
def test_infinite_reading_is_refused_not_treated_as_missing(bad):
    # #6414: an infinite Hs is a faulty input, not a missing reading (-99/NaN).
    with pytest.raises(ValueError, match="infinite"):
        window_spans([1.0, bad, 1.0], 1.5, 3.0)
    with pytest.raises(ValueError, match="infinite"):
        assess_weather_window([1.0, 1.0, bad, 1.0, 1.0], 1.5, 6.0, 3.0)


@pytest.mark.parametrize("bad", [True, None, "1.0"])
def test_non_numeric_reading_is_refused(bad):
    with pytest.raises(ValueError, match="real number"):
        window_spans([1.0, bad, 1.0], 1.5, 3.0)


def test_numpy_scalars_are_accepted():
    import numpy as np

    hs = [np.int32(1), np.float32(1.0), np.int64(3), np.float64(np.nan), np.int32(1)]
    assert _pairs(window_spans(hs, 1.5, 3.0)) == [(0.0, 6.0), (12.0, 3.0)]
