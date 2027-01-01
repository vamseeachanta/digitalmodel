"""Numeric inputs of the weather-window screen refuse booleans and non-reals (#6413)."""

import math

import numpy as np
import pytest

from digitalmodel.weather_window.workflow import (
    assess_weather_window,
    calm_hours_pct,
    router,
    window_lengths_hours,
    window_spans,
    window_workability,
)

HS = [1.0, 1.0, 2.5, 1.0, 1.5, 1.0, 1.0, 3.0]
ARGS = {"hs_limit": 1.0, "required_duration_hours": 6.0, "time_step_hours": 3.0}


@pytest.mark.parametrize("field", sorted(ARGS))
@pytest.mark.parametrize("bad", [True, False, np.bool_(True)])
def test_boolean_is_refused(field, bad):
    with pytest.raises(TypeError, match=field):
        assess_weather_window(HS, **{**ARGS, field: bad})


@pytest.mark.parametrize("field", sorted(ARGS))
@pytest.mark.parametrize("bad", [None, "1.0", [1.0]])
def test_non_real_is_refused(field, bad):
    with pytest.raises(TypeError, match=field):
        assess_weather_window(HS, **{**ARGS, field: bad})


@pytest.mark.parametrize("field", sorted(ARGS))
@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -1.0])
def test_non_finite_or_non_positive_is_refused(field, bad):
    with pytest.raises(ValueError, match=f"{field} must be finite"):
        assess_weather_window(HS, **{**ARGS, field: bad})


def test_helpers_refuse_booleans():
    with pytest.raises(TypeError, match="hs_limit"):
        window_spans(HS, True, 3.0)
    with pytest.raises(TypeError, match="required_duration_hours"):
        window_workability([6.0], True, 24.0)
    with pytest.raises(TypeError, match="record_hours"):
        calm_hours_pct([6.0], True)


def test_numpy_scalars_match_floats():
    # Hand case: limit 1 m, 3 h steps -> windows 6 h (samples 0-1) and 6 h
    # (samples 5-6), plus 3 h (sample 3); 12 of 24 record hours usable -> 50 %.
    expected = assess_weather_window(HS, 1.0, 6.0, 3.0)
    assert expected["workability_pct"] == pytest.approx(50.0)
    got = assess_weather_window(HS, np.int32(1), np.float32(6.0), np.int64(3))
    assert got["workability_pct"] == pytest.approx(expected["workability_pct"])
    assert got["calm_hours_pct"] == pytest.approx(expected["calm_hours_pct"])


@pytest.mark.parametrize("bad", [True, False, np.bool_(True), "50", [50.0]])
def test_workability_target_refuses_booleans_and_non_reals(bad):
    # True was read as a 1 % target and passed the screen (#7123, F1).
    with pytest.raises(TypeError, match="required_workability_pct"):
        assess_weather_window(HS, **ARGS, required_workability_pct=bad)


@pytest.mark.parametrize("value", [0, 50, np.float64(50.0), 100.0])
def test_workability_target_accepts_real_percentages(value):
    result = assess_weather_window(HS, **ARGS, required_workability_pct=value)
    assert result["required_workability_pct"] == value


def test_step_does_not_wrap():
    result = assess_weather_window([1]*10 + [3]*86, 1.5, 12, np.int8(3), 90)
    assert type(result["time_step_hours"]) is float
    assert result["record_hours"] == 288
    assert result["workability_pct"] == pytest.approx(100 * 30 / 288)
    assert result["screening_status"] == "fail"
    assert window_lengths_hours([1]*96, 1.5, np.int8(3)) == [288]


@pytest.mark.parametrize("field", ["hs_timeseries_m", "time_step_hours", "hs_limit_m",
                                   "required_duration_hours", "required_workability_pct"])
def test_router_preserves_validation(tmp_path, field):
    operation = dict(hs_limit_m=1.5, required_duration_hours=3)
    metocean = dict(hs_timeseries_m=[1, 1, 1], time_step_hours=1)
    if field in metocean:
        metocean[field] = [1, False, 1] if field == "hs_timeseries_m" else True
    else:
        operation[field] = True
    with pytest.raises((ValueError, TypeError), match="Hs|hours|limit|pct"):
        router({"_config_dir_path": tmp_path, "weather_window": {
            "operation": operation, "metocean": metocean}})


@pytest.mark.parametrize("windows", [[True, True], [3, 3]])
@pytest.mark.parametrize("helper", [calm_hours_pct, window_workability])
def test_valid_window_totals(windows, helper):
    with pytest.raises(ValueError, match="windows"):
        if helper is window_workability:
            helper(windows, 1, 4)
        else:
            helper(windows, 4)
