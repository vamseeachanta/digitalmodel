"""Numeric inputs of the weather-window screen refuse booleans and non-reals (#6413)."""

import math

import numpy as np
import pytest

from digitalmodel.weather_window.workflow import (
    assess_weather_window,
    calm_hours_pct,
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
