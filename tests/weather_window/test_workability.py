"""Usable-window workability and calm hours of the weather-window screen.

workability_pct = 100 x hours in windows at least the required duration / record hours
calm_hours_pct  = 100 x hours at or below the Hs limit / record hours

The workability target (required_workability_pct) is judged on workability_pct.
"""

from __future__ import annotations

import random

import pytest

from digitalmodel.weather_window.workflow import assess_weather_window


def test_closed_form_reference_case():
    """[0.5, 1, 2, 0.5] m at 1 h, limit 1 m, 2 h operation.

    Spells at or below 1 m: 2 h and 1 h, so 3 of 4 hours are calm (75 %).
    Only the 2 h spell is long enough, so 2 of 4 hours are workable (50 %).
    """
    result = assess_weather_window([0.5, 1, 2, 0.5], 1.0, 2.0, time_step_hours=1.0)
    assert result["calm_hours_pct"] == pytest.approx(75.0)
    assert result["workability_pct"] == pytest.approx(50.0)
    assert result["num_viable_windows"] == 1
    assert result["screening_status"] == "pass"
    assert "at least the required duration" in result["workability_basis"]


def test_workability_target_uses_usable_windows():
    """A 60 % target passes on calm hours (75 %) but fails on workability (50 %)."""
    result = assess_weather_window(
        [0.5, 1, 2, 0.5], 1.0, 2.0, time_step_hours=1.0, required_workability_pct=60.0
    )
    assert result["calm_hours_pct"] >= 60.0
    assert result["workability_pct"] < 60.0
    assert result["operation_fits_window"] is True
    assert result["screening_status"] == "fail"


def test_no_window_long_enough_gives_zero_workability():
    result = assess_weather_window([1, 1, 3, 1, 3, 1, 1], 2.0, 9.0, time_step_hours=3.0)
    assert result["calm_hours_pct"] == pytest.approx(100.0 * 5 / 7)
    assert result["workability_pct"] == 0.0
    assert result["num_viable_windows"] == 0
    assert result["operation_fits_window"] is False
    assert result["screening_status"] == "fail"


def test_every_window_long_enough_gives_equal_figures():
    result = assess_weather_window([1, 1, 3, 1, 1, 1, 3], 2.0, 6.0, time_step_hours=3.0)
    assert result["num_viable_windows"] == result["num_windows"] == 2
    assert result["workability_pct"] == pytest.approx(result["calm_hours_pct"])
    assert result["workability_pct"] == pytest.approx(100.0 * 5 / 7)


@pytest.mark.parametrize("seed", range(50))
def test_workability_never_exceeds_calm_hours(seed):
    rng = random.Random(seed)
    series = [rng.uniform(0.0, 4.0) for _ in range(rng.randint(1, 200))]
    limit = rng.uniform(0.5, 3.5)
    step = rng.choice([0.5, 1.0, 3.0])
    duration = rng.uniform(0.5, 48.0)
    result = assess_weather_window(series, limit, duration, time_step_hours=step)
    assert 0.0 <= result["workability_pct"] <= result["calm_hours_pct"] + 1e-9
    assert result["calm_hours_pct"] <= 100.0 + 1e-9
    assert (result["workability_pct"] > 0.0) == result["operation_fits_window"]


def test_fit_uses_unrounded_duration():
    """One 0.96 h spell does not fit a 1 h operation, although 0.96 rounds to 1.0."""
    result = assess_weather_window([1.0], 2.0, 1.0, time_step_hours=0.96)
    assert result["num_viable_windows"] == 0
    assert result["operation_fits_window"] is False
    assert result["longest_window_hours"] == pytest.approx(0.96)
    assert result["longest_window_hours"] < result["required_duration_hours"]
    assert result["screening_status"] == "fail"


def test_short_record_keeps_its_calm_hours():
    """A 0.04 h record that is all calm is 100 % calm, not 0 % after rounding."""
    result = assess_weather_window([1.0], 2.0, 0.04, time_step_hours=0.04)
    assert result["calm_hours_pct"] == pytest.approx(100.0)
    assert result["workability_pct"] == pytest.approx(100.0)
    assert result["screening_status"] == "pass"
