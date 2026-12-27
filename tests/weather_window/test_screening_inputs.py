"""Regression cases for time accounting and measured inputs."""
import numpy as np
import pandas as pd
import pytest

from digitalmodel.weather_window import workflow
from digitalmodel.weather_window.om_workability import AccessLimits, workable_hours
from digitalmodel.weather_window.persistence import weibull_from_binned_histogram


def test_step_does_not_wrap():
    result = workflow.assess_weather_window([1]*10 + [3]*86, 1.5, 12, np.int8(3), 90)
    assert type(result["time_step_hours"]) is float
    assert result["record_hours"] == 288
    assert result["workability_pct"] == pytest.approx(100 * 30 / 288)
    assert result["screening_status"] == "fail"
    assert workflow.window_lengths_hours([1]*96, 1.5, np.int8(3)) == [288]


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
        workflow.router({"_config_dir_path": tmp_path, "weather_window": {
            "operation": operation, "metocean": metocean}})


@pytest.mark.parametrize("values", [[True, False], [1., False]])
def test_access_requires_measurements(values):
    with pytest.raises(ValueError, match="hs_m"):
        workable_hours(pd.DataFrame({"hs_m": values}), AccessLimits("test", 1.5, 2400))


@pytest.mark.parametrize("windows", [[True, True], [3, 3]])
@pytest.mark.parametrize("helper", [workflow.calm_hours_pct, workflow.window_workability])
def test_valid_window_totals(windows, helper):
    with pytest.raises(ValueError, match="windows"):
        if helper is workflow.window_workability:
            helper(windows, 1, 4)
        else:
            helper(windows, 4)


@pytest.mark.parametrize("edges, presence", [([0, 1, 2], 75), ([0, 1, 2], -.1), ([-1, 0, 1, 2], 1)])
def test_histogram_domain(edges, presence):
    with pytest.raises(ValueError, match="presence|bin_edges"):
        weibull_from_binned_histogram(edges, [1, 1, 2][:len(edges)-1], presence=presence)
    assert weibull_from_binned_histogram([0, 1, 2], [1, 1], presence=.75)[2] == pytest.approx(.75)
