"""PassingShipSweepConfig fields that the sweep did not read are now honoured or refused (#6744)."""

import math
from datetime import datetime, timedelta
from types import SimpleNamespace

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    MIN_STAGGER_N_POINTS,
    PassingShipSweepConfig,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.passing_ship_sweep import (
    run_passing_ship_sweep,
)
from digitalmodel.hydrodynamics.passing_ship import VesselConfig
from digitalmodel.hydrodynamics.passing_ship.calculator import PassingShipCalculator
from digitalmodel.hydrodynamics.passing_ship.configuration import EnvironmentalConfig
from digitalmodel.hydrodynamics.passing_ship.force_time_history import (
    generate_time_history,
)

HULL = {"length": 200.0, "beam": 30.0, "draft": 12.0, "block_coefficient": 0.8}
AXES = {"separations_m": [60.0], "speeds_ms": [3.0], "water_depths_m": [math.inf]}


def _profile():
    return SimpleNamespace(
        name="box", length_bp=200.0, beam=30.0, draft=12.0, block_coefficient=0.8
    )


def _calc():
    return PassingShipCalculator(
        moored_vessel=VesselConfig(**HULL),
        passing_vessel=VesselConfig(**HULL),
        environment=EnvironmentalConfig(water_depth=None),
    )


def _sample_count(config, monkeypatch):
    import digitalmodel.hydrodynamics.passing_ship.force_time_history as fth

    counts = []
    real = fth.generate_time_history

    def spy(*args, **kwargs):
        history = real(*args, **kwargs)
        counts.append(len(history.stagger))
        return history

    monkeypatch.setattr(fth, "generate_time_history", spy)
    (entry,) = run_passing_ship_sweep(
        [("box", _profile())], VesselConfig(**HULL), config
    )
    assert entry.peak_sway_N > 0
    return counts[0]


@pytest.mark.parametrize("n", [100, 100.0, np.int32(137), np.int64(401)])
def test_stagger_n_points_sets_sample_count(n, monkeypatch):
    config = PassingShipSweepConfig(**AXES, stagger_n_points=n)
    assert _sample_count(config, monkeypatch) == int(n)


def test_default_keeps_one_second_step(monkeypatch):
    # -400 m to +400 m at 3 m/s and dt = 1 s: ceil(800 / 3) = 267 samples.
    assert PassingShipSweepConfig(**AXES).stagger_n_points is None
    assert _sample_count(PassingShipSweepConfig(**AXES), monkeypatch) == 267


@pytest.mark.parametrize(
    "bad",
    [99, 99.99999999999999, 11, 10, 50, 0, -5, 100.5, math.nan, math.inf, True, np.bool_(True), "50", "abc",
     complex(50, 0), timedelta(seconds=50), datetime(2026, 1, 1), np.ma.masked],
)
def test_stagger_n_points_refuses_bad_values(bad):
    with pytest.raises(ValidationError):
        PassingShipSweepConfig(**AXES, stagger_n_points=bad)


def _peaks(n_points):
    history = generate_time_history(_calc(), 3.0, 60.0, n_points=n_points)
    return np.array([history.peak_surge, history.peak_sway, history.peak_yaw])


def test_smallest_accepted_count_keeps_peaks_within_tolerance():
    # Round 3: 11 samples put no sample near abeam and read peak sway 27 %
    # low. At the floor of 100 (step 800 m / 100 = 8 m = LOA/25) every peak
    # stays within 0.4 % of a 4000-sample reference (step 0.2 m).
    assert MIN_STAGGER_N_POINTS == 100
    with pytest.raises(ValidationError, match="at least 100"):
        PassingShipSweepConfig(**AXES, stagger_n_points=11)
    reference = _peaks(4000)
    for n in (100, 101):
        assert PassingShipSweepConfig(**AXES, stagger_n_points=n).stagger_n_points == n
        error = _peaks(n) / reference - 1.0
        assert np.all(error <= 1e-9) and np.all(error > -0.004), (n, error)
    assert (_peaks(11) / reference - 1.0)[1] < -0.27


def test_parallel_true_is_refused():
    assert PassingShipSweepConfig(**AXES).parallel is False
    assert PassingShipSweepConfig(**AXES, parallel=False).parallel is False
    with pytest.raises(ValidationError, match="not implemented"):
        PassingShipSweepConfig(**AXES, parallel=True)


@pytest.mark.parametrize(
    "bad", [np.bool_(True), 1, 0, None, "false", math.nan, np.ma.masked]
)
def test_parallel_refuses_non_boolean(bad):
    with pytest.raises(ValidationError):
        PassingShipSweepConfig(**AXES, parallel=bad)


def test_generate_time_history_n_points_is_exact():
    history = generate_time_history(_calc(), 3.0, 60.0, n_points=np.int32(40))
    assert len(history.stagger) == 40
    assert history.stagger[0] == -400.0
    assert np.allclose(np.diff(history.stagger), 20.0)  # 800 m / 40
    assert np.allclose(np.diff(history.time), 20.0 / 3.0)


@pytest.mark.parametrize(
    "bad", [1, 0, 2.5, math.nan, math.inf, True, np.bool_(True), "40", 4 + 0j]
)
def test_generate_time_history_refuses_bad_n_points(bad):
    with pytest.raises((TypeError, ValueError), match="n_points must"):
        generate_time_history(_calc(), 3.0, 60.0, n_points=bad)


def test_generate_time_history_refuses_dt_with_n_points():
    with pytest.raises(ValueError, match="not both"):
        generate_time_history(_calc(), 3.0, 60.0, dt=1.0, n_points=40)


@pytest.mark.parametrize("name", ["speed_ms", "separation_m"])
def test_generate_time_history_none_axis_names_argument(name):
    kwargs = {"speed_ms": 3.0, "separation_m": 60.0, name: None}
    with pytest.raises(TypeError, match=f"{name} must be a real number"):
        generate_time_history(_calc(), **kwargs)
