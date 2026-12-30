"""Tests for ROV LARS sea-state operability (API 17H / IMCA R 004)."""

import numpy as np
import pytest

from digitalmodel.subsea.rov.seastate_limits import (
    scatter_operability,
    seastate_operability,
)


# --------------------------------------------------------------------------- #
# Worked example (hand-verified)
#
#   Hs = 2.0 m, Hs_limit = 3.0 m, alpha = 1.0
#   Hs_oplim    = 1.0 * 3.0 = 3.0 m
#   utilisation = 2.0 / 3.0  = 0.6667
#   margin      = 3.0 - 2.0  = 1.0 m
#   2.0 <= 3.0  -> operable
# --------------------------------------------------------------------------- #
def test_within_limit_is_operable():
    res = seastate_operability(hs=2.0, hs_limit=3.0)
    assert res.hs_oplim == pytest.approx(3.0)
    assert res.utilisation == pytest.approx(2.0 / 3.0)
    assert res.margin == pytest.approx(1.0)
    assert res.operable is True


def test_over_limit_is_not_operable():
    # Hs = 3.5 m above the 3.0 m limit -> abort.
    res = seastate_operability(hs=3.5, hs_limit=3.0)
    assert res.utilisation == pytest.approx(3.5 / 3.0)
    assert res.margin == pytest.approx(-0.5)
    assert res.operable is False


def test_boundary_exactly_at_limit_is_operable():
    # Hs == Hs_oplim is acceptable (<=).
    res = seastate_operability(hs=3.0, hs_limit=3.0)
    assert res.utilisation == pytest.approx(1.0)
    assert res.margin == pytest.approx(0.0, abs=1e-12)
    assert res.operable is True


def test_alpha_factor_derates_limit():
    # alpha = 0.8 derates a 3.0 m limit to 2.4 m; Hs = 2.5 m is then NOT operable.
    res = seastate_operability(hs=2.5, hs_limit=3.0, alpha=0.8)
    assert res.hs_oplim == pytest.approx(2.4)
    assert res.operable is False
    # Same Hs would be operable without the allowance.
    assert seastate_operability(hs=2.5, hs_limit=3.0).operable is True


@pytest.mark.parametrize(
    "kwargs",
    [
        {"hs": -0.1, "hs_limit": 3.0},     # negative Hs
        {"hs": 2.0, "hs_limit": 0.0},      # non-positive limit
        {"hs": 2.0, "hs_limit": 3.0, "alpha": 0.0},   # alpha out of (0,1]
        {"hs": 2.0, "hs_limit": 3.0, "alpha": 1.5},   # alpha out of (0,1]
    ],
)
def test_invalid_inputs_raise(kwargs):
    with pytest.raises(ValueError):
        seastate_operability(**kwargs)


# --------------------------------------------------------------------------- #
# Scatter-diagram operability (hand-verified)
#
#   Hs_limit = 3.0 m, alpha = 1.0 -> Hs_oplim = 3.0 m
#   cells: (1.0, 0.5), (2.5, 0.3), (4.0, 0.2)
#   operable cells (Hs <= 3.0): 1.0 and 2.5  -> weight 0.5 + 0.3 = 0.8
#   total weight = 1.0 ; pct = 100 * 0.8 / 1.0 = 80.0 %
# --------------------------------------------------------------------------- #
def test_scatter_operability_percentage():
    scatter = [
        {"hs": 1.0, "probability": 0.5},
        {"hs": 2.5, "probability": 0.3},
        {"hs": 4.0, "probability": 0.2},
    ]
    res = scatter_operability(scatter, hs_limit=3.0)
    assert res.operability_pct == pytest.approx(80.0)
    assert res.hs_oplim == pytest.approx(3.0)
    assert res.n_operable == 2
    assert res.n_total == 3


def test_scatter_operability_unnormalised_weights():
    # Weights need not sum to 1: 5 + 3 operable out of 5 + 3 + 2 = 10 -> 80 %.
    scatter = [
        {"hs": 1.0, "probability": 5.0},
        {"hs": 2.5, "probability": 3.0},
        {"hs": 4.0, "probability": 2.0},
    ]
    res = scatter_operability(scatter, hs_limit=3.0)
    assert res.operability_pct == pytest.approx(80.0)


def test_scatter_operability_alpha_excludes_more_cells():
    # alpha = 0.8 -> Hs_oplim = 2.4 m; now only the 1.0 m cell is operable -> 50 %.
    scatter = [
        {"hs": 1.0, "probability": 0.5},
        {"hs": 2.5, "probability": 0.3},
        {"hs": 4.0, "probability": 0.2},
    ]
    res = scatter_operability(scatter, hs_limit=3.0, alpha=0.8)
    assert res.hs_oplim == pytest.approx(2.4)
    assert res.n_operable == 1
    assert res.operability_pct == pytest.approx(50.0)


@pytest.mark.parametrize(
    "scatter,kwargs",
    [
        ([], {"hs_limit": 3.0}),                                      # empty
        ([{"hs": 1.0, "probability": -0.1}], {"hs_limit": 3.0}),      # neg prob
        ([{"hs": -1.0, "probability": 0.5}], {"hs_limit": 3.0}),      # neg hs
        ([{"hs": 1.0, "probability": 0.0}], {"hs_limit": 3.0}),       # zero total
        ([{"hs": 1.0, "probability": 0.5}], {"hs_limit": 0.0}),       # bad limit
    ],
)
def test_scatter_invalid_inputs_raise(scatter, kwargs):
    with pytest.raises(ValueError):
        scatter_operability(scatter, **kwargs)


# --------------------------------------------------------------------------- #
# RAO-based response path (#1358 Task 6) — reuses the motion_forecast engine
# --------------------------------------------------------------------------- #
from digitalmodel.subsea.rov.seastate_limits import rao_based_operability  # noqa: E402


def _forecast_and_rao():
    from digitalmodel.motion_forecast import AnalyticRAO, synthesize_forecast

    fc = synthesize_forecast(2.5, 9.0, n_components=48, horizon=90.0, seed=3)
    rao = AnalyticRAO({"heave": lambda w, b: 0.9 + 0j})  # near wave-following heave
    return fc, rao


def test_rao_operability_operable_and_not():
    fc, rao = _forecast_and_rao()
    # measure the significant velocity, then bracket it with two limits
    res = rao_based_operability(fc, rao, velocity_limit=100.0)  # huge -> operable
    v = res.v_significant
    assert v > 0.0 and res.operable
    tight = rao_based_operability(fc, rao, velocity_limit=v * 0.5)
    assert not tight.operable and tight.utilisation > 1.0


def test_rao_operability_lever_arm_increases_velocity():
    from digitalmodel.motion_forecast import AnalyticRAO, synthesize_forecast

    fc = synthesize_forecast(2.5, 9.0, n_components=48, horizon=90.0, seed=3)
    rao = AnalyticRAO({
        "heave": lambda w, b: 0.5 + 0j,
        "pitch": lambda w, b: (w * w / 9.80665) * 40.0 + 0j,  # deg/m
    })
    at_cog = rao_based_operability(fc, rao, deployment_offset=(0.0, 0.0, 0.0),
                                   velocity_limit=100.0).v_significant
    far = rao_based_operability(fc, rao, deployment_offset=(60.0, 0.0, 0.0),
                                velocity_limit=100.0).v_significant
    assert far > at_cog  # lever arm adds pitch-induced vertical velocity


@pytest.mark.parametrize("kwargs", [
    {"velocity_limit": 0.0},
    {"velocity_limit": -0.4},
    {"velocity_limit": float("inf")},
    {"velocity_limit": 0.4, "alpha": 1.5},
    {"velocity_limit": 0.4, "alpha": 0.0},
])
def test_rao_operability_invalid_inputs_raise(kwargs):
    fc, rao = _forecast_and_rao()
    with pytest.raises(ValueError):
        rao_based_operability(fc, rao, **kwargs)


def test_harmonic_velocity_at_launch_limit():
    import math
    from digitalmodel.motion_forecast import AnalyticRAO, WaveComponent, WaveForecast

    forecast = WaveForecast([WaveComponent(math.pi / 2, 0.5, 0)], 60)
    rao = AnalyticRAO({"heave": lambda w, b: 0.5})
    result = rao_based_operability(forecast, rao, velocity_limit=0.55)
    # 15 full cycles. Twice the RMS of -A omega sin(omega t).
    assert result.v_significant == pytest.approx(math.sqrt(2) * 0.25 * math.pi / 2)
    assert not result.operable


def _nyquist_case():
    import math
    from digitalmodel.motion_forecast import AnalyticRAO, WaveComponent, WaveForecast

    forecast = WaveForecast([WaveComponent(math.pi / 2, 0.5, 0)], 60)
    return forecast, AnalyticRAO({"heave": lambda w, b: 0.5})


@pytest.mark.parametrize("dt", [2.0, 1.5, 1.01, 3.0, 7.0])
def test_unresolved_component_frequency_is_refused(dt):
    # omega = pi/2 rad/s (T = 4 s). At dt = 2 s every sample lands on a zero
    # crossing of the velocity; any step above T/4 = 1 s is refused.
    forecast, rao = _nyquist_case()
    with pytest.raises(ValueError, match="does not resolve"):
        rao_based_operability(forecast, rao, velocity_limit=0.15, dt=dt)


@pytest.mark.parametrize("dt", [1.0, 0.5, 0.2])
def test_resolved_step_recovers_analytical_velocity(dt):
    import math

    forecast, rao = _nyquist_case()
    result = rao_based_operability(forecast, rao, velocity_limit=0.15, dt=dt)
    # 2 * sigma = sqrt(2) * a * |H| * omega = sqrt(2) * 0.5 * 0.5 * pi/2 = 0.555360 m/s.
    assert result.v_significant == pytest.approx(0.555360, abs=5e-7)
    assert not result.operable


@pytest.mark.parametrize("kwargs", [
    {"dt": float("nan")}, {"dt": 0.0}, {"dt": -0.2}, {"dt": True}, {"dt": None},
    {"dt": "0.2"}, {"dt": 0.2 + 0j}, {"dt": np.timedelta64(1, "s")},
    {"alpha": True}, {"alpha": np.bool_(True)}, {"alpha": float("nan")}, {"alpha": None},
    {"velocity_limit": True}, {"velocity_limit": float("nan")}, {"velocity_limit": None},
    {"velocity_limit": np.datetime64("2026-01-01")},
    {"deployment_offset": (0.0, float("nan"), 0.0)}, {"deployment_offset": (True, 0.0, 0.0)},
    {"deployment_offset": (0.0, 0.0)}, {"deployment_offset": "abc"},
])
def test_rao_operability_refuses_out_of_domain_inputs(kwargs):
    forecast, rao = _nyquist_case()
    args = {"velocity_limit": 0.6, "dt": 0.2, **kwargs}
    with pytest.raises((TypeError, ValueError)):
        rao_based_operability(forecast, rao, **args)


def test_numpy_integer_inputs_are_accepted():
    forecast, rao = _nyquist_case()
    result = rao_based_operability(forecast, rao, velocity_limit=np.int32(1), alpha=np.int64(1),
                                   dt=np.float32(0.5), deployment_offset=(np.int32(0), 0, 0))
    assert result.v_significant == pytest.approx(0.555360, abs=5e-7)
    assert result.operable


def test_deep_water_forecasts_give_the_same_launch_decision():
    from digitalmodel.motion_forecast import AnalyticRAO, synthesize_forecast

    rao = AnalyticRAO({"heave": lambda w, b: 0.5})
    forecasts = [synthesize_forecast(hs=2, tp=8, horizon=60, water_depth=depth)
                 for depth in (None, np.inf, np.float32(np.inf))]
    results = [rao_based_operability(fc, rao, velocity_limit=0.6) for fc in forecasts]
    assert results[0] == results[1] == results[2]
    # Twice the standard deviation of the summed heave rate over the full minute.
    assert results[0].v_significant == pytest.approx(0.459572736, abs=1e-9)
    assert results[0].operable


def test_launch_depth_preserves_finite_depth_and_rejects_invalid_values():
    forecast, rao = _nyquist_case()
    # Propagation from a remote reference changes partial-cycle variance.
    forecast.horizon = 21
    forecast.phase_reference_location = (10, 0)
    deep = rao_based_operability(forecast, rao, velocity_limit=1)
    forecast.water_depth = np.int32(1)
    shallow = rao_based_operability(forecast, rao, velocity_limit=1)
    assert shallow.v_significant != pytest.approx(deep.v_significant)

    for depth in (0, -1, -np.inf, np.nan, True, np.bool_(True), np.ma.masked,
                  np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
                  complex(np.inf), "inf", "bad", np.array([np.inf])):
        forecast.water_depth = depth
        with pytest.raises((TypeError, ValueError), match="water_depth"):
            rao_based_operability(forecast, rao, velocity_limit=1)


def test_mechanical_limits_require_qualified_evidence():
    import sys

    assert "qualified" in rao_based_operability.__doc__
    assert "R 015" not in rao_based_operability.__doc__
    assert "R 015" not in sys.modules[rao_based_operability.__module__].__doc__


@pytest.mark.parametrize("dt", [0.5, 0.01])
def test_partial_period_launch_uses_whole_window(dt):
    import math
    from digitalmodel.motion_forecast import AnalyticRAO, WaveComponent, WaveForecast

    forecast = WaveForecast([WaveComponent(math.pi / 6, 1.5, 0)], np.int32(21))
    rao = AnalyticRAO({"heave": lambda w, b: 0.5})
    result = rao_based_operability(forecast, rao, velocity_limit=0.545, dt=dt)
    # v = -(pi/8) sin(pi t/6). Over 7 pi/2 radians the means of sin
    # and sin squared are 2/(7 pi) and 1/2 respectively.
    expected = math.pi / 4 * math.sqrt(0.5 - (2 / (7 * math.pi)) ** 2)
    assert result.v_significant == pytest.approx(expected, abs=1e-12)
    assert not result.operable


def test_phased_launch_includes_cross_terms():
    from digitalmodel.motion_forecast import AnalyticRAO, WaveComponent, WaveForecast

    components = [WaveComponent(0.4 + 0.11*j, 0.1 + 0.02*j, 5.89*j) for j in range(8)]
    forecast = WaveForecast(components, 60)
    rao = AnalyticRAO({"heave": lambda w, b: 1})
    result = rao_based_operability(forecast, rao, velocity_limit=0.725)
    # Independent composite midpoint integration of the assumed velocity.
    t = (np.arange(300_000) + 0.5) * 0.0002
    v = sum(-c.omega * c.amplitude * np.sin(c.omega*t + c.phase) for c in components)
    assert result.v_significant == pytest.approx(2 * np.std(v), abs=1e-9)
    assert not result.operable


@pytest.mark.parametrize("bad", [True, np.bool_(False), np.ma.masked, np.nan, None,
                                 np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"])
def test_launch_validates_wave_fields_before_reconstruction(bad):
    from digitalmodel.motion_forecast import WaveComponent, WaveForecast

    _, rao = _nyquist_case()
    for field in ("omega", "amplitude", "heading", "phase"):
        data = dict(omega=1, amplitude=1, heading=0, phase=0)
        data[field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            rao_based_operability(WaveForecast([WaveComponent(**data)], 20), rao, velocity_limit=1)


def test_launch_rejects_invalid_providers():
    forecast, rao = _nyquist_case()
    for bad in (None, True, "bad", np.timedelta64(1, "s")):
        with pytest.raises((TypeError, ValueError), match="forecast"):
            rao_based_operability(bad, rao, velocity_limit=1)
        with pytest.raises((TypeError, ValueError), match="rao"):
            rao_based_operability(forecast, bad, velocity_limit=1)
