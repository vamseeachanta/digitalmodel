"""Shared input and sampling limits for the two Cummins forecast paths."""

from functools import partial

import numpy as np
import pytest

from digitalmodel.motion_forecast.cummins import cummins_forecast, cummins_forecast_coupled
from digitalmodel.motion_forecast.models import GRAVITY, WaveComponent, WaveForecast


class _Load:
    def __init__(self, pitch=1):
        self.pitch = pitch

    def H(self, dof, omega, heading):
        return self.pitch if dof == "pitch" else 1


@pytest.fixture(params=["single", "coupled"])
def predict(request):
    if request.param == "single":
        return partial(cummins_forecast, dof="pitch", mass=np.int64(1), a_inf=0,
                       stiffness=0, kernel=[0], dt=np.int32(1))
    return partial(cummins_forecast_coupled, dofs=("heave", "pitch"), mass=np.eye(2),
                   a_inf=np.zeros((2, 2)), stiffness=np.zeros((2, 2)),
                   kernel=np.zeros((1, 2, 2)), dt=np.int32(1))


@pytest.mark.parametrize("dt", [2, 4])
def test_unresolved_wave(predict, dt):
    # The free unit mass has x(t) = (1 - cos(w*t))/w**2. At w = pi/2
    # this gives 8/pi**2 at 2 s and zero at 4 s, both missed by coarse steps.
    fc = WaveForecast([WaveComponent(np.pi / 2, 1, 0)], horizon=4)
    with pytest.raises(ValueError, match="Nyquist"):
        predict(fc, _Load(), dt=dt)


@pytest.mark.parametrize("bad", [np.ma.masked, np.ma.array(7., mask=True),
                                 np.ma.array(7j, mask=True), True, np.bool_(True), "7",
                                 np.timedelta64(1, "ns"), np.datetime64("2026-01-01"),
                                 None, "bad", np.array([1.]), np.nan, complex(1, np.nan)])
def test_invalid_pitch_load(predict, bad):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=1)
    with pytest.raises((TypeError, ValueError), match="force RAO for pitch"):
        predict(fc, _Load(bad))


@pytest.mark.parametrize("names", [{"pitch", "heave"}, frozenset(("pitch", "heave"))])
def test_unordered_matrix_axes(names):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=1)
    with pytest.raises(TypeError, match="ordered"):
        cummins_forecast_coupled(fc, _Load(), names, mass=np.diag([1, 2]),
                                 a_inf=np.zeros((2, 2)), stiffness=np.zeros((2, 2)),
                                 kernel=np.zeros((1, 2, 2)), dt=1)


def test_reference_must_be_a_pair(predict):
    fc = WaveForecast([WaveComponent(1, 1, 0)], horizon=1,
                      phase_reference_location=((0, np.pi * GRAVITY), (0, 0)))
    with pytest.raises(ValueError, match="phase_reference_location"):
        predict(fc, _Load())


@pytest.mark.parametrize("horizon", [4.999999996, np.nextafter(5., 0.)])
def test_short_first_step(predict, horizon):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=horizon)
    with pytest.raises(ValueError, match="shorter than one"):
        predict(fc, _Load(), dt=5)


def test_stop_at_last_full_step(predict):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=9.999999996)
    result = predict(fc, _Load(np.int64(1)), dt=np.int32(5))
    assert result.t.tolist() == [0, 5]
    # Unit moment and inertia give theta = t**2/2 radians.
    assert result.dof["pitch"][-1] == pytest.approx(np.degrees(12.5))


def test_decimal_endpoint(predict):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=0.3)
    result = predict(fc, _Load(), dt=0.1)
    assert result.t.tolist() == [0, 0.1, 0.2, 0.3]


def test_depth_cannot_be_a_time_interval(predict):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=1, water_depth=np.timedelta64(1, "ns"))
    with pytest.raises(TypeError, match="water_depth"):
        predict(fc, _Load())


def test_grid_requires_distinguishable_times(predict):
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=1, origin_time=1e20)
    with pytest.raises(ValueError, match="increasing"):
        predict(fc, _Load())


def test_inactive_wave_and_resolved_load(predict):
    # A zero-amplitude wave at Nyquist contributes nothing. A load just
    # below Nyquist is sampled at its given phase, including the RAO phase.
    omega = np.nextafter(np.pi, 0.)
    fc = WaveForecast([WaveComponent(np.pi, 0, 0), WaveComponent(omega, 1, 0)], horizon=1)
    result = predict(fc, _Load(np.complex128(1 + 1j)))
    force = result.metadata["force"]
    pitch = force["pitch"] if isinstance(force, dict) else force
    assert pitch == pytest.approx([1, np.cos(omega) - np.sin(omega)])


@pytest.mark.parametrize("missing", [np.nan, np.ma.masked])
def test_missing_stiffness_column(missing):
    stiffness = np.ma.zeros((2, 2))
    stiffness[:, 1] = missing
    fc = WaveForecast([WaveComponent(0, 1, 0)], horizon=1)
    with pytest.raises(ValueError, match="stiffness"):
        cummins_forecast_coupled(fc, _Load(), ("heave", "pitch"), mass=np.eye(2),
                                 a_inf=np.zeros((2, 2)), stiffness=stiffness,
                                 kernel=np.zeros((1, 2, 2)), dt=1)
