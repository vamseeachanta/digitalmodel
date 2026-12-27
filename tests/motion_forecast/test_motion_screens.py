"""Synthetic motion and sampling checks for operating decisions."""
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.motion_forecast import (
    AnalyticRAO, GridRAO, WaveComponent, WaveForecast, reconstruct_motion,
)
from digitalmodel.motion_forecast.conventions import RAOSource
from digitalmodel.motion_forecast.criteria import load_criteria
from digitalmodel.motion_forecast.cummins import cummins_forecast
from digitalmodel.motion_forecast.decision import rolling_decision
from digitalmodel.motion_forecast.irf import reconstruct_motion_irf
from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
from digitalmodel.motion_forecast.reconcile import measured_status


def measured(**fields):
    t = np.arange(3.)
    return MeasuredMotion(t, {name: fields.get(name, t * 0) for name in DOF_NAMES})


def test_velocity_units():
    with pytest.raises(ValueError, match="unit"):
        replace(load_criteria()["crane_lift"], caution=35, limit=50, unit="cm/s")


def test_helideck_offset():
    data = measured(pitch=np.arange(3.))
    status = measured_status(data, load_criteria()["helideck_landing"], offset=(35, 0, 0))
    assert status.current_value == pytest.approx(35 * np.pi / 180)
    assert status.display == "NO-GO"


def test_sensor_dropout():
    data = measured(heave=np.ma.array([0., 0., 0.], mask=[False, False, True]))
    assert measured_status(data, load_criteria()["helideck_landing"]).display == "NO-GO"


def irf(dofs):
    waves = WaveForecast([WaveComponent(np.pi / 4, 1, -np.pi / 2)], horizon=40)
    return reconstruct_motion_irf(waves, AnalyticRAO({"heave": lambda w, h: 1}),
                                  dt=.2, tau_max=10, omega_max=5*np.pi, n_omega=501, dofs=dofs)


def test_future_irf_origin():
    motion = irf(("heave",))
    assert motion.t[0] == 10
    with pytest.raises(ValueError, match="origin"):
        rolling_decision(motion, load_criteria()["helideck_landing"])


def test_declared_phase_lag(tmp_path):
    # Orcina vessel type conventions, crest reference: 0.8*cos(90°-30°).
    source = Path(__file__).parent / "fixtures/orcaflex_rao_min.yml"
    path = tmp_path / "lag.yml"
    path.write_text(source.read_text().replace("RAOPhaseConvention: leads", "RAOPhaseConvention: lags"))
    grid = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    waves = WaveForecast([WaveComponent(2*np.pi/10, 1, 0)], horizon=10)
    assert reconstruct_motion(waves, grid, dt=.5).dof["heave"][5] == pytest.approx(.4)


def test_aliasing_at_nyquist():
    # With dt=2, every sample of sin(pi*t/2) vanishes.
    waves = WaveForecast([WaveComponent(np.pi/2, 1, -np.pi/2)], horizon=10)
    with pytest.raises(ValueError, match="Nyquist"):
        cummins_forecast(waves, AnalyticRAO({"heave": lambda w, h: 1e6}), "heave",
                         mass=1e6, a_inf=0, stiffness=1e6*(np.pi/4)**2, kernel=np.zeros(6), dt=2)


def test_unordered_forecast():
    t = np.array([0., 2., 1.])
    motion = MotionForecast(t, dict(roll=2*np.sin(np.pi*t/4), pitch=t*0), origin_time=0, horizon=2)
    criterion = replace(load_criteria()["helideck_landing"], governing="helideck_inclination",
                        limit=1, unit="deg")
    with pytest.raises(ValueError, match="increasing"):
        rolling_decision(motion, criterion)


def test_duplicate_irf_dof():
    with pytest.raises(ValueError, match="distinct"):
        irf(("heave", "heave"))
