"""Report finding F25 (#7107): a DOF named twice is refused.

``reconstruct_motion`` and ``reconstruct_motion_irf`` summed each listed DOF
into one output key, so ``dofs=("heave", "heave")`` returned twice the heave:
0.5 m for a 0.5 m wave on a 0.5 m/m RAO, against 0.25 m by hand.
"""

import math

import pytest

from digitalmodel.motion_forecast import WaveComponent, WaveForecast, reconstruct_motion
from digitalmodel.motion_forecast.irf import reconstruct_motion_irf
from digitalmodel.motion_forecast.rao_adapter import AnalyticRAO

RAO = AnalyticRAO({"heave": lambda omega, heading: 0.5})
FORECAST = WaveForecast([WaveComponent(2 * math.pi / 10, 0.5, 0.0, 0.0)], horizon=200.0,
                        phase_reference_location=(0.0, 0.0))


@pytest.mark.parametrize("dofs", [("heave", "heave"), ["heave", "pitch", "heave"]])
def test_reconstruct_motion_refuses_repeated_dof(dofs):
    with pytest.raises(ValueError, match="distinct"):
        reconstruct_motion(FORECAST, RAO, dt=0.2, dofs=dofs)


@pytest.mark.parametrize("dofs", [("heave", "heave"), ["heave", "pitch", "heave"]])
def test_reconstruct_motion_irf_refuses_repeated_dof(dofs):
    with pytest.raises(ValueError, match="distinct"):
        reconstruct_motion_irf(FORECAST, RAO, dt=0.2, tau_max=60.0, dofs=dofs)


def test_single_dof_keeps_hand_amplitude():
    # a |H| = 0.5 x 0.5 = 0.25 m; 60 s is six 10 s periods, so x(60 s) = 0.25 m.
    fd = reconstruct_motion(FORECAST, RAO, dt=0.2, dofs=("heave",))
    assert max(abs(fd.dof["heave"])) == pytest.approx(0.25, rel=1e-12)
    td = reconstruct_motion_irf(FORECAST, RAO, dt=0.2, tau_max=60.0, dofs=("heave",))
    assert td.dof["heave"][0] == pytest.approx(0.25, rel=2e-3)
