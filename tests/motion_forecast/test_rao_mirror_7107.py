"""Port-starboard mirror of a half-symmetric RAO grid, GridRAO F7 (#7107).

A hull symmetric about its xz plane (centreline origin) is unchanged by the
reflection y -> -y, which sends a wave heading beta to -beta. Under it surge
(x), heave (z) and pitch (rotation about y) keep their sign, while sway (y),
roll (rotation about x) and yaw (rotation about z) change sign (derived here):
    H_dof(omega, -beta) = +H_dof(omega, beta)  for surge, heave, pitch
    H_dof(omega, -beta) = -H_dof(omega, beta)  for sway, roll, yaw
The rule does not depend on the sense in which beta is measured. A 0-180 deg
grid then covers 180-360 deg through the existing 360 deg shift.
"""
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.motion_forecast import GridRAO
from digitalmodel.motion_forecast.conventions import RAOSource
from digitalmodel.motion_forecast.models import DOF_NAMES

FREQS = np.array([0.5, 1.0])
HEADINGS = np.array([0.0, 45.0, 90.0, 135.0, 180.0])
SIGN = {"surge": 1, "sway": -1, "heave": 1, "roll": -1, "pitch": 1, "yaw": -1}


class _Rao:
    """Minimal DisplacementRAO stand-in: distinct amplitude and phase per node."""

    def __init__(self, headings=HEADINGS):
        self.frequencies = FREQS
        self.headings = np.asarray(headings, dtype=float)
        # OrcaFlex sources declare their phase conventions (#8938).
        self.metadata = SimpleNamespace(additional_info={
            "RAOPhaseConvention": "leads", "RAOPhaseUnitsConvention": "degrees",
            "RAOPhaseRelativeToConvention": "crest", "HeavePositive": "up",
            "RollPositiveStarboard": "down", "PitchPositiveBow": "down"})

    def get_dof_data(self, dof):
        k = DOF_NAMES.index(dof) + 1
        f, h = np.meshgrid(FREQS, self.headings, indexing="ij")
        return SimpleNamespace(amplitude=0.1 * k + f + h / 360.0,
                               phase=10.0 * k + 20.0 * f + h / 4.0)


def _grid(**kw):
    return GridRAO(_Rao(), RAOSource.ORCAFLEX, **kw)


def test_half_grid_without_mirror_still_refuses_port_headings():
    with pytest.raises(ValueError, match="outside the RAO grid"):
        _grid().H("heave", 0.5, 270.0)


@pytest.mark.parametrize("dof", DOF_NAMES)
@pytest.mark.parametrize("beta", [45.0, 90.0, 135.0, 60.0])
def test_mirror_gives_sign_rule_at_minus_beta(dof, beta):
    g = _grid(mirror_xz=True)
    star = g.H(dof, 0.75, beta)
    for port in (-beta, 360.0 - beta):
        assert g.H(dof, 0.75, port) == pytest.approx(SIGN[dof] * star, rel=1e-12)


def test_mirror_node_value_by_hand():
    # yaw is DOF 6: at 1.0 rad/s, 90 deg: amplitude 0.6 + 1.0 + 0.25 = 1.85,
    # phase 60 + 20 + 22.5 = 102.5 deg; at 270 deg the mirror negates it.
    h = _grid(mirror_xz=True).H("yaw", 1.0, 270.0)
    assert abs(h) == pytest.approx(1.85, rel=1e-12)
    assert np.degrees(np.angle(h)) == pytest.approx(102.5 - 180.0, abs=1e-9)


def test_mirror_keeps_starboard_values():
    plain, mirrored = _grid(), _grid(mirror_xz=True)
    for dof in DOF_NAMES:
        for beta in (0.0, 30.0, 180.0):
            assert mirrored.H(dof, 0.6, beta) == plain.H(dof, 0.6, beta)


@pytest.mark.parametrize("headings", [[0.0, 90.0, 270.0], [-90.0, 0.0, 90.0],
                                      [10.0, 90.0, 190.0]])
def test_mirror_refuses_grids_outside_0_to_180(headings):
    with pytest.raises(ValueError, match="0 to 180"):
        GridRAO(_Rao(headings), RAOSource.ORCAFLEX, mirror_xz=True)


def test_mirror_refuses_a_single_heading_grid():
    with pytest.raises(ValueError, match="0 to 180"):
        GridRAO(_Rao([90.0]), RAOSource.ORCAFLEX, mirror_xz=True)
