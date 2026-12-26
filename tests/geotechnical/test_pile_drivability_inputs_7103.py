"""Review findings F23 and F24 of the geotechnical module report (#7103).

F23: ``pile_drivability`` read a boolean as a number. ``uniform_pile(True, ...)``
built a 1 m pile, ``Hammer(True, ...)`` a 1 kg ram, ``SoilResistance(True, ...)``
1 N of resistance, and ``simulate`` took ``True`` as an initial velocity of
1 m/s at every node.
F24: an integer too large for a float (10**400) raised ``OverflowError`` and a
text value raised ``TypeError``, where the module promises ``ValueError`` for
nonphysical inputs.
"""

import pytest

from digitalmodel.geotechnical import pile_drivability as pd

PILE = pd.uniform_pile(10.0, 0.01, 2e11, 7850.0, 4)
BAD = [True, 10**400, "10"]


@pytest.mark.parametrize("value", BAD)
def test_uniform_pile_refuses_non_numbers(value):
    with pytest.raises(ValueError, match="length"):
        pd.uniform_pile(value, 0.01, 2e11, 7850.0, 4)


@pytest.mark.parametrize("value", BAD)
def test_hammer_refuses_non_numbers(value):
    with pytest.raises(ValueError, match="hammer mass"):
        pd.Hammer(value, 1e4, 1e9)


@pytest.mark.parametrize("value", BAD)
def test_soil_refuses_non_numbers(value):
    with pytest.raises(ValueError, match="ultimate resistance"):
        pd.SoilResistance(value, 0.0025, 0.5)


@pytest.mark.parametrize("value", BAD)
def test_lumped_pile_refuses_non_numbers(value):
    with pytest.raises(ValueError, match="masses_kg"):
        pd.LumpedPile((value, 1.0), (1.0,), (1.0,), (1.0,))


@pytest.mark.parametrize("value", BAD)
def test_initial_motion_refuses_non_numbers(value):
    with pytest.raises(ValueError, match="velocity"):
        pd.simulate(PILE, time_step_s=1e-5, duration_s=1e-4, initial_velocity_m_s=[value] * 5)


@pytest.mark.parametrize("value", BAD)
def test_time_step_refuses_non_numbers(value):
    with pytest.raises(ValueError, match="time step"):
        pd.simulate(PILE, time_step_s=value, duration_s=1e-4)


def test_numbers_still_accepted():
    assert PILE.lengths_m == (2.5,) * 4
    assert pd.uniform_pile(10, 1, 1, 1, 2).lengths_m == (5.0, 5.0)
    assert pd.Hammer(2000, 0, 1e9).energy_j == 0
