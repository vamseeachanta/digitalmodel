# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review fix F1 of the pipe_capacity module report (#3323).

The regime-aware burst functions accepted any wall. A negative wall returned
a negative burst pressure and a zero wall raised ZeroDivisionError (OD/0) in
both. A wall of OD/2 raised ZeroDivisionError in the RP 1111 ln form, while
the Barlow thick form returned 2 x 150 x 324 / 150 = 648 MPa. Both now raise
ValueError naming the valid range 0 < wall < OD/2. Only the RP 1111 wrapper of
the configuration routes returns 0 for a consumed wall first; the ASME B31
route passes the wall straight to barlow_burst_pressure.
"""
import math

import pytest

from digitalmodel.structural.pipe_capacity.burst_regime import (
    barlow_burst_pressure,
    rp1111_burst_pressure,
)

OD = 300.0


@pytest.mark.parametrize("wall", [-10.0, 0.0, OD / 2, 200.0, math.nan, math.inf])
def test_rp1111_burst_refuses_a_wall_outside_the_pipe(wall):
    with pytest.raises(ValueError, match="0 < wall < OD/2"):
        rp1111_burst_pressure(OD, 886.5, 15.0, wall)


@pytest.mark.parametrize("wall", [-10.0, 0.0, OD / 2, math.nan])
def test_barlow_burst_refuses_a_wall_outside_the_pipe(wall):
    with pytest.raises(ValueError, match="0 < wall < OD/2"):
        barlow_burst_pressure(OD, 324.0, 20.0, wall, 0.0)


def test_valid_walls_keep_their_hand_values():
    # Thin form at D/t = 20 > 15: 0.90 x 886.5 x 15 / 285.
    assert rp1111_burst_pressure(OD, 886.5, 15.0, 15.0) == pytest.approx(0.9 * 886.5 * 15 / 285, rel=1e-12)
    # Thin Barlow at D/t = 30 >= 20: 2 x 10 x 324 / 300 = 21.6 MPa.
    assert barlow_burst_pressure(OD, 324.0, 20.0, 10.0, 0.0) == pytest.approx(21.6, rel=1e-12)


@pytest.mark.parametrize("transition", [math.nan, math.inf, -math.inf])
def test_missing_transition(transition):
    from digitalmodel.structural.pipe_capacity import burst_regime as burst

    with pytest.raises(ValueError, match="transition"):
        barlow_burst_pressure(OD, 324, transition, 10, 0)
    with pytest.raises(ValueError, match="transition"):
        burst.barlow_required_wall(OD, 324, transition, 20)
    with pytest.raises(ValueError, match="transition"):
        rp1111_burst_pressure(OD, 886.5, transition, 15)
    with pytest.raises(ValueError, match="transition"):
        burst.rp1111_required_wall(OD, 886.5, transition, 30)


@pytest.mark.parametrize("od", [0, -300])
def test_inverse_needs_positive_diameter(od):
    from digitalmodel.structural.pipe_capacity import burst_regime as burst

    for inverse in (burst.barlow_required_wall, burst.rp1111_required_wall):
        with pytest.raises(ValueError, match="OD"):
            inverse(od, 324, 20, 20)
