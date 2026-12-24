# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review fix F1 of the parametric_hull_analysis module report (#3327).

wave_number accepted any gravity: g = 0 returned infinite wave numbers, a
negative g negative ones and NaN a NaN array, all without an error, and
encounter_frequency passed them on. Both now refuse such a g.
"""
import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    encounter_frequency,
    wave_number,
)


@pytest.mark.parametrize("g", [0.0, -9.81, math.nan, math.inf])
@pytest.mark.parametrize("depth", [np.inf, 10.0])
def test_wave_number_refuses_nonphysical_gravity(g, depth):
    with pytest.raises(ValueError, match="g must be finite and > 0"):
        wave_number(np.array([0.5]), depth, g=g)


def test_encounter_frequency_refuses_nonphysical_gravity():
    with pytest.raises(ValueError, match="g must be finite and > 0"):
        encounter_frequency(np.array([0.5]), 5.0, np.array([np.pi]), g=0.0)


def test_valid_gravity_keeps_deep_water_value():
    # k = omega^2 / g = 0.36 / 9.81
    assert wave_number(np.array([0.6]))[0] == pytest.approx(0.36 / 9.81, rel=1e-15)
