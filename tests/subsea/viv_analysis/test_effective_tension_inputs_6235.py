"""Input checks for FrequencyCalculator.calculate_effective_tension (#6235).

T_eff(z) = T_top - w_s z, w_s = (rho_s A - rho_w pi D^2 / 4) g, for depth z
from 0 at the top to the member length. NaN is refused (#5364).
"""
import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis import (
    FrequencyCalculator, STEEL_CARBON, TubularMember,
)


@pytest.fixture
def member():
    return TubularMember('riser', 1000.0, 0.3239, 0.0159, STEEL_CARBON)


def test_control_value_at_member_length(member):
    t = FrequencyCalculator().calculate_effective_tension(2e6, member, 1000.0)
    assert t == pytest.approx(1_643_746.8, abs=0.5)


@pytest.mark.parametrize("depth", [
    math.nan, -10.0, math.inf, -math.inf, 1000.001, np.float64('nan'),
])
def test_bad_depth_refused(member, depth):
    with pytest.raises(ValueError, match="depth"):
        FrequencyCalculator().calculate_effective_tension(2e6, member, depth)


@pytest.mark.parametrize("top", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("include_weight", [True, False])
def test_bad_top_tension_refused(member, top, include_weight):
    with pytest.raises(ValueError, match="top_tension"):
        FrequencyCalculator().calculate_effective_tension(
            top, member, 10.0, include_weight=include_weight)


def test_bounds_and_numpy_integer_types(member):
    calc = FrequencyCalculator()
    assert calc.calculate_effective_tension(2e6, member, 0.0) == 2e6
    at_end = calc.calculate_effective_tension(
        np.int32(2_000_000), member, np.int32(1000))
    assert at_end == pytest.approx(1_643_746.8, abs=0.5)
    # Compressive top tension is finite and stays allowed.
    assert calc.calculate_effective_tension(-1e5, member, 0.0) == -1e5
