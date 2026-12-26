"""Alpha-method pile capacity: hand values and refused geometry (#7103).

Synthetic inputs; API RP 2GEO Sec. 8.1.3 alpha relation as the module states.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.pile_capacity import (
    alpha_method_capacity,
    alpha_method_capacity_multilayer,
)


def test_single_layer_hand_value():
    """psi = 50/100 = 0.5; alpha = 0.5 x 0.5^-0.5 = 0.707107; f = 35.355 kPa.

    Shaft pi x 1.0 x 20 x 35.355 = 2221.441 kN; tip 9 x 50 x pi/4 = 353.429 kN.
    """
    r = alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")
    assert r.alpha == pytest.approx(0.5 / math.sqrt(0.5), rel=1e-12)
    assert r.skin_friction_kn == pytest.approx(math.pi * 20.0 * 25.0 * math.sqrt(2.0), rel=1e-12)
    assert r.end_bearing_kn == pytest.approx(9.0 * 50.0 * math.pi / 4.0, rel=1e-12)
    assert r.total_capacity_kn == pytest.approx(2574.870643, rel=1e-9)


@pytest.mark.parametrize("diameter", [-1.0, 0.0, math.nan, math.inf])
def test_single_layer_refuses_unusable_diameter(diameter):
    """D = -1 m returned a capacity of -1868.012 kN; NaN returned NaN."""
    with pytest.raises(ValueError, match="D must be finite and > 0"):
        alpha_method_capacity(diameter, 20.0, 50.0, 100.0, tip_condition="closed")


@pytest.mark.parametrize("thickness", [-10.0, 0.0, math.nan, math.inf])
def test_multilayer_refuses_unusable_layer_thickness(thickness):
    """A -10 m layer subtracted its friction: 800.010 kN instead of a refusal."""
    layers = [(20.0, 50.0, 100.0), (thickness, 80.0, 200.0)]
    with pytest.raises(ValueError, match="layer 2 thickness"):
        alpha_method_capacity_multilayer(1.0, layers, tip_condition="closed")


def test_multilayer_equals_single_layer_for_one_layer():
    one = alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")
    many = alpha_method_capacity_multilayer(1.0, [(20.0, 50.0, 100.0)], tip_condition="closed")
    assert many.total_capacity_kn == pytest.approx(one.total_capacity_kn, rel=1e-12)
