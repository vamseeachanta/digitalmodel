"""#7103 F5: the multi-layer alpha result reported alpha and f of the tip layer only.

The result now carries one record per layer (thickness, Su, sigma_v', alpha,
f and skin friction), and the layer skin frictions sum to the total.
"""

import math

import pytest

from digitalmodel.geotechnical.pile_capacity import (
    alpha_method_capacity,
    alpha_method_capacity_multilayer,
)

D = 1.0
LAYERS = [(10.0, 40.0, 80.0), (5.0, 120.0, 100.0)]


def test_multilayer_returns_each_layer_by_hand():
    result = alpha_method_capacity_multilayer(D, LAYERS, tip_condition="closed")
    assert len(result.layers) == 2
    # Layer 1: Su/sigma_v' = 0.5 <= 1, alpha = 0.5 x 0.5^-0.5 = 0.7071 (capped at 1),
    # f = 0.7071 x 40 = 28.284 kPa, skin = f x pi x 1 x 10.
    first = result.layers[0]
    assert first.alpha == pytest.approx(0.5 * 0.5**-0.5, rel=1e-12)
    assert first.unit_skin_friction_kpa == pytest.approx(0.5 * 0.5**-0.5 * 40.0, rel=1e-12)
    assert first.skin_friction_kn == pytest.approx(0.5 * 0.5**-0.5 * 40.0 * math.pi * 10.0, rel=1e-12)
    assert (first.thickness_m, first.su_kpa, first.sigma_v_kpa) == (10.0, 40.0, 80.0)
    # Layer 2: Su/sigma_v' = 1.2 > 1, alpha = 0.5 x 1.2^-0.25.
    second = result.layers[1]
    assert second.alpha == pytest.approx(0.5 * 1.2**-0.25, rel=1e-12)
    assert second.alpha == result.alpha  # tip-layer fields unchanged
    assert second.unit_skin_friction_kpa == result.unit_skin_friction_kpa
    assert sum(layer.skin_friction_kn for layer in result.layers) == pytest.approx(
        result.skin_friction_kn, rel=1e-12)


def test_single_layer_returns_one_layer():
    result = alpha_method_capacity(D, 10.0, 40.0, 80.0, tip_condition="closed")
    assert len(result.layers) == 1
    assert result.layers[0].skin_friction_kn == pytest.approx(result.skin_friction_kn, rel=1e-12)
    assert result.layers[0].alpha == result.alpha
