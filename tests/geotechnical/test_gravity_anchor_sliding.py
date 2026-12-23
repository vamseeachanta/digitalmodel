"""Hand-worked checks of the gravity anchor sliding and bearing terms."""
import math

import pytest

from digitalmodel.geotechnical import gravity_anchor_sliding as G


def test_weight_and_line_load():
    assert G.submerged_weight(100.0, 40.0, 1.025) == pytest.approx(59.0)
    assert G.submerged_weight(100.0, 40.0, 1.025, 9.81) == pytest.approx(59.0 * 9.81)
    h, u = G.line_load_components(1000.0, 30.0)
    assert (h, u) == pytest.approx((1000 * math.sqrt(3) / 2, 500.0))


def test_drained_terms():
    assert G.base_friction_resistance(1000.0, 200.0, 45.0) == pytest.approx(800.0)
    assert G.base_friction_resistance(100.0, 200.0, 45.0) == 0.0
    assert G.passive_earth_coefficient(30.0) == pytest.approx(3.0)
    assert G.drained_reaction_factor(30.0) == pytest.approx(3 - 1 / 3)
    assert G.drained_front_resistance(8 / 3, 9.0, 2.0, 5.0) == pytest.approx(0.5 * 8 / 3 * 9 * 4 * 5)
    with pytest.raises(ValueError):
        G.passive_earth_coefficient(95.0)


def test_undrained_terms_and_fos():
    assert G.undrained_sliding_resistance(10.0, 20.0) == 200.0
    assert G.undrained_bearing_capacity(10.0, 5.14, 1.2, 20.0) == pytest.approx(1233.6)
    assert G.factor_of_safety(150.0, 100.0) == 1.5
