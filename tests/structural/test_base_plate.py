"""Hand-worked checks of the ASD base plate functions."""
import math

import pytest

from digitalmodel.structural import base_plate as BPL


def test_loads_and_areas():
    assert BPL.load_with_contingency(100.0, 10.0) == pytest.approx(110.0)
    assert BPL.bearing_pressure(100.0, 10.0, 5.0) == 2.0
    assert BPL.required_area(100.0, 4.0) == 25.0
    assert BPL.punching_shear_thickness(math.pi * 1000.0, 10.0, 50.0) == pytest.approx(2.0)


def test_projection_and_thickness():
    # N = 14 in, d = 10 in, k = 0.95: m = (14 - 9.5)/2 = 2.25 in
    m = BPL.cantilever_projection(14.0, 10.0, 0.95)
    assert m == pytest.approx(2.25)
    # tp = 2 m sqrt(fp/Fy) = 2 * 2.25 * sqrt(0.36/36) = 0.45 in
    assert BPL.base_plate_thickness_asd(m, 0.36, 36.0) == pytest.approx(0.45)
    # equal to m sqrt(fp / (0.25 Fy))
    assert BPL.base_plate_thickness_asd(m, 0.36, 36.0) == pytest.approx(m * math.sqrt(0.36 / 9.0))


def test_invalid_inputs():
    with pytest.raises(ValueError):
        BPL.bearing_pressure(1.0, 0.0, 1.0)
