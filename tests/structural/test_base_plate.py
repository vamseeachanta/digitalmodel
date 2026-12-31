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


@pytest.mark.parametrize("fn,args", [
    (BPL.load_with_contingency, (100, -110)),
    (BPL.bearing_pressure, (100, True, 5)),
    (BPL.required_area, (-100, 4)),
    (BPL.punching_shear_thickness, (-100, 10, 50)),
    (BPL.cantilever_projection, (8, 10, 1)),
    (BPL.base_plate_thickness_asd, (-1, 0.36, 36)),
    (BPL.base_plate_thickness_asd, (2, math.nan, 36)),
])
def test_invalid_compression_or_geometry(fn, args):
    with pytest.raises((TypeError, ValueError)):
        fn(*args)


def test_projection_respects_column_footprint():
    # A 10 in column on a 12 in plate leaves at least 1 in each side.
    assert BPL.cantilever_projection(12, 10, 1) == 1
    with pytest.raises(ValueError, match="factor"):
        BPL.cantilever_projection(12, 10, 1.2)
    with pytest.raises(ValueError, match="plate_length"):
        BPL.cantilever_projection(9, 10, .8)
