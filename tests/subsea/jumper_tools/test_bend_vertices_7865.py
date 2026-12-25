"""Module report #7865: bend_geometry refuses vertices it cannot measure."""

import math

import pytest

from digitalmodel.subsea.jumper_tools.jumper_cases import bend_geometry


def test_valid_right_angle_keeps_its_answer():
    g = bend_geometry([(0.0, 0.0, 0.0), (10.0, 0.0, 0.0), (10.0, 10.0, 0.0)], 2.0)
    assert g["length_m"] == pytest.approx(20.0 - 4.0 + math.pi, rel=1e-12)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_non_finite_vertex_is_refused(bad):
    # Main: a NaN corner gives a zero-angle bend and a NaN length without an error.
    with pytest.raises(ValueError, match="finite"):
        bend_geometry([(0.0, 0.0, 0.0), (10.0, bad, 0.0), (10.0, 10.0, 0.0)], 2.0)


def test_two_coordinate_vertex_is_refused():
    # Main: zip truncates a 2-D point and measures the line in the wrong space.
    with pytest.raises(ValueError, match="three"):
        bend_geometry([(0.0, 0.0, 0.0), (10.0, 0.0), (10.0, 10.0, 0.0)], 2.0)
