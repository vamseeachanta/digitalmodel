"""Mooring endpoint coordinates and chord; neutral illustrative inputs."""

from math import cos, inf, isclose, nan, radians, sin, sqrt

import pytest

from digitalmodel.subsea.mooring_analysis.endpoint_geometry import (
    EndpointInput,
    mooring_endpoint_geometry,
)


def test_anchor_coordinates_and_chord():
    result = mooring_endpoint_geometry(EndpointInput(10.0, -5.0, -20.0, 300.0, 30.0, -100.0, False, False))
    assert isclose(result.anchor_x_m, 10.0 + 300.0 * cos(radians(30.0)), rel_tol=1e-12)
    assert isclose(result.anchor_y_m, -5.0 + 300.0 * sin(radians(30.0)), rel_tol=1e-12)
    assert result.anchor_z_m == -100.0
    # Horizontal leg is the span, vertical leg is the elevation difference.
    assert isclose(result.chord_length_m, sqrt(300.0**2 + 80.0**2), rel_tol=1e-12)


def test_zero_span_is_vertical_chord():
    result = mooring_endpoint_geometry(EndpointInput(4.0, 3.0, 0.0, 0.0, 45.0, -12.0, False, False))
    assert (result.anchor_x_m, result.anchor_y_m) == (4.0, 3.0)
    assert isclose(result.chord_length_m, 12.0, rel_tol=1e-12)


def test_reflections_negate_translated_coordinates():
    plain = mooring_endpoint_geometry(EndpointInput(1.0, 2.0, 0.0, 50.0, 60.0, 0.0, False, False))
    both = mooring_endpoint_geometry(EndpointInput(1.0, 2.0, 0.0, 50.0, 60.0, 0.0, True, True))
    assert both.anchor_x_m == -plain.anchor_x_m
    assert both.anchor_y_m == -plain.anchor_y_m


@pytest.mark.parametrize("data", [
    EndpointInput(nan, 0.0, 0.0, 10.0, 0.0, 0.0, False, False),
    EndpointInput(0.0, 0.0, 0.0, inf, 0.0, 0.0, False, False),
    EndpointInput(0.0, 0.0, 0.0, -1.0, 0.0, 0.0, False, False),
    EndpointInput(0.0, 0.0, 0.0, 10.0, True, 0.0, False, False),
    EndpointInput(0.0, 0.0, 0.0, 10.0, 0.0, 0.0, 1, False),
])
def test_rejects_invalid_inputs(data):
    with pytest.raises(ValueError):
        mooring_endpoint_geometry(data)
