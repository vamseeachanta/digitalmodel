"""Hand-worked checks of the wind and current loads on a barge and its heel."""
import math

import pytest

from digitalmodel.marine_ops import barge_environmental_loads as E


def test_wind_pressure_and_drag():
    assert E.abs_wind_pressure(20.0) == pytest.approx(0.0623 * 400)
    assert E.abs_wind_pressure(50.0, 1.1, 1.5, E.ABS_WIND_PRESSURE_FACTOR_PSF_KNOTS) == pytest.approx(0.00338 * 2500 * 1.65)
    assert E.drag_force(1.025, 1.0, 1.0, 100.0) == pytest.approx(51.25)
    assert E.drag_force(1.025, 1.0, -1.0, 100.0) == pytest.approx(-51.25)


def test_heading_split():
    assert E.exposed_current_area(100.0, 30.0, 5.0, 0.0) == pytest.approx(150.0)
    assert E.exposed_current_area(100.0, 30.0, 5.0, math.pi / 2) == pytest.approx(500.0)
    # Magnitudes in every quadrant: 135 deg gives (30 + 100) * sqrt(2)/2 * 5, as at 45 deg.
    assert E.exposed_current_area(100.0, 30.0, 5.0, 3 * math.pi / 4) == pytest.approx(650 / math.sqrt(2))
    assert "|cos beta|" in E.__doc__ and "|sin beta|" in E.__doc__
    assert E.force_at_heading(10.0, 20.0, math.pi / 6) == pytest.approx(10 * math.sqrt(3) / 2 + 10)
    r, ang = E.resultant_force(3.0, 4.0)
    assert r == pytest.approx(5.0) and ang == pytest.approx(math.degrees(math.atan(0.75)))


def test_hydrostatics_and_heel():
    v = E.block_displaced_volume(100.0, 30.0, 5.0, 0.9)
    assert v == pytest.approx(13500.0)
    i = E.waterplane_transverse_inertia(100.0, 30.0)
    assert i == pytest.approx(225000.0)
    assert E.metacentric_radius(i, v) == pytest.approx(225000 / 13500)
    assert E.heel_angle_deg(0.5, 1.0) == pytest.approx(30.0)
    with pytest.raises(ValueError):
        E.heel_angle_deg(2.0, 1.0)
