"""Coefficient lookup inputs and the reported current coefficients (#7849, F8 and F9).

F8: ``OCIMFDatabase.get_coefficients`` took a NaN or infinite heading and
returned NaN coefficients; it took a NaN, infinite, zero or negative
displacement and a boolean heading or displacement, and returned clamped
coefficients. The force methods passed these on. Each now raises ValueError
naming the input.

F9: ``EnvironmentalForces.calculate_total_forces`` reported in ``coefficients``
the lookup at the wind direction only, so its current coefficients were not
the ones used for the current loads when the two directions differ. The result
now also carries ``current_coefficients``, the lookup at the current direction.
"""

import io
import math

import pytest

from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    EnvironmentalConditions,
    EnvironmentalForces,
    OCIMFDatabase,
    VesselGeometry,
)

CSV = ("heading,displacement,CXw,CYw,CMw,CXc,CYc,CMc\n"
       "0,20000,-1,0,0,-0.5,0,0\n"
       "90,20000,0,1.5,-0.25,0,2,0.5\n"
       "180,20000,1,0,0,0.5,0,0\n")


@pytest.fixture
def database():
    return OCIMFDatabase(io.StringIO(CSV))


@pytest.fixture
def geometry():
    return VesselGeometry(loa=120, beam=24, draft=6, frontal_area_wind=300, lateral_area_wind=1800,
                          frontal_area_current=140, lateral_area_current=700)


def test_valid_lookup_unchanged(database):
    c = database.get_coefficients(45, 20000)
    assert (c.CXw, c.CYw, c.CMw, c.CXc, c.CYc, c.CMc) == pytest.approx((-0.5, 0.75, -0.125, -0.25, 1, 0.25))
    # #5974: heading is the wrapped request (315); table_heading is the lookup angle (45).
    port = database.get_coefficients(-45, 20000)
    assert (port.heading, port.table_heading) == pytest.approx((315, 45))


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, True, "45"])
def test_f8_heading_refused(database, bad):
    with pytest.raises(ValueError, match="heading"):
        database.get_coefficients(bad, 20000)


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -20000.0, True])
def test_f8_displacement_refused(database, bad):
    with pytest.raises(ValueError, match="displacement"):
        database.get_coefficients(45, bad)


@pytest.mark.parametrize("bad", [math.nan, -5.0, False])
def test_f8_force_methods_refuse_displacement(database, geometry, bad):
    conditions = EnvironmentalConditions(wind_speed=12, wind_direction=45, current_speed=2,
                                         current_direction=90)
    forces = EnvironmentalForces(database)
    for call in (forces.calculate_wind_forces, forces.calculate_current_forces,
                 forces.calculate_total_forces):
        with pytest.raises(ValueError, match="displacement"):
            call(conditions, geometry, bad)


def test_f9_current_coefficients_are_those_used(database, geometry):
    conditions = EnvironmentalConditions(wind_speed=12, wind_direction=45, current_speed=2,
                                         current_direction=90, air_density=1.2, water_density=1000)
    result = EnvironmentalForces(database).calculate_total_forces(conditions, geometry, 20000)
    # The wind-direction lookup is unchanged; the current lookup is at 90 degrees.
    assert result.coefficients.heading == pytest.approx(45)
    assert result.coefficients.CYw == pytest.approx(0.75)
    current = result.current_coefficients
    assert current.heading == pytest.approx(90)
    assert (current.CXc, current.CYc, current.CMc) == pytest.approx((0, 2, 0.5))
    q = 1000 * 2 ** 2 / 2
    assert result.current_fy == pytest.approx(q * 700 * current.CYc)
    assert result.current_mz == pytest.approx(q * 700 * 120 * current.CMc)
