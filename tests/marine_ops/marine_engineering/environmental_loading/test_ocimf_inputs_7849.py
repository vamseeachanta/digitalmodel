"""Input checks of the OCIMF environmental-loading inputs (#7849, F6).

F6: ``EnvironmentalConditions`` and ``VesselGeometry`` took a negative speed
(squared into the same load as a positive one), a NaN, infinite or negative
density, dimension or area, and booleans, and the force screen returned a
number. Each now raises ValueError naming the field.
"""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    EnvironmentalConditions,
    VesselGeometry,
)

COND = {"wind_speed": 20.0, "wind_direction": 45.0, "current_speed": 1.0, "current_direction": 30.0}
GEOM = {"loa": 120.0, "beam": 24.0, "draft": 6.0}


def test_valid_inputs_and_defaults():
    c = EnvironmentalConditions(**COND)
    assert (c.air_density, c.water_density) == (1.225, 1025.0)
    g = VesselGeometry(**GEOM)
    # Both current reference areas default to LOA × draft (120 m × 6 m).
    assert (g.frontal_area_current, g.lateral_area_current) == (720.0, 720.0)
    assert EnvironmentalConditions(**{**COND, "wind_speed": 0.0, "wind_direction": -90.0}).wind_speed == 0.0
    assert VesselGeometry(**GEOM, lateral_area_wind=np.float64(1800.0)).lateral_area_wind == 1800.0


@pytest.mark.parametrize("field,bad", [
    ("wind_speed", -20.0), ("wind_speed", math.nan), ("wind_speed", math.inf), ("wind_speed", True),
    ("current_speed", -1.0), ("current_speed", math.nan), ("current_speed", "1.0"),
    ("wind_direction", math.nan), ("wind_direction", math.inf), ("current_direction", True),
    ("air_density", 0.0), ("air_density", -1.225), ("air_density", math.nan),
    ("water_density", -1025.0), ("water_density", math.inf), ("water_density", True),
])
def test_f6_conditions_refuse_bad_values(field, bad):
    with pytest.raises(ValueError, match=field):
        EnvironmentalConditions(**{**COND, field: bad})


@pytest.mark.parametrize("field,bad", [
    ("loa", 0.0), ("loa", -120.0), ("loa", math.nan), ("beam", math.inf), ("beam", True),
    ("draft", -6.0), ("draft", "6"),
    ("frontal_area_wind", -300.0), ("lateral_area_wind", math.nan),
    ("frontal_area_current", 0.0), ("lateral_area_current", True),
])
def test_f6_geometry_refuses_bad_values(field, bad):
    with pytest.raises(ValueError, match=field):
        VesselGeometry(**{**GEOM, field: bad})
