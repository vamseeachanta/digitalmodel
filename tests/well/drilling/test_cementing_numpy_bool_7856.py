# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""F8 of the drilling module report (#7856): NumPy Booleans are refused.

``np.True_`` is not a Python ``bool`` and ``math.isfinite`` reads it as 1.0,
so before the fix an annular excess of ``np.True_`` was a 100 % excess.
"""
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.well.drilling.cementing import PrimaryCementing


@pytest.fixture
def geometry():
    return PrimaryCementing(
        hole_diameter_in=8.5, casing_od_in=5.0, casing_id_in=4.0,
        shoe_depth_ft=20000.0, float_collar_depth_ft=19920.0,
        annular_excess_fraction=0.2,
    )


@pytest.mark.parametrize("field", [
    "hole_diameter_in", "casing_od_in", "casing_id_in", "shoe_depth_ft",
    "float_collar_depth_ft", "annular_excess_fraction",
])
@pytest.mark.parametrize("value", [np.True_, np.False_])
def test_numpy_boolean_geometry_is_refused(geometry, field, value):
    with pytest.raises(ValueError, match=field):
        replace(geometry, **{field: value})


@pytest.mark.parametrize("field", ["target_top_of_cement_ft", "spacer_length_ft"])
def test_numpy_boolean_plan_length_is_refused(geometry, field):
    arguments = {"target_top_of_cement_ft": 17000.0, "spacer_length_ft": 1000.0}
    arguments[field] = np.True_
    with pytest.raises(ValueError, match=field):
        geometry.plan(**arguments)


def test_numpy_boolean_slurry_volume_is_refused(geometry):
    with pytest.raises(ValueError, match="slurry_volume_bbl"):
        geometry.top_of_cement_ft(np.True_)


def test_numpy_float_is_still_accepted(geometry):
    excess = replace(geometry, annular_excess_fraction=np.float64(0.2))
    assert excess.plan(target_top_of_cement_ft=17000.0, spacer_length_ft=0.0) == (
        geometry.plan(target_top_of_cement_ft=17000.0, spacer_length_ft=0.0))
