"""S-lay inputs refuse booleans instead of reading True as 1 (issue 6424)."""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.installation.pipelay.ils.criteria import sagbend_check
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.integrity import bending_strain_from_radius
from digitalmodel.installation.pipelay.screening import lay_geometry
from digitalmodel.orcaflex.pipelay_analysis import (
    JLayConfig,
    PipelayPipeProperties,
    SLayConfig,
)

BOOLEANS = [True, np.bool_(True)]
GEOMETRY = dict(method="S-Lay", outer_diameter_m=0.3239, suspended_height_m=100.0,
                submerged_weight_n_per_m=1000.0, horizontal_tension_n=2.0e5,
                stinger_radius_m=150.0)
SECTION = dict(outer_diameter_m=0.3239, wall_thickness_m=0.0191, smys_pa=448e6)


@pytest.mark.parametrize("flag", BOOLEANS)
@pytest.mark.parametrize("name", ["outer_diameter_m", "suspended_height_m",
                                  "submerged_weight_n_per_m", "horizontal_tension_n",
                                  "stinger_radius_m"])
def test_lay_geometry_refuses_boolean(name, flag):
    with pytest.raises(TypeError, match=name):
        lay_geometry(**{**GEOMETRY, name: flag})


@pytest.mark.parametrize("flag", BOOLEANS)
@pytest.mark.parametrize("name", ["bending_strain", "dynamic_factor"])
def test_sagbend_check_refuses_boolean(name, flag):
    args = dict(bending_strain=0.001, dynamic_factor=1.0)
    with pytest.raises(TypeError, match=name):
        sagbend_check("sag", effective_tension_n=2.0e5, depth_m=100.0,
                      section=PipeSection(**SECTION), **{**args, name: flag})


@pytest.mark.parametrize("flag", BOOLEANS)
@pytest.mark.parametrize("name", ["outer_diameter_m", "smys_pa", "hardening_exponent"])
def test_pipe_section_refuses_boolean(name, flag):
    with pytest.raises(TypeError, match=name):
        PipeSection(**{**SECTION, name: flag})


@pytest.mark.parametrize("flag", BOOLEANS)
@pytest.mark.parametrize("name", ["outer_diameter", "bend_radius"])
def test_bending_strain_from_radius_refuses_boolean(name, flag):
    args = dict(outer_diameter=0.3239, bend_radius=150.0)
    with pytest.raises(TypeError, match=name):
        bending_strain_from_radius(**{**args, name: flag})


@pytest.mark.parametrize("flag", BOOLEANS)
@pytest.mark.parametrize("model, name", [
    (PipelayPipeProperties, "outer_diameter"), (PipelayPipeProperties, "steel_density"),
    (SLayConfig, "water_depth"), (SLayConfig, "stinger_radius"),
    (SLayConfig, "departure_angle"), (SLayConfig, "lay_tension"),
    (JLayConfig, "tower_angle"),
])
def test_pipelay_models_refuse_boolean(model, name, flag):
    args = dict(water_depth=1000.0, tower_angle=5.0) if model is JLayConfig else {}
    with pytest.raises(ValidationError, match=f"{name}[\\s\\S]*boolean"):
        model(**{**args, name: flag})


def test_numpy_scalars_still_accepted():
    """NumPy integer and float scalars give the same result as the floats."""
    base = lay_geometry(**GEOMETRY)
    numpy_geometry = lay_geometry(**{**GEOMETRY, "stinger_radius_m": np.int32(150),
                                     "outer_diameter_m": np.float64(0.3239)})
    assert numpy_geometry == base
    assert bending_strain_from_radius(np.float32(0.5), np.int64(100)) == pytest.approx(0.0025)
    section = PipeSection(outer_diameter_m=np.float64(0.3239), wall_thickness_m=0.0191,
                          smys_pa=np.int64(448_000_000))
    assert section.steel_area_m2 == pytest.approx(PipeSection(**SECTION).steel_area_m2)
    assert SLayConfig(stinger_radius=np.int32(120)).stinger_radius == 120.0


@pytest.mark.parametrize("value", [math.nan, None, "1.0"])
def test_non_numbers_refused(value):
    with pytest.raises((TypeError, ValueError)):
        lay_geometry(**{**GEOMETRY, "outer_diameter_m": value})
    with pytest.raises((TypeError, ValueError)):
        bending_strain_from_radius(0.3239, value)
    with pytest.raises((TypeError, ValueError)):
        PipeSection(**{**SECTION, "smys_pa": value})
