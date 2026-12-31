"""S-lay inputs refuse booleans instead of reading True as 1 (issue 6424)."""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.installation.pipelay.ils.criteria import sagbend_check
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.integrity import (
    bending_strain_from_radius,
    concrete_crushing_check,
    concrete_crushing_strain,
    is_weld_repair_acceptable,
    weld_repair_allowable_length,
)
from digitalmodel.installation.pipelay.screening import lay_geometry, pressure_screen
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


# After-merge read of #6579: three inputs of the same functions bypassed the
# helpers, so a boolean was still read as 1 (or 0).
FLAGS = [True, False, np.bool_(True), np.bool_(False)]


@pytest.mark.parametrize("flag", FLAGS)
def test_weld_allowable_fraction_refuses_boolean(flag):
    # True read as f = 1 allowed the whole weld: 0.9 m of a 1.0 m weld passed.
    with pytest.raises(TypeError, match="allowable_fraction"):
        weld_repair_allowable_length(1.0, flag, 0.05)
    with pytest.raises(TypeError, match="allowable_fraction"):
        is_weld_repair_acceptable(0.9, 1.0, flag, 0.05)


def test_weld_allowable_fraction_numbers():
    # max(0.3 * 1.0, 0.05) = 0.3 m; a 0.9 m repair is over it.
    assert weld_repair_allowable_length(1.0, 0.3, 0.05) == pytest.approx(0.3)
    assert is_weld_repair_acceptable(0.9, 1.0, 0.3, 0.05) is False
    # A NumPy integer fraction of 1 is a real number: max(1 * 1.0, 0.05) = 1.0 m.
    assert weld_repair_allowable_length(1.0, np.int64(1), 0.05) == pytest.approx(1.0)
    assert weld_repair_allowable_length(1.0, np.float32(0.5), 0.05) == pytest.approx(0.5)
    with pytest.raises(ValueError, match="allowable_fraction"):
        weld_repair_allowable_length(1.0, math.nan, 0.05)
    with pytest.raises(TypeError, match="allowable_fraction"):
        weld_repair_allowable_length(1.0, None, 0.05)
    with pytest.raises(TypeError):
        weld_repair_allowable_length(1.0)  # the fraction is required


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_strain_concentration_factor_refuses_boolean(flag):
    # True read as SCF = 1 gave 0.002 and a PASS at 0.7065.
    with pytest.raises(TypeError, match="strain_concentration_factor"):
        concrete_crushing_strain(0.002, flag)
    with pytest.raises(TypeError, match="strain_concentration_factor"):
        concrete_crushing_check(0.4239, 150.0, 0.002, flag, 1.0)


def test_strain_concentration_factor_numbers():
    assert concrete_crushing_strain(0.002, 1.2) == pytest.approx(0.0024)
    # NumPy integer SCF = 2: 2 * 0.002 = 0.004.
    assert concrete_crushing_strain(0.002, np.int64(2)) == pytest.approx(0.004)
    # 0.4239 / 2 / 150 = 0.001413; * 1.2 = 0.0016956; / 0.002 = 0.8478.
    check = concrete_crushing_check(0.4239, 150.0, 0.002, np.float64(1.2), 1.0)
    assert check.utilisation == pytest.approx(0.8478)
    # Missing SCF keeps the documented default of 1.0: 0.001413 / 0.002 = 0.7065.
    assert concrete_crushing_check(0.4239, 150.0, 0.002).utilisation == pytest.approx(0.7065)
    with pytest.raises(ValueError, match="strain_concentration_factor"):
        concrete_crushing_strain(0.002, math.nan)
    with pytest.raises(TypeError, match="strain_concentration_factor"):
        concrete_crushing_strain(0.002, None)


PRESSURE = dict(outer_diameter_m=0.3239, wall_thickness_m=0.0159,
                yield_strength_pa=448e6, youngs_modulus_pa=207e9, poisson_ratio=0.3,
                fabrication_factor=0.93, ovality=0.005, external_pressure_pa=1e6,
                minimum_internal_pressure_pa=0.0, gamma_m=1.15, gamma_sc=1.138)


@pytest.mark.parametrize("flag", FLAGS)
def test_pressure_screen_poisson_ratio_refuses_boolean(flag):
    # False read as nu = 0 gave Pel = 48.97 MPa instead of a refusal.
    with pytest.raises(TypeError, match="poisson_ratio"):
        pressure_screen(**{**PRESSURE, "poisson_ratio": flag})


@pytest.mark.parametrize("value, error", [(math.nan, ValueError), (None, TypeError),
                                          ("0.3", TypeError)])
def test_pressure_screen_poisson_ratio_non_numbers(value, error):
    with pytest.raises(error, match="poisson_ratio"):
        pressure_screen(**{**PRESSURE, "poisson_ratio": value})


def test_pressure_screen_poisson_ratio_missing():
    args = dict(PRESSURE)
    del args["poisson_ratio"]
    with pytest.raises(TypeError, match="poisson_ratio"):
        pressure_screen(**args)
