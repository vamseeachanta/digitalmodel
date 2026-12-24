"""Pipelay models refuse numeric text instead of parsing it (issue 6583)."""

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.pipelay_analysis import (
    JLayConfig,
    PipelayPipeProperties,
    SLayConfig,
)

PIPE_FIELDS = ["outer_diameter", "wall_thickness", "steel_density", "youngs_modulus",
               "smys", "poissons_ratio", "coating_thickness", "coating_density",
               "seawater_density"]
TEXT = ["207e9", b"207e9", "0.06", "nan", ""]
JLAY = dict(water_depth=1000.0, tower_angle=5.0)


@pytest.mark.parametrize("value", TEXT)
@pytest.mark.parametrize("name", PIPE_FIELDS)
def test_pipe_properties_refuse_text(name, value):
    with pytest.raises(ValidationError, match=name):
        PipelayPipeProperties(**{name: value})


@pytest.mark.parametrize("value", ["200", b"200"])
@pytest.mark.parametrize("model, base, name", [
    (SLayConfig, {}, "water_depth"),
    (SLayConfig, {}, "lay_tension"),
    (JLayConfig, JLAY, "water_depth"),
    (JLayConfig, JLAY, "top_tension"),
])
def test_lay_configs_refuse_text(model, base, name, value):
    with pytest.raises(ValidationError, match=name):
        model(**{**base, name: value})


def test_nested_pipe_dict_refuses_text():
    with pytest.raises(ValidationError, match="smys"):
        SLayConfig(pipe={"smys": "448e6"})


@pytest.mark.parametrize("name", PIPE_FIELDS)
def test_pipe_properties_refuse_nan_and_none(name):
    for value in (float("nan"), np.float64("nan"), None):
        with pytest.raises(ValidationError):
            PipelayPipeProperties(**{name: value})


@pytest.mark.parametrize("value", [np.float64(448e6), np.float32(448e6), np.int32(448_000_000),
                                   np.int64(448_000_000), 448_000_000])
def test_numpy_and_int_numbers_still_accepted(value):
    pipe = PipelayPipeProperties(smys=value)
    assert pipe.smys == pytest.approx(448e6)
    assert type(pipe.smys) is float


def test_default_results_unchanged():
    pipe = PipelayPipeProperties()
    assert pipe.youngs_modulus == 207e9
    assert SLayConfig(pipe=PipelayPipeProperties(outer_diameter=np.float64(0.3238))) \
        .calculate_overbend_stress() == SLayConfig().calculate_overbend_stress()


JLAY_SETTINGS = {
    "method": "J-Lay",
    "config": {"water_depth_m": 1500.0, "tower_angle_deg": 3.0, "top_tension_kN": 2624.9},
    "pipe": {"outer_diameter": 0.3238, "wall_thickness": 0.0206, "steel_density": 7850.0,
             "coating_thickness": 0.06, "coating_density": 2400.0, "seawater_density": 1025.0},
}


def test_workflow_yaml_exponent_text_still_parsed():
    """PyYAML reads 207.0e9 (no exponent sign) as text; the YAML layer parses it."""
    import yaml

    from digitalmodel.pipelay.validation import validate_settings

    pipe_yaml = yaml.safe_load("youngs_modulus: 207.0e9\nsmys: 448.0e6\n")
    assert pipe_yaml == {"youngs_modulus": "207.0e9", "smys": "448.0e6"}
    settings = {**JLAY_SETTINGS, "pipe": {**JLAY_SETTINGS["pipe"], **pipe_yaml}}
    pipe, _, _ = validate_settings(settings, "J-Lay")
    assert pipe.youngs_modulus == 207e9 and pipe.smys == 448e6


@pytest.mark.parametrize("value", ["abc", "nan", "inf", ""])
def test_workflow_malformed_pipe_text_refused(value):
    from digitalmodel.pipelay.validation import validate_settings

    settings = {**JLAY_SETTINGS, "pipe": {**JLAY_SETTINGS["pipe"], "smys": value}}
    with pytest.raises(ValueError, match="pipe.smys"):
        validate_settings(settings, "J-Lay")
