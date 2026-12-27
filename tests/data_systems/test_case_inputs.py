"""Input guards for the public A05 case and touchdown calculation."""

import pytest

from digitalmodel.data_systems import scr_cases as scr
from digitalmodel.data_systems.engineering_databases import load_scr_touchdown_soil

ROW = "a05-semisub-flexjoint"


def test_bore_sweep_requires_consistent_section():
    with pytest.raises(ValueError):
        scr.expand_matrix(ROW, {"line_types.0.inner_diameter_m": [0.20]})
    # A05 OD and steel properties, synthetic 0.20 m bore. A = pi/4 (OD² - ID²).
    pipe = scr.line_type(dict(scr.scr_row(ROW), riser_pipe_id_m=0.20))
    case, = scr.expand_matrix(ROW, {"line_types.0": [pipe]})
    section, = case["line_types"]
    assert section["steel_mass_kg_per_m"] == pytest.approx(84.586799)
    assert section["axial_stiffness_n"] == pytest.approx(2.28438234e9)


def test_overlapping_axes():
    env = scr.base_case_spec(ROW)["environment"]
    with pytest.raises(ValueError):
        scr.expand_matrix(ROW, {"environment": [env], "environment.water_depth_m": [1000, 1500]})


@pytest.mark.parametrize("value", [0.24, 0, -0.1, float("nan"), True])
def test_invalid_bore(value):
    with pytest.raises((ValueError, TypeError)):
        scr.line_type(dict(scr.scr_row(ROW), riser_pipe_id_m=value))


def test_boolean_trench_width():
    with pytest.raises((ValueError, TypeError)):
        scr.touchdown_bearing_factor(load_scr_touchdown_soil(), "smooth", 0.25, True)
