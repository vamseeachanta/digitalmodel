"""Schema defects found by the module-report code review (#7866)."""

import pytest
from pydantic import ValidationError

from digitalmodel.subsea.cross_sections import RadialLayer, UnitValue, validate_cross_section

SOURCE = {"source_id": "s", "source_type": "project_assumption"}


def layer(**dims):
    return RadialLayer(name="a", role="r", material="m", provenance=SOURCE, **dims)


def test_wall_thicker_than_radius_is_refused():
    # OD 10 mm with a 6 mm wall gives a bore of 10 - 2 x 6 = -2 mm.
    with pytest.raises(ValidationError, match="inner diameter"):
        layer(outer_diameter={"value": 10, "unit": "mm"}, thickness={"value": 6, "unit": "mm"})


def test_wall_of_half_the_diameter_is_a_solid_core():
    solid = layer(outer_diameter={"value": 10, "unit": "mm"}, thickness={"value": 5, "unit": "mm"})
    assert solid.derived_inner_diameter.value == 0.0


def test_negative_derived_bore_is_reported_invalid():
    definition = {
        "id": "x", "name": "x", "family": "rigid_pipeline_flowline", "duty": "static",
        "provenance": [SOURCE],
        "radial_layers": [{
            "name": "a", "role": "r", "material": "m", "provenance": SOURCE,
            "outer_diameter": {"value": 10, "unit": "mm"},
            "thickness": {"value": 6, "unit": "mm"},
        }],
    }
    assert validate_cross_section(definition).is_valid is False


def test_two_dimensions_in_different_units_are_refused():
    # 100 mm + 2 x 0.01 m was added as 100.02 mm instead of 120 mm.
    with pytest.raises(ValidationError, match="same length unit"):
        layer(inner_diameter={"value": 100, "unit": "mm"}, thickness={"value": 0.01, "unit": "m"})


def test_boolean_value_is_refused():
    with pytest.raises(ValidationError, match="boolean"):
        UnitValue(value=True, unit="m")
