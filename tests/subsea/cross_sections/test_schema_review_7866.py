"""Schema defects found by the module-report code review (#7866)."""

import math
from datetime import date, datetime, time, timedelta

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.subsea.cross_sections import (
    RadialLayer,
    UnitValue,
    load_cross_section_fixture,
    validate_cross_section,
)
from digitalmodel.subsea.cross_sections.calculations import calculate_annular_layer
from digitalmodel.subsea.cross_sections.reporting import fixture_paths

SOURCE = {"source_id": "s", "source_type": "project_assumption"}
INVALID_SCALARS = (
    False, True, np.bool_(True), np.ma.masked, np.ma.masked_all((2, 1)), math.nan,
    math.inf, None, timedelta(days=1), date(2026, 1, 1), time(12), datetime(2026, 1, 1),
    np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, np.complex128(1), "", "bad",
)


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


def test_layer_rechecks_supplied_unit_values():
    thickness = UnitValue(value=1, unit="mm")
    thickness.value = np.bool_(True)
    with pytest.raises(ValidationError, match="thickness"):
        layer(outer_diameter=UnitValue(value=10, unit="mm"), thickness=thickness)


@pytest.mark.parametrize("field", ["density", "outer_diameter", "inner_diameter", "thickness"])
def test_mapping_reports_invalid_edits_to_existing_layer(field):
    path = next(p for p in fixture_paths() if p.name == "concrete_coated_pipeline.yml")
    definition = load_cross_section_fixture(path)
    coating = definition.radial_layers[-1]
    if field == "thickness":
        # The fixture supplies both diameters, (430 - 330) / 2 = 50 mm.
        coating.thickness = UnitValue(value=50, unit="mm")
    quantity = getattr(coating, field)
    quantity.value = np.int32(quantity.value)
    assert validate_cross_section(dict(definition)).is_valid

    for invalid in INVALID_SCALARS:
        quantity.value = invalid
        report = validate_cross_section(dict(definition))
        assert not report.is_valid
        assert [issue.path for issue in report.errors] == [f"radial_layers.3.{field}.value"]


def test_layer_values_require_finite_real_scalars():
    # Preserve the numeric text accepted in the schema (report F5).
    assert UnitValue(value="1e2", unit="mm").value == 100
    for invalid in INVALID_SCALARS:
        with pytest.raises(ValidationError, match="value"):
            UnitValue(value=invalid, unit="mm")
    solid = layer(outer_diameter={"value": np.int32(10), "unit": "mm"},
                  thickness={"value": np.int32(5), "unit": "mm"})
    assert solid.derived_inner_diameter.value == 0


@pytest.mark.parametrize("unit,scale", [("m", 1), ("mm", 1000), ("inch", 1 / 0.0254)])
def test_thin_layer_redundant_diameters(unit, scale):
    # A 10 micrometre coating on a 20 mm core adds 20 micrometres to OD.
    dims = dict(inner_diameter=UnitValue(value=0.020 * scale, unit=unit),
                thickness=UnitValue(value=0.000010 * scale, unit=unit),
                density=UnitValue(value=8000, unit="kg/m^3"))
    valid = layer(**dims, outer_diameter=UnitValue(value=0.020020 * scale, unit=unit))
    if unit == "m":
        # Annular area = circumference at mid-wall times thickness.
        mass = calculate_annular_layer(valid).mass_per_length_kg_m
        assert mass == pytest.approx(8000 * math.pi * 0.020010 * 0.000010, rel=1e-12)
    with pytest.raises(ValidationError, match="outer_diameter"):
        layer(**dims, outer_diameter=UnitValue(value=0.0200208 * scale, unit=unit))
