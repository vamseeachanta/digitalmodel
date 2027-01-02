# ABOUTME: Review of schematic_generator for the field_development module report (#7104).
# ABOUTME: An unknown development_type override is refused, not drawn as a subsea tieback.
import pytest

from digitalmodel.field_development.schematic_generator import generate_field_schematic


def _config(tmp_path, development_type):
    return {
        "name": "Synthetic field",
        "water_depth_m": 600,
        "n_templates": 2,
        "n_wells": 3,
        "host_type": "FPSO",
        "flowline_length_km": 10.0,
        "output_format": "png",
        "output_path": str(tmp_path / "out.png"),
        "development_type": development_type,
    }


@pytest.mark.parametrize("development_type", ["platfrom", "fpso spread", "FPSO_SPREAD", "", 3])
def test_unknown_development_type_is_refused_and_nothing_is_written(tmp_path, development_type):
    # On main each of these falls through to the subsea-tieback drawing.
    with pytest.raises(ValueError, match="development_type"):
        generate_field_schematic(_config(tmp_path, development_type))
    assert not (tmp_path / "out.png").exists()


@pytest.mark.parametrize("development_type", ["subsea_tieback", "platform", "fpso_spread"])
def test_each_named_development_type_is_drawn(tmp_path, development_type):
    assert generate_field_schematic(_config(tmp_path, development_type)).endswith("out.png")
