"""Regression test for digitalmodel #4278 item 24.

The generated model declares the OrcaFlex SI units system (m, te, kN). Every
density, mass and force field must therefore land in te, kN and m together.
The R4/84 record carries MBL 9800 kN, EA 850000 kN and wet mass 145 kg/m.
"""

from dataclasses import replace
import math

import pytest
import yaml

from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R4_84MM,
    AnchorProperties,
    MooringLine,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.orcaflex_generator import OrcaFlexModelGenerator


def _generator():
    seg = replace(CHAIN_R4_84MM, length=400.0)
    vessel = VesselParticulars(
        vessel_type="fpso", length=250.0, beam=42.0, draft=16.0,
        displacement=120000.0, windage_area=5000.0,
    )
    line = MooringLine(
        line_id="ML1",
        segments=[seg],
        anchor=AnchorProperties("drag", 4000.0, (400.0, 0.0, -100.0)),
        fairlead_location=(20.0, 0.0, -10.0),
        pretension=500.0,
    )
    system = MooringSystem(MooringType.SPREAD, 100.0, [line], vessel)
    return seg, OrcaFlexModelGenerator(system)


def test_item24_units_system_is_orcaflex_si():
    _, generator = _generator()
    model = generator.generate_model_dict()
    assert model["General"]["UnitsSystem"] == "SI"


def test_item24_all_fields_in_te_kn_m_together():
    seg, generator = _generator()
    model = generator.generate_model_dict()
    (line_type,) = model["LineTypes"]
    env = model["Environment"]

    # Forces in kN: the record's own kN values, unscaled.
    assert line_type["EA"] == pytest.approx(seg.ea)  # 850000 kN
    assert line_type["MBL"] == pytest.approx(seg.mbl)  # 9800 kN

    # Hand value for item 24 on the #4338 dry-mass basis (Archimedes for solid
    # steel links): 145 / (1 - 1025/7850) / 1000 = 0.166777 te/m.
    assert line_type["MassPerUnitLength"] == pytest.approx(0.166777, abs=0.0000005)
    wet_mass = line_type["MassPerUnitLength"] * 1000 - 1025 * math.pi * (line_type["OD"] / 2)**2
    assert wet_mass == pytest.approx(seg.weight_water, abs=0.0005)

    # Density in te/m^3: seawater.
    assert env["WaterDensity"] == pytest.approx(1.025)

    # Lengths in m.
    assert math.isfinite(line_type["OD"]) and line_type["OD"] > 0
    assert env["WaterDepth"] == pytest.approx(100.0)


def test_line_type_preserves_force_precision():
    seg, generator = _generator()
    line_type = generator.generate_line_type(replace(seg, ea=850000.024, mbl=9800.034))
    assert (line_type["EA"], line_type["MBL"]) == (850000.024, 9800.034)


def test_model_yaml_has_native_density(tmp_path):
    _, generator = _generator()
    path = tmp_path / "model.yml"
    generator.generate_model_yml(str(path))
    assert yaml.safe_load(path.read_text())["Environment"]["Density"] == 1.025


@pytest.mark.parametrize(
    "field, value, message",
    [
        pytest.param("weight_water", 0.0, "dry mass|chain mass", id="zero-dry-mass"),
        pytest.param("weight_water", -10.0, "dry mass|chain mass", id="negative-dry-mass"),
        pytest.param("diameter", 0.0, "diameter", id="zero-diameter"),
        pytest.param("diameter", -84.0, "diameter", id="negative-diameter"),
        pytest.param("diameter", math.nan, "diameter", id="nan-diameter"),
        pytest.param("weight_water", math.nan, "weight_water", id="nan-weight-water"),
        pytest.param("ea", math.nan, "ea", id="nan-ea"),
        pytest.param("mbl", math.nan, "mbl", id="nan-mbl"),
    ],
)
def test_line_type_rejects_invalid_input(field, value, message):
    seg, generator = _generator()
    with pytest.raises(ValueError, match=message):
        generator.generate_line_type(replace(seg, **{field: value}))
