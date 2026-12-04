"""Regression test for digitalmodel #4278 item 24.

The generated model declares the OrcaFlex SI units system (m, te, kN). Every
density, mass and force field must therefore land in te, kN and m together.
The R4/84 record carries MBL 9800 kN, EA 850000 kN and wet mass 145 kg/m.
"""

from dataclasses import replace

import pytest

from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R4_84MM,
    AnchorProperties,
    MooringLine,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.orcaflex_generator import OrcaFlexModelGenerator


def _model():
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
    return seg, OrcaFlexModelGenerator(system).generate_model_dict()


def test_item24_units_system_is_orcaflex_si():
    _, model = _model()
    assert model["General"]["UnitsSystem"] == "SI"


def test_item24_all_fields_in_te_kn_m_together():
    seg, model = _model()
    (line_type,) = model["LineTypes"]
    env = model["Environment"]

    # Forces in kN: the record's own kN values, unscaled.
    assert line_type["EA"] == pytest.approx(seg.ea)  # 850000 kN
    assert line_type["MBL"] == pytest.approx(seg.mbl)  # 9800 kN

    # Mass in te/m: dry mass is at least the 145 kg/m wet mass, i.e. >= 0.145 te/m,
    # and a steel chain of this size is well under 1 te/m.
    assert seg.weight_water / 1000.0 <= line_type["MassPerUnitLength"] < 1.0

    # Density in te/m^3: seawater.
    assert env["WaterDensity"] == pytest.approx(1.025)

    # Lengths in m.
    assert line_type["OD"] == pytest.approx(seg.diameter / 1000.0)
    assert env["WaterDepth"] == pytest.approx(100.0)
