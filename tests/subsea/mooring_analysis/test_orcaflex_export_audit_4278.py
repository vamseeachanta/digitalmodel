"""Regression tests for digitalmodel #4278 items 25 and 26.

Oracles in the test: Archimedes for solid steel links
(m_dry = m_wet / (1 - rho_w / rho_s)), and a shared line-type name only
for identical exported properties.
"""

from dataclasses import replace

import pytest

from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R3_84MM,
    CHAIN_R4_84MM,
    AnchorProperties,
    MooringLine,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.orcaflex_generator import OrcaFlexModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import MooringRouter
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import (
    MooringSystem as ModularMooringSystem,
)

RHO_STEEL = 7850.0
RHO_WATER = 1025.0


def _system(*segments):
    vessel = VesselParticulars(
        vessel_type="fpso", length=250.0, beam=42.0, draft=16.0,
        displacement=120000.0, windage_area=5000.0,
    )
    lines = [
        MooringLine(
            line_id=f"ML{i + 1}",
            segments=[replace(seg, length=400.0)],
            anchor=AnchorProperties("drag", 4000.0, (400.0 * (1 - 2 * i), 0.0, -100.0)),
            fairlead_location=(20.0 * (1 - 2 * i), 0.0, -10.0),
            pretension=500.0,
        )
        for i, seg in enumerate(segments)
    ]
    return MooringSystem(MooringType.SPREAD, 100.0, lines, vessel)


# ---------------------------------------------------------------------------
# Item 25: chain dry mass from Archimedes for solid steel links.
# ---------------------------------------------------------------------------


def test_item25_chain_dry_mass_from_archimedes():
    seg = replace(CHAIN_R3_84MM, length=400.0)
    line_type = OrcaFlexModelGenerator(_system(seg)).generate_line_type(seg)
    expected = 145.0 / (1.0 - RHO_WATER / RHO_STEEL)  # 166.777 kg/m
    assert line_type["MassPerUnitLength"] == pytest.approx(round(expected, 2))


def test_item25_dry_mass_reproduces_wet_mass():
    seg = replace(CHAIN_R3_84MM, length=400.0)
    m_dry = OrcaFlexModelGenerator(_system(seg)).generate_line_type(seg)["MassPerUnitLength"]
    assert m_dry * (1.0 - RHO_WATER / RHO_STEEL) == pytest.approx(145.0, abs=0.01)


# ---------------------------------------------------------------------------
# Item 26: a shared line-type name must not merge unequal properties.
# ---------------------------------------------------------------------------


def test_item26_generator_rejects_name_collision_with_unequal_mbl(tmp_path):
    # R3/84 and R4/84 share the name "chain_84mm" but MBL 8500 vs 9800 kN.
    gen = OrcaFlexModelGenerator(_system(CHAIN_R3_84MM, CHAIN_R4_84MM))
    with pytest.raises(ValueError, match="shared by segments with different properties"):
        gen.generate_model_yml(str(tmp_path / "model.yml"))


def test_item26_generator_identical_segments_still_share_one_type(tmp_path):
    gen = OrcaFlexModelGenerator(_system(CHAIN_R3_84MM, CHAIN_R3_84MM))
    gen.generate_model_yml(str(tmp_path / "model.yml"))


def _leg(name, ea):
    return {
        "name": name,
        "segments": [{"type": "chain", "diameter": 0.084, "length": 900,
                      "grade": "R4", "axial_stiffness": ea}],
        "anchor": {"type": "anchor", "position": [800, 0, -200]},
        "fairlead": {"type": "fairlead", "position": [40, 0, -10], "vessel": "V"},
    }


def test_item26_router_rejects_name_collision_with_unequal_ea():
    system = ModularMooringSystem(lines=[_leg("A", 300000.0), _leg("B", 600000.0)])
    with pytest.raises(ValueError, match="shared by segments with different properties"):
        MooringRouter().route(system)


def test_item26_router_identical_segments_still_share_one_type():
    out = MooringRouter().route(
        ModularMooringSystem(lines=[_leg("A", 300000.0), _leg("B", 300000.0)])
    )
    assert len(out["line_types"]) == 1
