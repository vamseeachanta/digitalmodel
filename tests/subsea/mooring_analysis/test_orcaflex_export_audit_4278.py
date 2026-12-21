"""Regression tests for digitalmodel #4278 items 25 and 26.

Oracles in the test: Archimedes for solid steel links
(m_dry = m_wet / (1 - rho_w / rho_s)), and a shared line-type name only
for identical exported properties.
"""

from dataclasses import replace
from math import pi
from sys import float_info

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R3_84MM,
    CHAIN_R3_102MM,
    CHAIN_R4_84MM,
    POLYESTER_140MM,
    WIRE_76MM,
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
    # Exported in te/m (OrcaFlex SI: m, te, kN; #4278 item 24, PR #4339).
    assert line_type["MassPerUnitLength"] == pytest.approx(round(expected / 1000, 6))


@pytest.mark.parametrize("seg", [CHAIN_R3_84MM, CHAIN_R3_102MM])
def test_item25_dry_mass_reproduces_wet_mass(seg, tmp_path):
    path = tmp_path / "model.yml"
    OrcaFlexModelGenerator(_system(seg)).generate_model_yml(str(path))
    model = yaml.safe_load(path.read_text())
    line_type = model["LineTypes"][0]
    # Native Density (te/m^3) and mass (te/m); submerged result back in kg/m.
    displaced = model["Environment"]["Density"] * pi * line_type["OD"]**2 / 4
    submerged = (line_type["MassPerUnitLength"] - displaced) * 1000
    assert submerged == pytest.approx(seg.weight_water, abs=0.005)
    for key in ("OuterContactDiameter", "NormalDragLiftDiameter", "AxialDragLiftDiameter", "StressOD"):
        assert line_type[key] == seg.diameter / 1000


@pytest.mark.parametrize("field", ["weight_water", "diameter"])
@pytest.mark.parametrize("value", [0, -1, float("nan"), float("inf"), "", None])
def test_chain_invalid_mass_or_diameter(field, value):
    seg = replace(CHAIN_R3_84MM, **{field: value})
    with pytest.raises(ValueError, match=field):
        OrcaFlexModelGenerator(_system(seg)).generate_model_dict()


@pytest.mark.parametrize(("field", "value"), [
    # 0.0001 kg/m wet gives 0.000115 kg/m dry, zero at the 1 g/m (1e-6 te/m) export precision.
    ("weight_water", float_info.max), ("weight_water", 0.0001), ("diameter", 0.049),
])
def test_chain_rejects_unrepresentable_export(field, value):
    seg = replace(CHAIN_R3_84MM, **{field: value})
    with pytest.raises(ValueError, match=field):
        OrcaFlexModelGenerator(_system(seg)).generate_model_dict()


def test_small_positive_chain_at_export_precision():
    seg = replace(CHAIN_R3_84MM, diameter=0.051, weight_water=0.005)
    line_type = OrcaFlexModelGenerator(_system(seg)).generate_line_type(seg)
    # 0.005 / (1 - 1025/7850) = 0.00575 kg/m, 0.000006 te/m at export precision.
    assert line_type["MassPerUnitLength"] == 0.000006
    assert line_type["OuterContactDiameter"] == 0.0001
    assert 0 < line_type["OD"] < 0.001


@pytest.mark.parametrize("seg", [WIRE_76MM, POLYESTER_140MM, replace(WIRE_76MM, weight_water=0)])
def test_nonchain_nominal_displacement(seg):
    line_type = OrcaFlexModelGenerator(_system(seg)).generate_line_type(seg)
    assert line_type["OD"] == seg.diameter / 1000
    displaced = RHO_WATER * pi * line_type["OD"]**2 / 4  # kg/m
    submerged = line_type["MassPerUnitLength"] * 1000 - displaced  # te/m to kg/m
    assert submerged == pytest.approx(seg.weight_water, abs=0.005)


# ---------------------------------------------------------------------------
# Item 26: a shared line-type name must not merge unequal properties.
# ---------------------------------------------------------------------------


def test_item26_generator_rejects_name_collision_with_unequal_mbl(tmp_path):
    # R3/84 and R4/84 share the name "chain_84mm" but MBL 5865.963 vs 7207.506 kN (grade formula, #5434).
    gen = OrcaFlexModelGenerator(_system(CHAIN_R3_84MM, CHAIN_R4_84MM))
    with pytest.raises(ValueError, match=r"chain_84mm.*MBL.*5865\.963.*7207\.506"):
        gen.generate_model_yml(str(tmp_path / "model.yml"))


def test_item26_generator_identical_segments_still_share_one_type(tmp_path):
    gen = OrcaFlexModelGenerator(_system(CHAIN_R3_84MM, CHAIN_R3_84MM))
    path = tmp_path / "model.yml"
    gen.generate_model_yml(str(path))
    model = yaml.safe_load(path.read_text())
    assert len(model["LineTypes"]) == 1
    name = model["LineTypes"][0]["Name"]
    assert [line["LineType"] for line in model["Lines"]] == [[name], [name]]


@pytest.mark.parametrize(
    "length", [-50.0, 0.0, 0.004, float("nan"), float("inf"), "", None,
               True, False, np.bool_(True)],
)
def test_generator_rejects_invalid_segment_length(length):
    # #4349 leftover from the #4339 review: negative and NaN lengths exported.
    system = _system(CHAIN_R3_84MM)
    system.lines[0].segments[0] = replace(CHAIN_R3_84MM, length=length)
    with pytest.raises(ValueError, match="ML1: segment length"):
        OrcaFlexModelGenerator(system).generate_model_dict()


def test_generator_keeps_smallest_exportable_segment_length():
    system = _system(CHAIN_R3_84MM)
    system.lines[0].segments[0] = replace(CHAIN_R3_84MM, length=0.005)
    line = OrcaFlexModelGenerator(system).generate_model_dict()["Lines"][0]
    assert line["Length"] == [0.01]
    assert line["TargetSegmentLength"] == [0.01]


@pytest.mark.parametrize("length", [0.005, 0.05, 0.099])
def test_generator_short_segment_target_length_is_positive(length):
    # Below 0.1 m, length / 20 rounds to 0.00; a zero target is not a valid
    # OrcaFlex segmentation, so the target is floored at the exported 0.01 m.
    system = _system(CHAIN_R3_84MM)
    system.lines[0].segments[0] = replace(CHAIN_R3_84MM, length=length)
    line = OrcaFlexModelGenerator(system).generate_model_dict()["Lines"][0]
    assert line["TargetSegmentLength"] == [0.01]


def test_generator_target_segment_length_unchanged_for_normal_sections():
    system = _system(CHAIN_R3_84MM, CHAIN_R3_84MM)
    system.lines[1].segments[0] = replace(CHAIN_R3_84MM, length=100.0)
    lines = OrcaFlexModelGenerator(system).generate_model_dict()["Lines"]
    assert [line["TargetSegmentLength"] for line in lines] == [[10.0], [5.0]]


def test_empty_generator_has_no_line_types():
    assert OrcaFlexModelGenerator(_system()).generate_model_dict()["LineTypes"] == []


def _leg(name, ea):
    return {
        "name": name,
        "segments": [{"type": "chain", "diameter": 0.084, "length": 900,
                      "grade": "R4", "axial_stiffness": ea}],
        "anchor": {"type": "anchor", "position": [800, 0, -200]},
        "fairlead": {"type": "fairlead", "position": [40, 0, -10], "vessel": "V"},
    }


def test_item26_router_keeps_unequal_ea_in_distinct_types():
    """Item 26 first failed closed on this collision; since #4015 the EA
    override is part of the line-type name, so each leg keeps its own EA.
    The shared-name guard is still exercised by the rope breaking-load case in
    tests/solvers/orcaflex/modular_generator/routers/test_mooring_router.py."""
    out = MooringRouter().route(
        ModularMooringSystem(lines=[_leg("A", 300000.0), _leg("B", 600000.0)])
    )
    ea = {lt["name"]: lt["properties"]["EA"] for lt in out["line_types"]}
    assert ea == {"chain_84mm_R4_ea300000.0": 300000.0, "chain_84mm_R4_ea600000.0": 600000.0}
    rows = [line["properties"]["LineType, Length, NumberOfSegments"][0][0]
            for line in out["lines"]]
    assert rows == ["chain_84mm_R4_ea300000.0", "chain_84mm_R4_ea600000.0"]


def test_item26_router_identical_segments_still_share_one_type():
    out = MooringRouter().route(
        ModularMooringSystem(lines=[_leg("A", 300000.0), _leg("B", 300000.0)])
    )
    assert len(out["line_types"]) == 1


@pytest.mark.parametrize("ea", [0, -1, float("nan"), ""])
def test_router_rejects_invalid_ea_at_input(ea):
    with pytest.raises(ValueError, match="axial_stiffness"):
        ModularMooringSystem(lines=[_leg("A", ea)])


def test_router_rejects_empty_lines_at_input():
    with pytest.raises(ValueError, match="lines"):
        ModularMooringSystem(lines=[])


def test_generator_half_precision_length_stays_finite_at_export():
    system = _system(CHAIN_R3_84MM)
    system.lines[0].segments[0] = replace(CHAIN_R3_84MM, length=np.float16(1000.0))
    model = OrcaFlexModelGenerator(system).generate_model_dict()
    assert model["Lines"][0]["Length"] == [1000.0]
    assert isinstance(model["Lines"][0]["Length"][0], float)
    assert model["Lines"][0]["TargetSegmentLength"] == [10.0]
