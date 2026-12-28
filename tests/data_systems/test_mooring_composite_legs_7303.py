# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Multi-segment chain-rope-chain spread-mooring legs (#7303).

Chain spot values are recomputed from the coefficients the catalogue
``data/mooring_chain`` cites, for R4 studless 76 mm:
- MBL = 0.0274 x 76^2 x (44 - 0.08 x 76) = 6,001.31 kN
  (DNV-OS-E302, October 2008, Ch.2 Sec.2 Table C1, p. 22);
- EA = 85.4 x 76^2 = 493,270.4 kN and mass = 0.0199 x 76^2 = 114.9424 kg/m
  (Orcina OrcaFlex help "Chain", studless, by construction).
The modular generator also assumes studless chain (#4363).
Polyester 152 mm is not used: only seed sizes bridge; polyester 76 mm is
MBL = 308e6 x 0.076^2 = 1,779.008 kN (MoorPy MoorProps_default.yaml).
"""

import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems import mooring_chain_cases as chain
from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import MooringRouter
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringSegment

CHAIN_DIRECTORY = Path(__file__).resolve().parents[2] / "data/mooring_chain"

LAYOUT = {"n_legs": 3, "first_azimuth_deg": 0.0, "anchor_radius_m": 1200.0,
          "fairlead_radius_m": 40.0, "fairlead_z_m": -10.0}
SEA_STATES = [{"theory": "jonswap", "hs_m": hs, "tp_s": tp, "heading_deg": 180.0}
              for hs, tp in ((2.0, 8.0), (6.0, 12.0))]


def _leg(rope_material="polyester", rope_d=76.0):
    return [rope.chain_segment("R4", 76.0, "studless", length_m=150.0),
            rope.rope_segment(rope_material, rope_d, length_m=1200.0),
            rope.chain_segment("R4", 76.0, "studless", length_m=100.0)]


def test_chain_segment_matches_the_cited_r4_studless_coefficients():
    seg = rope.chain_segment("R4", 76.0, "studless", length_m=150.0)
    props = seg["properties"]
    assert seg["segment_type"] == "chain"
    assert props["breaking_load_kn"] == pytest.approx(0.0274 * 76**2 * (44 - 0.08 * 76))
    assert props["breaking_load_kn"] == pytest.approx(6001.31, abs=0.01)
    assert props["axial_stiffness_kn"] == pytest.approx(493270.4)
    assert seg["mass_note"]["catalogue_kg_per_m"] == pytest.approx(114.9424)
    assert seg["mass_note"]["router_kg_per_m"] == pytest.approx(0.0199 * 76**2)
    assert seg["mass_note"]["router_minus_catalogue_pct"] == pytest.approx(0)


def test_chain_without_a_cited_breaking_load_is_refused(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(CHAIN_DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    data["records"] = [r for r in data["records"]
                       if (r["property"], r["grade"]) != ("breaking_load", "R3")]
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="not established"):
        rope.chain_segment("R3", 76.0, "studless", length_m=150.0, directory=directory)


def test_r3_chain_uses_the_table_c1_breaking_load():
    # DNV-OS-E302 (Oct 2008) Table C1, p. 22: 0.0223 * 5776 * 37.92 = 4,884.28 kN.
    seg = rope.chain_segment("R3", 76.0, "studless", length_m=150.0)
    assert seg["properties"]["breaking_load_kn"] == pytest.approx(4884.278016)


def test_orq_chain_is_refused_because_the_generator_has_no_orq_grade():
    with pytest.raises(ValueError, match="ORQ"):
        rope.chain_segment("ORQ", 76.0, "studless", length_m=150.0)


def test_composite_leg_keeps_segment_order_from_anchor_to_fairlead():
    case = rope.composite_spread_case(_leg(), water_depth_m=300.0, **LAYOUT)
    validate_case_spec(case)
    segs = case["structure"]["lines"][0]["segments"]
    assert [s["type"] for s in segs] == ["chain", "polyester", "chain"]
    assert [s["length_m"] for s in segs] == [150.0, 1200.0, 100.0]
    assert segs[0]["grade"] == "R4"
    assert "grade" not in segs[1]
    comp = case["components"][0]
    assert comp["materials"] == ["chain", "polyester", "chain"]
    assert comp["leg_length_m"] == pytest.approx(1450.0)
    assert len(comp["mass_notes"]) == 3


def test_composite_leg_bridges_to_the_modular_generator():
    spec = rope.to_orcaflex(rope.composite_spread_case(_leg(), water_depth_m=300.0, **LAYOUT))
    segs = spec.mooring.lines[0].segments
    assert [s.type.value for s in segs] == ["chain", "polyester", "chain"]
    assert segs[0].grade.value == "R4"
    assert segs[0].breaking_load == pytest.approx(6001.31, abs=0.01)
    assert segs[0].axial_stiffness == pytest.approx(493270.4)
    assert segs[1].breaking_load == pytest.approx(1779.008)
    assert len(spec.mooring.lines) == 3


@pytest.mark.parametrize("diameter_mm", [74, 210])
def test_catalogue_chain_boundaries_through_both_bridges(diameter_mm):
    """Compare both bridges to Orcina's Chain and Mechanical properties tables."""
    kinds = ["studless", "studlink"]
    cases = chain.expand_cases(water_depths_m=[300], diameters_mm=[diameter_mm],
                               grades=["R4"], constructions=kinds, line_length_m=[1500])
    leg = [rope.chain_segment("R4", diameter_mm, "studless", length_m=150),
           rope.rope_segment("polyester", 76, length_m=1200),
           rope.chain_segment("R4", diameter_mm, "studlink", length_m=100)]
    composite = rope.composite_spread_case(leg, water_depth_m=300, **LAYOUT)
    validate_case_spec(composite)
    spec = rope.to_orcaflex(composite)
    for line in spec.mooring.lines:
        assert [segment.construction for segment in line.segments] == ["studless", None, "studlink"]

    router = MooringRouter()
    routed = router.route(spec.mooring)["line_types"]
    assert len(routed) == 3
    d = diameter_mm / 1000
    for case, kind, mass, od, ea in zip(cases, kinds, (19.9, 21.9), (1.80, 1.89),
                                        (0.854e8, 1.01e8), strict=True):
        assert case["materials"]["mass_in_air_kg_per_m"] == pytest.approx(1000 * mass * d**2)
        single = chain.to_modular_segment(case)
        assert single["construction"] == kind
        exported = router._segment_to_linetype(MooringSegment(**single))
        assert exported in routed
        props = exported["properties"]
        assert props["MassPerUnitLength"] == pytest.approx(mass * d**2)
        assert props["OD"] == pytest.approx(od * d)
        assert props["EA"] == pytest.approx(ea * d**2)
        assert props["AllowableTension"] == pytest.approx(2.74e4 * d**2 * (44 - 80 * d))


def test_chain_construction_spellings_agree():
    data = dict(type="chain", diameter=0.1, length=150, grade="R4")
    router = MooringRouter()
    for kind in ("studless", "studlink"):
        current = MooringSegment(**data, construction=kind)
        legacy = MooringSegment(**data, chain_construction=kind)
        assert router._segment_to_linetype(legacy) == router._segment_to_linetype(current)
    with pytest.raises(ValueError, match="disagree"):
        MooringSegment(**data, construction="studless", chain_construction="studlink")


def test_leg_shorter_than_the_anchor_to_fairlead_distance_is_refused():
    short = [rope.chain_segment("R4", 76.0, "studless", length_m=100.0),
             rope.rope_segment("polyester", 76.0, length_m=500.0)]
    # anchor (1200, 0, -300) to fairlead (40, 0, -10): 1195.7 m > 600 m
    with pytest.raises(ValueError, match="shorter than"):
        rope.composite_spread_case(short, water_depth_m=300.0, **LAYOUT)


def test_single_segment_spread_case_is_unchanged():
    one = rope.rope_segment("wire", 32, length_m=1000.0)
    layout = {"n_legs": 4, "first_azimuth_deg": 45.0, "anchor_radius_m": 900.0,
              "fairlead_radius_m": 40.0, "fairlead_z_m": -10.0}
    case = rope.spread_case(one, water_depth_m=200.0, **layout)
    assert case["components"][0]["material"] == "wire"
    assert len(case["structure"]["lines"][0]["segments"]) == 1


def test_worked_composite_matrix_has_twelve_cases_and_each_bridges():
    legs = {"chain-poly76-chain": _leg("polyester", 76.0),
            "chain-wire32-chain": _leg("wire", 32.0)}
    cases = rope.expand_composite_matrix(legs=legs, water_depths_m=[200.0, 300.0, 400.0],
                                         sea_states=SEA_STATES, **LAYOUT)
    assert len(cases) == 3 * 2 * 2
    assert len({c["case_id"] for c in cases}) == 12
    specs = [rope.to_orcaflex(c) for c in cases]
    assert {s.environment.water.depth for s in specs} == {200.0, 300.0, 400.0}
    assert {s.mooring.lines[0].segments[1].type.value for s in specs} == {"polyester", "wire_rope"}
    assert all(math.isclose(sum(seg.length for seg in s.mooring.lines[0].segments), 1450.0)
               for s in specs)
