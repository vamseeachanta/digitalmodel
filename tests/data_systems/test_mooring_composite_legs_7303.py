# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Multi-segment chain-rope-chain spread-mooring legs (#7303).

Chain spot values are recomputed from the coefficients the catalogue
``data/mooring_chain`` cites, for R4 studless 76 mm:
- MBL = 0.0274 x 76^2 x (44 - 0.08 x 76) = 6,001.31 kN
  (DNV-OS-E302, October 2008, Ch.2 Sec.2 Table C1, p. 22);
- EA = 85.4 x 76^2 = 493,270.4 kN and mass = 0.0199 x 76^2 = 114.9424 kg/m
  (Orcina OrcaFlex help "Chain", studless, by construction).
The router mass 0.0219 d^2 kg/m is the modular generator's own stud-link value
(mooring_router.py CHAIN_DATABASE, #4363), not a catalogue value.
Polyester 152 mm is not used: only seed sizes bridge; polyester 76 mm is
MBL = 308e6 x 0.076^2 = 1,779.008 kN (MoorPy MoorProps_default.yaml).
"""

import json
import math
import shutil
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.environment_builder import (
    EnvironmentBuilder,
)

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
    assert seg["mass_note"]["router_kg_per_m"] == pytest.approx(0.0219 * 76**2)
    assert seg["mass_note"]["router_minus_catalogue_pct"] == pytest.approx(
        100 * (0.0219 / 0.0199 - 1))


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


def test_composite_preserves_studlink_stiffness():
    leg = _leg()
    leg[0] = rope.chain_segment("R4", 76, "studlink", length_m=150)
    # Orcina OrcaFlex help, Chain, studlink EA = 101 d² kN with d in mm.
    case = rope.composite_spread_case(leg, water_depth_m=300, **LAYOUT)
    assert rope.to_orcaflex(case).mooring.lines[0].segments[0].axial_stiffness == 583376


@pytest.mark.parametrize("field", ["axial_stiffness_kn", "breaking_load_kn",
                                    "mass_in_air_kg_per_m", "nominal_diameter_mm"])
@pytest.mark.parametrize("bad", [None, math.nan, math.inf])
def test_composite_requires_chain_properties(field, bad):
    leg = _leg()
    leg[0] = rope.chain_segment("R4", 76, "studlink", length_m=150)
    leg[0]["properties"][field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        rope.composite_spread_case(leg, water_depth_m=300, **LAYOUT)


def test_composite_distinguishes_wave_direction_and_spectrum():
    waves = [dict(SEA_STATES[0], heading_deg=h, gamma=g)
             for h, g in [(0, 3.3), (90, 3.3), (90, 4.0)]]
    inputs = dict(legs={"leg": _leg()}, water_depths_m=[300], **LAYOUT)
    cases = rope.expand_composite_matrix(sea_states=waves, **inputs)
    assert len({case["case_id"] for case in cases}) == 3
    trains = [rope.to_orcaflex(case).environment.waves.trains[0] for case in cases]
    assert [(t.direction, t.gamma) for t in trains] == [(0, 3.3), (90, 3.3), (90, 4.0)]
    with pytest.raises(ValueError, match="duplicate"):
        rope.expand_composite_matrix(sea_states=waves * 2, **inputs)


@pytest.mark.parametrize("field,bad", [("heading_deg", None), ("heading_deg", math.nan),
                                        ("hs_m", -1), ("tp_s", 0), ("theory", "")])
def test_composite_refuses_invalid_sea_state(field, bad):
    wave = {**SEA_STATES[0], field: bad}
    with pytest.raises((TypeError, ValueError), match=field):
        rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                     sea_states=[wave], **LAYOUT)


def test_composite_refuses_decimal_equality_at_straight_reach():
    # 90.3 times the 5-12-13 triangle gives 451.5, 1083.6 and 1173.9 m.
    layout = dict(LAYOUT, anchor_radius_m=1123.6, water_depth_m=461.5)
    leg = _leg()
    leg[1]["length_m"] = 923.9
    with pytest.raises(ValueError, match="leg length"):
        rope.composite_spread_case(leg, **layout)
    leg[1]["length_m"] += 0.001
    case = rope.composite_spread_case(leg, **layout)
    assert case["components"][0]["leg_length_m"] == pytest.approx(1173.901, abs=1e-9)


def test_composite_requires_explicit_heading():
    wave = dict(SEA_STATES[0])
    del wave["heading_deg"]
    with pytest.raises((TypeError, ValueError), match="heading_deg"):
        rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                     sea_states=[wave], **LAYOUT)


@pytest.mark.parametrize("first,second", [
    ({"gamma": 4}, {"gamma": 4.0}),
    ({"heading_deg": 0.0}, {"heading_deg": -0.0}),
    ({"hs_m": 2, "tp_s": 8, "heading_deg": 90}, {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 90.0}),
    ({"hs_m": 0.0}, {"hs_m": -0.0}),
    ({"heading_deg": 0.0}, {"heading_deg": 360.0}),
    ({"heading_deg": -90.0}, {"heading_deg": 270.0}),
    ({"heading_deg": -32.09}, {"heading_deg": 327.91}),
    ({"heading_deg": Decimal("-32.09")}, {"heading_deg": Decimal("327.91")}),
    ({"heading_deg": Decimal("360.00000000000001")}, {"heading_deg": 1e-14}),
    ({"heading_deg": 0.0}, {"heading_deg": -1e-300}),
    ({"spectrum": [1, 2]}, {"spectrum": [1.0, 2.0]}),
])
def test_composite_refuses_numerically_equal_sea_states(first, second):
    np = pytest.importorskip("numpy")
    wave = {"theory": "jonswap", "hs_m": 2, "tp_s": 8, "heading_deg": 90}
    inputs = dict(legs={"leg": _leg()}, water_depths_m=[300], **LAYOUT)
    with pytest.raises(ValueError, match="duplicate"):
        rope.expand_composite_matrix(sea_states=[{**wave, **first}, {**wave, **second}],
                                     **inputs)
    # A NumPy int32 and a Python float of the same value are also one sea state.
    with pytest.raises(ValueError, match="duplicate"):
        rope.expand_composite_matrix(
            sea_states=[{**wave, "gamma": np.int32(4)}, {**wave, "gamma": 4.0}], **inputs)


@pytest.mark.parametrize("first,second", [
    ("JONSWAP", "jonswap"),
    ("pierson_moskowitz", "Pierson-Moskowitz"),
])
def test_composite_refuses_duplicate_wave_theories(first, second):
    inputs = dict(legs={"leg": _leg()}, water_depths_m=[300], **LAYOUT)
    waves = [dict(SEA_STATES[0], theory=name, heading_deg=90, gamma=3.3)
             for name in (first, second)]
    with pytest.raises(ValueError, match="duplicate"):
        rope.expand_composite_matrix(sea_states=waves, **inputs)
    assert [wave["theory"] for wave in waves] == [first, second]


@pytest.mark.parametrize("bad", [False, np.bool_(False), np.ma.masked, np.timedelta64(0, "s"), "", {}])
def test_composite_invalid_sea_states_cannot_select_static_cases(bad):
    with pytest.raises((TypeError, ValueError), match="sea_states"):
        rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                     sea_states=bad, **LAYOUT)


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), math.nan, ""])
def test_composite_requires_text_leg_names(bad):
    with pytest.raises((TypeError, ValueError), match="leg"):
        rope.expand_composite_matrix(legs={bad: _leg()}, water_depths_m=[300], **LAYOUT)


@pytest.mark.parametrize("theory,first,second", [
    ("jonswap", {}, {"gamma": 3.3}),
    ("Pierson-Moskowitz", {"gamma": 3.3}, {"gamma": np.int32(4)}),
    ("Torsethaugen", {"gamma": 3.3}, {"gamma": 4}),
    ("Ochi-Hubble", {"gamma": 3.3}, {"gamma": 4}),
])
def test_composite_refuses_identical_emitted_wave_trains(theory, first, second):
    inputs = dict(legs={"leg": _leg()}, water_depths_m=[300], **LAYOUT)
    wave = dict(SEA_STATES[0], theory=theory, heading_deg=90)
    waves = [{**wave, **first}, {**wave, **second}]
    trains = []
    for state in waves:
        case, = rope.expand_composite_matrix(sea_states=[state], **inputs)
        builder = EnvironmentBuilder(rope.to_orcaflex(case), BuilderContext())
        trains.append(builder.build()["Environment"]["WaveTrains"][0])
    assert trains[0] == trains[1]
    if theory == "jonswap":
        assert trains[0]["WaveGamma"] == 3.3
    else:
        assert "WaveGamma" not in trains[0]
    with pytest.raises(ValueError, match="duplicate"):
        rope.expand_composite_matrix(sea_states=waves, **inputs)


def test_composite_bridges_distinct_native_wave_theories():
    waves = [dict(SEA_STATES[0], theory=name) for name in ("jonswap", "pierson_moskowitz")]
    cases = rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                         sea_states=waves, **LAYOUT)
    trains = [rope.to_orcaflex(case).environment.waves.trains[0] for case in cases]
    assert [train.type for train in trains] == ["JONSWAP", "Pierson-Moskowitz"]


@pytest.mark.parametrize("field,bad", [("theory", "unknown"), ("gamma", "bad"), ("gamma", [4])])
def test_composite_refuses_malformed_wave_fields(field, bad):
    with pytest.raises((TypeError, ValueError), match=field):
        rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                     sea_states=[{**SEA_STATES[0], field: bad}], **LAYOUT)


def test_composite_wraps_decimal_headings_without_rounding_neighbours():
    headings = [-32.09, math.nextafter(327.91, 0), math.nextafter(360.0, 0), np.int32(360)]
    waves = [dict(SEA_STATES[0], heading_deg=h) for h in headings]
    cases = rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                         sea_states=waves, **LAYOUT)
    directions = [rope.to_orcaflex(case).environment.waves.trains[0].direction for case in cases]
    assert directions == [327.91, headings[1], headings[2], 0.0]


def test_composite_keeps_distinct_signed_headings_and_spectra():
    wave = {"theory": "jonswap", "hs_m": 2, "tp_s": 8}
    waves = [dict(wave, heading_deg=h, gamma=g)
             for h, g in [(-0.0, 4), (90, 4), (-90, 4), (90, 4.000001)]]
    cases = rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                         sea_states=waves, **LAYOUT)
    assert len({case["case_id"] for case in cases}) == 4
    assert all("-0" not in case["case_id"].split("-hs")[1][:6] for case in cases)
    trains = [rope.to_orcaflex(case).environment.waves.trains[0] for case in cases]
    assert [(t.direction, t.gamma) for t in trains] == [
        (0, 4.0), (90, 4.0), (270, 4.0), (90, 4.000001)]
    assert math.copysign(1.0, cases[0]["environment"]["wave"]["heading_deg"]) == 1.0
    assert [c["environment"]["wave"]["heading_deg"] for c in cases] == [0.0, 90.0, 270.0, 90.0]


@pytest.mark.parametrize("bad", [True, None, math.nan, math.inf, 1j, "4", 10**400])
def test_composite_refuses_invalid_optional_wave_values(bad):
    np = pytest.importorskip("numpy")
    wave = {"theory": "jonswap", "hs_m": 2, "tp_s": 8, "heading_deg": 90, "gamma": bad}
    with pytest.raises((TypeError, ValueError)):
        rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                     sea_states=[wave], **LAYOUT)
    for numpy_bad in (np.bool_(True), np.timedelta64(4, "s"), np.ma.masked):
        with pytest.raises((TypeError, ValueError)):
            rope.expand_composite_matrix(legs={"leg": _leg()}, water_depths_m=[300],
                                         sea_states=[dict(wave, gamma=numpy_bad)], **LAYOUT)
