# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Wire and fibre rope properties, spread-mooring case specs and OrcaFlex bridge (#7303).

Spot values are recomputed from the MoorPy coefficients the catalogue cites
(NREL MoorPy commit 1fb29f8, moorpy/library/MoorProps_default.yaml, wire lines
85-89, polyester lines 93-99, nylon lines 105-112; BSD 3-Clause):
- wire 32 mm: MBL = 1022e6 x 0.032^2 = 1,046.528 kN; EA = 97.1e9 x 0.032^2 = 99,430.4 kN;
  mass = 5293 x 0.032^2 = 5.420 kg/m;
- polyester 76 mm: MBL = 308e6 x 0.076^2 = 1,779.008 kN; EA = 14 x MBL = 24,906.112 kN.
Router masses are the modular generator's own defaults (mooring_router.py,
WIRE_ROPE_DEFAULTS and POLYESTER_DEFAULTS), not catalogue values.
"""

import math

import numpy as np
import pytest

from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.parametrics.case_spec import _case_id, validate_case_spec

LAYOUT = {"n_legs": 4, "first_azimuth_deg": 45.0, "anchor_radius_m": 900.0,
          "fairlead_radius_m": 40.0, "fairlead_z_m": -10.0}
SEA_STATES = [{"theory": "jonswap", "hs_m": hs, "tp_s": tp, "heading_deg": 180.0}
              for hs, tp in ((2.0, 8.0), (4.0, 10.0), (6.0, 12.0))]


def test_wire_32mm_matches_the_cited_coefficients():
    props = rope.rope_properties("wire", 32)
    assert props["breaking_load_kn"] == pytest.approx(1046.528)
    assert props["axial_stiffness_kn"] == pytest.approx(99430.4)
    assert props["mass_in_air_kg_per_m"] == pytest.approx(5.420032)
    assert props["family"] == "MoorPy generic wire"
    assert "MoorProps_default.yaml" in props["source"]


def test_polyester_76mm_matches_the_cited_coefficients():
    props = rope.rope_properties("polyester", 76)
    assert props["breaking_load_kn"] == pytest.approx(1779.008)
    assert props["axial_stiffness_kn"] == pytest.approx(14 * 1779.008)


def test_size_outside_the_catalogue_is_refused():
    with pytest.raises(ValueError, match="no catalogue row"):
        rope.rope_properties("wire", 30)
    with pytest.raises(ValueError, match="material"):
        rope.rope_properties("hmpe", 76)


def test_router_mass_differs_from_the_catalogue_and_is_reported():
    seg = rope.rope_segment("wire", 32, length_m=1000.0)
    assert seg["mass_note"]["catalogue_kg_per_m"] == pytest.approx(5.420032)
    assert seg["mass_note"]["router_kg_per_m"] == pytest.approx(0.00437 * 32**2)
    assert seg["mass_note"]["router_minus_catalogue_pct"] == pytest.approx(
        100 * (0.00437 * 1024 / 5.420032 - 1))
    poly = rope.rope_segment("polyester", 76, length_m=1000.0)
    assert poly["mass_note"]["router_kg_per_m"] == pytest.approx(0.000555 * 76**2)


def test_nylon_is_not_bridged_without_hydrodynamic_coefficients():
    case = rope.spread_case(rope.rope_segment("nylon", 76, length_m=1000.0),
                            water_depth_m=200.0, **LAYOUT)
    validate_case_spec(case)
    with pytest.raises(ValueError, match="not established"):
        rope.to_orcaflex(case)


def test_spread_layout_geometry():
    case = rope.spread_case(rope.rope_segment("wire", 32, length_m=1000.0),
                            water_depth_m=200.0, **LAYOUT)
    lines = case["structure"]["lines"]
    assert len(lines) == 4
    x, y, z = lines[0]["anchor"]["position_m"]
    assert (x, y, z) == pytest.approx((900 * math.cos(math.pi / 4), 900 * math.sin(math.pi / 4), -200))
    fx, fy, fz = lines[2]["fairlead"]["position_m"]
    assert (fx, fy, fz) == pytest.approx((40 * math.cos(5 * math.pi / 4),
                                          40 * math.sin(5 * math.pi / 4), -10))
    assert [c["leg_azimuth_deg"] for c in case["components"]] == [45.0, 135.0, 225.0, 315.0]
    assert "lay_azimuth_deg" not in lines[0]


def test_wire_case_bridges_to_the_modular_generator_with_mbl_and_ea():
    case = rope.spread_case(rope.rope_segment("wire", 32, length_m=1000.0),
                            water_depth_m=200.0, **LAYOUT)
    spec = rope.to_orcaflex(case)
    seg = spec.mooring.lines[0].segments[0]
    assert seg.type.value == "wire_rope"
    assert seg.diameter == pytest.approx(0.032)
    assert seg.breaking_load == pytest.approx(1046.528)
    assert seg.axial_stiffness == pytest.approx(99430.4)
    assert spec.environment.water.depth == 200.0
    assert spec.mooring.lines[3].anchor.position[2] == pytest.approx(-200.0)


def test_worked_matrix_has_eighteen_cases_and_each_bridges():
    cases = rope.expand_matrix(
        components=[("wire", 32), ("polyester", 76)], line_length_m=1000.0,
        water_depths_m=[150.0, 200.0, 250.0], sea_states=SEA_STATES, **LAYOUT)
    assert len(cases) == 3 * 2 * 3
    assert len({c["case_id"] for c in cases}) == 18
    specs = [rope.to_orcaflex(c) for c in cases]
    assert {s.environment.water.depth for s in specs} == {150.0, 200.0, 250.0}
    assert {s.mooring.lines[0].segments[0].type.value for s in specs} == {"wire_rope", "polyester"}
    assert sorted({s.environment.waves.trains[0].height for s in specs}) == [2.0, 4.0, 6.0]


def _wave_matrix(states, composite=False):
    args = dict(water_depths_m=[200], sea_states=states, **LAYOUT)
    if composite:
        wire = rope.rope_segment("wire", 32, length_m=1000)
        return rope.expand_composite_matrix(legs={"wire": [wire]}, **args)
    return rope.expand_matrix(components=[("wire", 32)], line_length_m=1000, **args)


@pytest.mark.parametrize("key", ["heading_deg", "hs_m", "tp_s"])
@pytest.mark.parametrize("bad", [None, math.nan, math.inf])
def test_finite_dynamic_waves(key, bad):
    with pytest.raises((ValueError, TypeError), match=key):
        _wave_matrix([dict(SEA_STATES[0], **{key: bad})])


def test_missing_heading_cannot_default_to_zero():
    wave = dict(SEA_STATES[0])
    del wave["heading_deg"]
    with pytest.raises((ValueError, TypeError), match="heading_deg"):
        _wave_matrix([wave])
    case = _wave_matrix(SEA_STATES[:1])[0]
    case["environment"]["wave"] = wave
    with pytest.raises((ValueError, TypeError), match="heading_deg"):
        rope.to_orcaflex(case)


@pytest.mark.parametrize("composite", [False, True])
def test_only_none_selects_static(composite):
    assert "wave" not in _wave_matrix(None, composite)[0]["environment"]
    with pytest.raises(ValueError, match="sea_states"):
        _wave_matrix([], composite)


@pytest.mark.parametrize("composite", [False, True])
def test_directional_wave_ids(composite):
    waves = [dict(SEA_STATES[0], heading_deg=h) for h in (0, 90)]
    cases = _wave_matrix(waves, composite)
    assert len({c["case_id"] for c in cases}) == 2
    assert [rope.to_orcaflex(c).environment.waves.trains[0].direction for c in cases] == [0, 90]
    with pytest.raises(ValueError, match="duplicate"):
        _wave_matrix(waves * 2, composite)


def _wave_cases(*waves):
    return rope.expand_matrix(components=[("wire", 32)], line_length_m=1000,
                              water_depths_m=[200], sea_states=list(waves), **LAYOUT)


@pytest.mark.parametrize("key,bad", [("heading_deg", math.nan), ("hs_m", True), ("tp_s", True)])
def test_invalid_wave_cannot_reach_bridge(key, bad):
    with pytest.raises((TypeError, ValueError), match=key):
        _wave_cases({**SEA_STATES[0], key: bad})


def test_directional_cases_reach_bridge():
    waves = [{**SEA_STATES[0], "heading_deg": d} for d in (0, 90)]
    cases = _wave_cases(*waves)
    assert len({case["case_id"] for case in cases}) == 2
    assert [rope.to_orcaflex(c).environment.waves.trains[0].direction for c in cases] == [0, 90]
    with pytest.raises(ValueError, match="duplicate"):
        _wave_cases(waves[0], waves[0])


def test_composite_case_id_includes_the_normalised_wave_once():
    leg = [rope.rope_segment("wire", 32, length_m=500) for _ in range(2)]
    inputs = dict(legs={"wire": leg}, water_depths_m=[200], **LAYOUT)
    (base,) = rope.expand_composite_matrix(**inputs)
    (dynamic,) = rope.expand_composite_matrix(**inputs, sea_states=[SEA_STATES[0]])
    wave = dynamic["environment"]["wave"]
    label = f"{base['case_id']}-hs{wave['hs_m']:g}-tp{wave['tp_s']:g}"
    assert dynamic["case_id"] == _case_id(label, wave)


def test_single_rope_refuses_invalid_wave_fields_before_building_ids():
    for wave in (None, dict(SEA_STATES[0], theory="unknown"), dict(SEA_STATES[0], theory=False)):
        with pytest.raises((TypeError, ValueError)):
            _wave_cases(wave)
    for field in ("hs_m", "tp_s", "heading_deg", "tz_s", "gamma"):
        for bad in (False, np.bool_(True), np.ma.masked, math.nan, None, 1j, "bad",
                    np.timedelta64(1, "s"), np.datetime64("2026-01-01")):
            with pytest.raises((TypeError, ValueError), match=field):
                _wave_cases({**SEA_STATES[0], field: bad})


def test_signed_zero_does_not_create_a_second_wave_case():
    wave = dict(SEA_STATES[0], hs_m=np.int32(0), heading_deg=np.int32(90))
    with pytest.raises(ValueError, match="duplicate"):
        _wave_cases(wave, dict(wave, hs_m=-0.0))


@pytest.mark.parametrize("theory,height,period,seconds", [
    ("airy", "height_m", "period_s", 8),
    ("jonswap", "hs_m", "tz_s", 6),
])
def test_export_uses_the_wave_period_supplied(theory, height, period, seconds):
    case = _wave_matrix(None)[0]
    case["load_case"]["type"] = "dynamic"
    wave = {"theory": theory, height: np.int32(2), period: np.int32(seconds),
            "heading_deg": np.int32(90)}
    case["environment"]["wave"] = wave
    train = rope.to_orcaflex(case).environment.waves.trains[0]
    assert (train.height, train.direction) == (2, 90)
    assert (train.period, train.tp, train.tz) == (
        wave.get("period_s"), None, wave.get("tz_s"))
    for field in (height, period, "heading_deg"):
        case["environment"]["wave"] = {k: v for k, v in wave.items() if k != field}
        with pytest.raises((ValueError, TypeError), match=field):
            rope.to_orcaflex(case)
        for bad in (True, np.bool_(False), np.ma.masked, math.nan, math.inf, None, 1j,
                    "bad", np.timedelta64(1, "s"), np.datetime64("2026-01-01")):
            case["environment"]["wave"] = {**wave, field: bad}
            with pytest.raises((ValueError, TypeError), match=field):
                rope.to_orcaflex(case)
    case["environment"]["wave"] = {**wave, period: 0}
    with pytest.raises(ValueError, match=period):
        rope.to_orcaflex(case)
