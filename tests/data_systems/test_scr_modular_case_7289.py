"""SCR catalogue row written as an OrcaFlex modular-generator case (#7289).

Comparator: the hand-written, cited example ``orcaflex_scr_a05_semisub_bare_pipe``
of ``data/case_spec_examples`` (public Orcina A05 "Catenary with semisub"
model). With the example's layout inputs (vessel and end positions, azimuths,
End B declination, segment length, added-mass coefficient, wave heading and
time step), the writer reproduces the example's line type, line, environment
and analysis from the catalogue row alone.
"""

from __future__ import annotations

import copy

import pytest

from digitalmodel.data_systems.scr_cases import LAYOUT_KEYS, modular_case
from digitalmodel.parametrics.case_spec_examples import example_case
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec

EXAMPLE = "orcaflex_scr_a05_semisub_bare_pipe"


def _layout_from_example() -> dict:
    case = example_case(EXAMPLE)
    vessel = case["structure"]["vessel"]
    (line,) = case["structure"]["lines"]
    return {
        "vessel_name": vessel["name"],
        "vessel_type_name": vessel["type_name"],
        "vessel_position_m": vessel["position_m"],
        "end_a_position_m": line["end_a"]["position_m"],
        "end_a_azimuth_deg": line["end_a"]["azimuth_deg"],
        "end_b_position_m": line["end_b"]["position_m"],
        "end_b_azimuth_deg": line["end_b"]["azimuth_deg"],
        "end_b_declination_deg": line["end_b"]["declination_deg"],
        "segment_length_m": line["sections"][0]["segment_length_m"],
        "added_mass_coefficient": case["line_types"][0]["added_mass_coefficient"],
        "wave_heading_deg": case["environment"]["wave"]["heading_deg"],
        "time_step_s": case["analysis"]["time_step_s"],
    }


def test_layout_keys_are_the_example_inputs():
    assert set(_layout_from_example()) == set(LAYOUT_KEYS)


def test_row_reproduces_the_cited_a05_example():
    ref = example_case(EXAMPLE)
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    # The cited example has no flex-joint section; the writer adds the row's
    # (test_scr_flex_joint_section_7289.py), the row's straked section
    # (test_scr_straked_section_7289.py) and the row's End B flowline
    # (test_scr_flowline_section_7289.py). The riser pipe matches the example.
    (flex, _, lt, _), (ref_lt,) = out["line_types"], ref["line_types"]
    assert flex["name"] == "flex_joint"
    for key in ("outer_diameter_m", "inner_diameter_m", "stress_od_m", "stress_id_m",
                "mass_per_length_te_m",
                "bending_stiffness_kn_m2", "axial_stiffness_kn"):
        assert lt[key] == pytest.approx(ref_lt[key], rel=1e-12), key
    for key in ("poisson_ratio", "added_mass_coefficient", "seabed_lateral_friction",
                "seabed_axial_friction"):
        assert lt[key] == ref_lt[key], key
    (line,), (ref_line,) = out["structure"]["lines"], ref["structure"]["lines"]
    # The cited example is pinned at End A; the writer adds the row's flex-joint
    # table (test_scr_modular_flex_joint_7289.py).
    end_a = dict(line["end_a"])
    assert end_a.pop("bending_stiffness_table") == "Flexjoint Stiffness"
    assert end_a == ref_line["end_a"]
    assert line["end_b"] == ref_line["end_b"]
    first, straked, rest, flowline = line["sections"]
    assert first["line_type"] == flex["name"]
    ref_section = ref_line["sections"][0]
    assert rest["line_type"] == lt["name"]
    assert rest["segment_length_m"] == ref_section["segment_length_m"]
    assert sum(s["length_m"] for s in line["sections"]) == pytest.approx(ref_section["length_m"], rel=1e-12)
    assert line["contents"]["density_te_m3"] == pytest.approx(0.272313877, rel=1e-12)
    assert line["contents"]["pressure_kpa"] == pytest.approx(41368.5438, rel=1e-12)
    assert out["structure"]["vessel"] == ref["structure"]["vessel"]
    # The example states no drag basis; the writer adds the row's kinematic
    # viscosity and Reynolds-number basis (test_scr_modular_drag_table_7289.py).
    env = dict(out["environment"])
    assert env.pop("kinematic_viscosity_m2_s") == pytest.approx(1.3935456e-6, rel=1e-12)
    assert env.pop("reynolds_number_calculation") == "Flow direction"
    assert env == ref["environment"]
    assert out["analysis"] == ref["analysis"]


def test_spot_values_in_orcaflex_units():
    # 9.125 in OD, 7.125 in ID, 6560 ft, 10610 ft (A05, catalogue in SI)
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    _, _, lt, _ = out["line_types"]
    # OD over the 0.019685 ft coating: 9.125 in + 2 x 0.23622 in = 9.59744 in
    assert lt["outer_diameter_m"] == pytest.approx(9.59744 * 0.0254, rel=1e-12)
    assert lt["stress_od_m"] == pytest.approx(9.125 * 0.0254, rel=1e-12)
    assert out["environment"]["water_depth_m"] == pytest.approx(6560 * 0.3048, rel=1e-12)
    sections = out["structure"]["lines"][0]["sections"]
    first, straked, rest, flowline = sections
    assert first["length_m"] == pytest.approx(9 * 0.3048, rel=1e-12)
    assert straked["length_m"] == pytest.approx(4001 * 0.3048, rel=1e-12)
    assert flowline["length_m"] == pytest.approx(1400 * 0.3048, rel=1e-12)
    assert sum(s["length_m"] for s in sections) == pytest.approx(10610 * 0.3048, rel=1e-12)
    assert out["environment"]["seabed"]["normal_stiffness_kn_m_m2"] == pytest.approx(5000.0)


def test_spar_row_bridges_to_a_modular_spec():
    layout = _layout_from_example()
    out = modular_case("a05-spar-flexjoint", layout=layout)
    assert out["structure"]["lines"][0]["end_a"]["declination_deg"] == 172.0
    assert out["environment"]["water_depth_m"] == pytest.approx(1798.32)
    assert [t["poisson_ratio"] for t in out["line_types"]] == [0.293] * 4
    spec = to_modular_spec(out)
    assert sum(s.length for s in spec.riser.lines[0].sections) == pytest.approx(2990.088)


def test_every_case_is_flagged_as_bare_pipe():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    assert out["basis"]["status"] == "synthetic"
    assert "flex-joint table" in out["basis"]["statement"]
    assert any("current is not carried" in gap for gap in out["not_established"])


def test_tapered_stress_joint_row_is_refused():
    with pytest.raises(ValueError, match="not established"):
        modular_case("a05-semisub-tsj", layout=_layout_from_example())


@pytest.mark.parametrize("change", ["missing", "unknown"])
def test_layout_must_name_every_key_and_no_other(change):
    layout = copy.deepcopy(_layout_from_example())
    if change == "missing":
        del layout["segment_length_m"]
    else:
        layout["drag_coefficient"] = 1.2
    with pytest.raises(ValueError, match="layout"):
        modular_case("a05-semisub-flexjoint", layout=layout)


def test_segment_length_must_be_positive():
    layout = _layout_from_example()
    layout["segment_length_m"] = 0.0
    with pytest.raises(ValueError, match="segment_length_m"):
        modular_case("a05-semisub-flexjoint", layout=layout)
