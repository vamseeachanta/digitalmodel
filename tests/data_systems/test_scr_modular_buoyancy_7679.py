"""Coated outer diameter and layout domain of ``scr_cases.modular_case`` (#7679 follow-up).

Comparator: the public Orcina A05 source models in
``docs/domains/orcaflex/examples/modular/A05`` (``05_line_types.yml``,
``03_environment.yml``; ft and lb, 1 ft = 0.3048 m and 1 lb = 0.45359237 kg
exact). Riser Pipe and Flowline are homogeneous pipes with
``CoatingThickness: 0.019685`` ft. OrcaFlex counts a coating's mass, weight and
displacement and raises the outer and drag diameters by twice the coating
thickness, while a General line type takes buoyancy and drag from its OD. The
writer's General line type therefore needs OD + 2 t_c as its outer diameter.

Hand values (te/m; buoyancy rho_w pi/4 D^2 with D the coated OD):

- semisub riser pipe: mass 0.13340907, D = (0.760416667 + 2 x 0.019685) ft
  = 0.243774976 m, rho_w 63.98866 lb/ft3 = 1.025 te/m3, buoyancy 0.04784009,
  submerged 0.08556898 (bare OD gave 0.09016297, +5.37 %);
- spar riser pipe: mass 0.09788652, D = (0.71875 + 2 x 0.019685) ft
  = 0.231074976 m, rho_w 64 lb/ft3 = 1.02518166 te/m3, submerged 0.05489364
  (bare OD gave 0.05924303, +7.92 %).
"""

from __future__ import annotations

import copy
import datetime as dt
import math
from fractions import Fraction
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.scr_cases import modular_case
from digitalmodel.parametrics.case_spec_examples import example_case
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec

ROOT = Path(__file__).resolve().parents[2]
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
FT, LB = 0.3048, 0.45359237
SOURCES = {"a05-semisub-flexjoint": "A05 Catenary with semisub",
           "a05-spar-flexjoint": "A05 Catenary with spar"}
EXAMPLE = "orcaflex_scr_a05_semisub_bare_pipe"


def _layout() -> dict:
    case = example_case(EXAMPLE)
    vessel = case["structure"]["vessel"]
    (line,) = case["structure"]["lines"]
    return {
        "vessel_name": vessel["name"], "vessel_type_name": vessel["type_name"],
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


def _source(row_id: str) -> tuple[dict, float]:
    inc = A05 / SOURCES[row_id] / "includes"
    types = yaml.safe_load((inc / "05_line_types.yml").read_text(encoding="utf-8"))["LineTypes"]
    env = yaml.safe_load((inc / "03_environment.yml").read_text(encoding="utf-8"))["Environment"]
    rho_w = env["Density"] * LB / FT**3 / 1000.0  # te/m3
    return {t["Name"]: t for t in types}, rho_w


@pytest.mark.parametrize("row_id", sorted(SOURCES))
@pytest.mark.parametrize("name, source_name", [("riser_pipe", "Riser Pipe"), ("flowline", "Flowline")])
def test_submerged_weight_counts_the_coating_displacement(row_id, name, source_name):
    types, rho_w = _source(row_id)
    src = types[source_name]
    od, bore, t_c = src["OD"] * FT, src["ID"] * FT, src["CoatingThickness"] * FT
    out = modular_case(row_id, layout=_layout())
    (lt,) = [t for t in out["line_types"] if t["name"] == name]
    submerged = lt["mass_per_length_te_m"] - rho_w * math.pi / 4.0 * lt["outer_diameter_m"]**2
    expected = lt["mass_per_length_te_m"] - rho_w * math.pi / 4.0 * (od + 2.0 * t_c)**2
    assert submerged == pytest.approx(expected, rel=1e-9)
    assert lt["outer_diameter_m"] == pytest.approx(od + 2.0 * t_c, rel=1e-9)
    assert lt["inner_diameter_m"] == pytest.approx(bore, rel=1e-9)
    assert lt["stress_od_m"] == pytest.approx(od, rel=1e-9)
    assert lt["stress_id_m"] == pytest.approx(bore, rel=1e-9)
    # EA and EI stay the steel section (E from the row).
    area = math.pi / 4.0 * (od**2 - bore**2)
    assert lt["axial_stiffness_kn"] == pytest.approx(
        lt["bending_stiffness_kn_m2"] * 16.0 * area / (math.pi * (od**4 - bore**4) / 4.0), rel=1e-9)


@pytest.mark.parametrize("row_id, mass, submerged", [
    ("a05-semisub-flexjoint", 0.13340907, 0.08556898),
    ("a05-spar-flexjoint", 0.09788652, 0.05489364),
])
def test_riser_pipe_submerged_weight_hand_values(row_id, mass, submerged):
    _, rho_w = _source(row_id)
    (lt,) = [t for t in modular_case(row_id, layout=_layout())["line_types"]
             if t["name"] == "riser_pipe"]
    assert lt["mass_per_length_te_m"] == pytest.approx(mass, rel=1e-7)
    assert lt["mass_per_length_te_m"] - rho_w * math.pi / 4.0 * lt["outer_diameter_m"]**2 == (
        pytest.approx(submerged, rel=1e-6))


def test_example_and_bridge_carry_the_coated_od_and_steel_stress_diameters():
    (ref,) = example_case(EXAMPLE)["line_types"]
    assert ref["outer_diameter_m"] == pytest.approx((0.760416666666667 + 2 * 0.019685) * FT, rel=1e-9)
    assert (ref["stress_od_m"], ref["stress_id_m"]) == (0.231775, 0.180975)
    spec = to_modular_spec(modular_case("a05-semisub-flexjoint", layout=_layout()))
    pipe = next(t for t in spec.riser.line_types if t.name == "riser_pipe")
    assert pipe.outer_diameter == pytest.approx(0.243774976, rel=1e-12)
    assert (pipe.stress_od, pipe.stress_id) == pytest.approx((0.231775, 0.180975), rel=1e-12)


# --- accepted input domain -------------------------------------------------

NOT_REAL = [True, False, np.bool_(True), np.ma.masked, float("nan"), float("inf"), -float("inf"),
            None, dt.timedelta(seconds=1), np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
            dt.datetime(2026, 1, 1), 1 + 0j, np.complex128(1), "1.0", "abc", [1.0]]
SCALARS = ["end_a_azimuth_deg", "end_b_azimuth_deg", "end_b_declination_deg", "segment_length_m",
           "added_mass_coefficient", "wave_heading_deg", "time_step_s"]
POSITIONS = ["vessel_position_m", "end_a_position_m", "end_b_position_m"]
BAD_POSITIONS = [None, float("nan"), "abc", [], [1.0, 2.0], [1.0, 2.0, 3.0, 4.0], [[1.0, 2.0, 3.0]],
                 [float("nan"), 0.0, 0.0], [0.0, 0.0, float("nan")], [0.0, float("inf"), 0.0],
                 [True, 0.0, 0.0], [np.bool_(False), 0.0, 0.0], [None, 0.0, 0.0],
                 [np.timedelta64(1, "s"), 0.0, 0.0], [np.datetime64("2026-01-01")] * 3,
                 [1j, 0.0, 0.0], ["1", "2", "3"], np.ma.array([1.0, 2.0, 3.0], mask=[0, 1, 0])]


def _refused(key, value):
    layout = copy.deepcopy(_layout())
    layout[key] = value
    with pytest.raises((TypeError, ValueError), match=key):
        modular_case("a05-semisub-flexjoint", layout=layout)


@pytest.mark.parametrize("key", SCALARS)
@pytest.mark.parametrize("value", NOT_REAL, ids=repr)
def test_scalar_layout_refuses_non_real_values(key, value):
    _refused(key, value)


@pytest.mark.parametrize("key", POSITIONS)
@pytest.mark.parametrize("value", BAD_POSITIONS, ids=repr)
def test_positions_refuse_non_finite_or_malformed_values(key, value):
    _refused(key, value)


@pytest.mark.parametrize("key", ["vessel_name", "vessel_type_name"])
@pytest.mark.parametrize("value", [None, "", "  ", 1, float("nan"), True, b"Semi"], ids=repr)
def test_names_must_be_non_blank_text(key, value):
    _refused(key, value)


@pytest.mark.parametrize("key, value", [
    ("end_a_azimuth_deg", 360.0), ("end_a_azimuth_deg", -0.0001),
    ("end_b_azimuth_deg", 360.0), ("end_b_declination_deg", 180.0001),
    ("end_b_declination_deg", -0.0001), ("segment_length_m", 0.0), ("segment_length_m", -0.0),
    ("time_step_s", 0.0), ("time_step_s", -0.1), ("added_mass_coefficient", -0.1),
])
def test_values_outside_their_range_are_refused(key, value):
    _refused(key, value)


def test_layout_must_be_a_dict():
    with pytest.raises(TypeError, match="layout"):
        modular_case("a05-semisub-flexjoint", layout=list(_layout().items()))


def test_numpy_and_exact_numbers_are_accepted_and_written_as_float():
    layout = _layout()
    ref = modular_case("a05-semisub-flexjoint", layout=layout)
    layout.update(segment_length_m=np.int64(15), time_step_s=Fraction(1, 10),
                  end_a_azimuth_deg=np.int32(0), end_b_declination_deg=np.float32(90.0),
                  added_mass_coefficient=np.int64(1), wave_heading_deg=np.float64(180.0),
                  end_b_position_m=np.array(layout["end_b_position_m"]),
                  vessel_position_m=tuple(np.float64(x) for x in layout["vessel_position_m"]))
    out = modular_case("a05-semisub-flexjoint", layout=layout)
    assert out["analysis"]["time_step_s"] == 0.1 and type(out["analysis"]["time_step_s"]) is float
    sections = out["structure"]["lines"][0]["sections"]
    assert all(type(s["segment_length_m"]) is float for s in sections[1:])
    assert (out["structure"]["lines"][0]["end_b"]["position_m"]
            == ref["structure"]["lines"][0]["end_b"]["position_m"])
    assert out["structure"]["lines"][0]["end_b"]["declination_deg"] == 90.0
    assert all(type(x) is float for x in out["structure"]["vessel"]["position_m"])
    assert to_modular_spec(out).metadata.structure == "riser"


def test_boundaries_inside_the_domain_are_accepted():
    layout = _layout()
    layout.update(end_a_azimuth_deg=0, end_b_azimuth_deg=359.9, end_b_declination_deg=180,
                  added_mass_coefficient=0, wave_heading_deg=-360.0)
    out = modular_case("a05-semisub-flexjoint", layout=layout)
    assert out["structure"]["lines"][0]["end_b"]["declination_deg"] == 180.0
