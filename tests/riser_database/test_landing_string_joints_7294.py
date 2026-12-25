"""Landing-string joint catalogue and joint-by-joint tension screen (#7294).

Rows are the "New" and "Premium" columns of two public landing-string data
sheets (Odfjell Technology DP-6.625-04 and DP-6.625-05, 6-5/8 in TWDP, S-135).
The comparators below are closed forms written here with ``math`` only; they
do not import the code under test. Payload, overpull, fluids, gravity, modulus
and the allowable ratio are assumed example inputs, not sheet values.
"""

import json
import math
import shutil

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database import landing_string_joints as lsj

IN, LBF, LB, FT = 0.0254, 4.4482216152605, 0.45359237, 0.3048
G, RHO_S = 9.80665, 7850.0
SRC = "assumed example inputs for the test"
INPUTS = {"payload_n": 1.0e6, "overpull_n": 0.0, "inside_fluid_density_kg_m3": 1025.0,
          "outside_fluid_density_kg_m3": 1025.0, "surface_pressure_pa": 0.0,
          "gravity_m_s2": G, "youngs_modulus_pa": 2.07e11, "allowable_ratio": 0.9,
          "source": SRC}


@pytest.fixture(scope="module")
def rows():
    return {r["spec_no"]: r for r in lsj.load_joints()}


def test_sheet_values_are_held_as_read(rows):
    r4, r5 = rows["DP-6.625-04"], rows["DP-6.625-05"]
    assert (r4["tube_od_in"], r4["tube_id_in"], r4["tube_wall_in"]) == (6.625, 5.375, 0.625)
    assert r4["tube_tensile_yield_lbf"] == 1590400.0
    assert (r4["tool_joint_od_in"], r4["tool_joint_id_in"]) == (8.5, 4.25)
    assert r4["tool_joint_tensile_yield_lbf"] == 2077000.0
    assert (r5["tool_joint_od_in"], r5["tool_joint_id_in"]) == (8.25, 4.5)
    assert r5["tool_joint_tensile_yield_lbf"] == 1871200.0
    assert r4["premium"]["tube_tensile_yield_lbf"] == 1245800.0
    assert r4["citation"]["catalogue_number"] == "DP-6.625-04"
    assert all(t.startswith("not established: ") for t in r4["gaps"].values())


@pytest.mark.parametrize("spec", ["DP-6.625-04", "DP-6.625-05"])
def test_each_sheet_is_internally_consistent(rows, spec):
    r = rows[spec]
    # Tube area from OD and ID; wall from OD and ID.
    area = math.pi / 4 * (r["tube_od_in"] ** 2 - r["tube_id_in"] ** 2)
    assert area == pytest.approx(r["tube_area_in2"], abs=5e-4)
    assert (r["tube_od_in"] - r["tube_id_in"]) / 2 == pytest.approx(r["tube_wall_in"])
    # S-135: the tensile yield is 135 ksi times the tube area, new and premium.
    assert r["tube_tensile_yield_lbf"] / r["tube_area_in2"] == pytest.approx(135000.0, rel=1e-4)
    p = r["premium"]
    assert p["tube_tensile_yield_lbf"] / p["tube_area_in2"] == pytest.approx(135000.0, rel=1e-4)
    # Joint weight = adjusted weight x built-in length.
    assert r["adjusted_weight_lb_ft"] * r["built_in_length_ft"] == pytest.approx(
        r["joint_weight_lb"], rel=2e-3)
    # Closed-end displacement = capacity + open-end displacement.
    assert r["capacity_l_m"] + r["open_end_displacement_l_m"] == pytest.approx(
        r["closed_end_displacement_l_m"], abs=1e-9)
    # Steel volume per metre times a typical steel density is the adjusted weight.
    w_kg_m = r["adjusted_weight_lb_ft"] * LB / FT
    assert RHO_S * r["open_end_displacement_l_m"] / 1000 == pytest.approx(w_kg_m, rel=6e-3)


def test_equivalent_section_carries_the_sheet_weight_and_volumes(rows):
    eq = lsj.equivalent_section(rows["DP-6.625-04"])
    a_o = math.pi * eq["outer_diameter_m"] ** 2 / 4
    a_i = math.pi * eq["inner_diameter_m"] ** 2 / 4
    assert a_o == pytest.approx(23.31e-3, rel=1e-12)
    assert a_i == pytest.approx(14.07e-3, rel=1e-12)
    assert eq["steel_density_kg_m3"] * (a_o - a_i) == pytest.approx(48.6 * LB / FT, rel=1e-12)
    assert eq["joint_length_m"] == pytest.approx(31.89 * FT, rel=1e-12)


def _closed_form_hook(stack, inputs):
    # hook = payload + overpull + g sum n L_j (w_j/g + rho_i A_cap - rho_o A_closed)
    hook = inputs["payload_n"] + inputs["overpull_n"]
    data = {"DP-6.625-04": (48.6, 14.07, 23.31, 31.89), "DP-6.625-05": (49.7, 13.91, 23.35, 32.0)}
    for spec, count in stack:
        w, cap, ce, bil = data[spec]
        per_m = (w * LB / FT + inputs["inside_fluid_density_kg_m3"] * cap / 1000
                 - inputs["outside_fluid_density_kg_m3"] * ce / 1000)
        hook += inputs["gravity_m_s2"] * per_m * count * bil * FT
    return hook


def test_one_joint_type_hook_load_equals_the_closed_form(rows):
    stack = [("DP-6.625-04", 300)]
    result = lsj.tension_screen([(rows[s]["id"], n) for s, n in stack], **INPUTS)
    assert result["hook_load_n"] == pytest.approx(_closed_form_hook(stack, INPUTS), rel=1e-12)
    assert result["string_length_m"] == pytest.approx(300 * 31.89 * FT, rel=1e-12)


def test_two_joint_types_top_utilisation_against_the_sheet_yields(rows):
    stack = [("DP-6.625-04", 150), ("DP-6.625-05", 150)]
    result = lsj.tension_screen([(rows[s]["id"], n) for s, n in stack], **INPUTS)
    hook = _closed_form_hook(stack, INPUTS)
    assert result["hook_load_n"] == pytest.approx(hook, rel=1e-12)
    top = result["sections"][0]
    # Surface: no pressure, so the tube wall tension is the hook load.
    assert top["tube_wall_tension_top_n"] == pytest.approx(hook, rel=1e-12)
    assert top["tube_utilisation"] == pytest.approx(hook / (0.9 * 1590400.0 * LBF), rel=1e-12)
    assert top["tool_joint_utilisation"] == pytest.approx(hook / (0.9 * 2077000.0 * LBF), rel=1e-12)
    # Tube wall tension at the top of the lower type, by hand.
    below = _closed_form_hook([("DP-6.625-05", 150)], INPUTS)
    z = 150 * 31.89 * FT
    a_o, a_i = math.pi * (6.625 * IN) ** 2 / 4, math.pi * (5.375 * IN) ** 2 / 4
    wall = below - 1025.0 * G * z * a_o + 1025.0 * G * z * a_i
    second = result["sections"][1]
    assert second["depth_top_m"] == pytest.approx(z, rel=1e-12)
    assert second["tube_wall_tension_top_n"] == pytest.approx(wall, rel=1e-12)
    assert result["governing"]["section"] == top["joint_id"]
    assert result["governing"]["utilisation"] == pytest.approx(top["tube_utilisation"])


def test_premium_condition_uses_the_premium_yields(rows):
    rid = rows["DP-6.625-04"]["id"]
    new = lsj.tension_screen([(rid, 300)], **INPUTS)
    worn = lsj.tension_screen([(rid, 300)], condition="premium", **INPUTS)
    assert worn["hook_load_n"] == new["hook_load_n"]
    ratio = worn["sections"][0]["tube_utilisation"] / new["sections"][0]["tube_utilisation"]
    assert ratio == pytest.approx(1590400.0 / 1245800.0, rel=1e-12)
    assert "premium" in worn["criterion"]


def test_screen_names_what_it_does_not_establish(rows):
    result = lsj.tension_screen([(rows["DP-6.625-04"]["id"], 10)], **INPUTS)
    text = " ".join(result["not_established"])
    assert "slip crush" in text and "tool joint" in text
    assert result["axial_stretch_upper_bound_m"] > 0


@pytest.mark.parametrize("bad", [
    {"allowable_ratio": 0.0}, {"allowable_ratio": 1.5}, {"payload_n": -1.0},
    {"youngs_modulus_pa": float("nan")}, {"source": " "}, {"condition": "worn"},
])
def test_inputs_are_checked(rows, bad):
    with pytest.raises(ValueError):
        lsj.tension_screen([(rows["DP-6.625-04"]["id"], 10)], **(INPUTS | bad))


@pytest.mark.parametrize("stack", [[], [("odfjell-dp-6625-04-twdp-s135", 0)],
                                   [("no-such-joint", 5)]])
def test_stack_is_checked(stack):
    with pytest.raises((ValueError, KeyError)):
        lsj.tension_screen(stack, **INPUTS)


def test_loader_refuses_an_unreferenced_citation_and_a_bad_bore(tmp_path):
    for name in ("schema.json", "sources.yml", "data.json"):
        shutil.copy(lsj.DATABASE_DIR / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text())
    data["records"] = data["records"][:1]
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        lsj.load_joints(tmp_path)
    data = json.loads((lsj.DATABASE_DIR / "data.json").read_text())
    data["records"][0]["tube_id_in"] = 7.0
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        lsj.load_joints(tmp_path)


def test_joint_row_returns_one_row_by_id_and_refuses_an_unknown_id():
    row = lsj.joint_row("odfjell-dp-6625-05-twdp-s135")
    assert row["spec_no"] == "DP-6.625-05" and row["built_in_length_ft"] == 32.0
    with pytest.raises(KeyError):
        lsj.joint_row("no-such-joint")
