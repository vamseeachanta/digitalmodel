"""Tool-joint torque of the landing-string screen against the sheet values (#7294).

Comparators are the DP-6.625-04 and DP-6.625-05 sheet numbers written here
by hand (lbf-ft, converted with the exact lbf and ft factors); the code under
test is not used to build them. The torque and loads are assumed example inputs.
"""

import pytest

from digitalmodel.riser_database import landing_string_joints as lsj

LBF_FT = 4.4482216152605 * 0.3048  # N m per lbf-ft
SRC = "assumed example inputs for the test"
INPUTS = {"payload_n": 1.0e6, "overpull_n": 0.0, "inside_fluid_density_kg_m3": 1025.0,
          "outside_fluid_density_kg_m3": 1025.0, "surface_pressure_pa": 0.0,
          "gravity_m_s2": 9.80665, "youngs_modulus_pa": 2.07e11, "allowable_ratio": 0.9,
          "source": SRC}


def _ids():
    rows = {r["spec_no"]: r["id"] for r in lsj.load_joints()}
    return rows["DP-6.625-04"], rows["DP-6.625-05"]


def test_tool_joint_torque_against_the_sheet_make_up_and_torsional_yield():
    a, b = _ids()
    torque = 40000.0 * LBF_FT
    result = lsj.tension_screen([(a, 100), (b, 100)], surface_torque_n_m=torque, **INPUTS)
    top, low = result["sections"]
    # DP-6.625-04: make-up torque max 65,500 lbf-ft, tool-joint torsional yield 109,000 lbf-ft.
    assert top["make_up_torque_max_n_m"] == pytest.approx(65500.0 * LBF_FT, rel=1e-12)
    assert top["make_up_torque_utilisation"] == pytest.approx(40000.0 / 65500.0, rel=1e-12)
    assert top["tool_joint_torsion_utilisation"] == pytest.approx(
        40000.0 / (0.9 * 109000.0), rel=1e-12)
    # DP-6.625-05: 58,560 and 97,200 lbf-ft.
    assert low["make_up_torque_utilisation"] == pytest.approx(40000.0 / 58560.0, rel=1e-12)
    assert low["tool_joint_torsion_utilisation"] == pytest.approx(
        40000.0 / (0.9 * 97200.0), rel=1e-12)
    assert result["governing_torque"]["section"] == b


def test_counter_torque_is_screened_by_its_size():
    a, _ = _ids()
    result = lsj.tension_screen([(a, 50)], surface_torque_n_m=-30000.0 * LBF_FT, **INPUTS)
    assert result["sections"][0]["make_up_torque_utilisation"] == pytest.approx(
        30000.0 / 65500.0, rel=1e-12)


@pytest.mark.parametrize("index, make_up, torsion", [(0, 65200, 108800), (1, 58300, 97200)])
def test_premium_torque_uses_published_connection_limits(index, make_up, torsion):
    # DP-6.625-04 and -05, page 1, Connection Data, Premium column (lbf-ft).
    joint = _ids()[index]
    result = lsj.tension_screen([(joint, 50)], condition="premium",
                                surface_torque_n_m=60000 * LBF_FT, **INPUTS)
    sec = result["sections"][0]
    assert sec["make_up_torque_utilisation"] == pytest.approx(60000 / make_up)
    assert sec["tool_joint_torsion_utilisation"] == pytest.approx(60000 / (0.9 * torsion))
    assert result["governing_torque"]["utilisation"] == pytest.approx(60000 / make_up)
    assert "premium" in result["torque_criterion"].lower()


def test_tool_joint_torque_stays_out_of_the_tension_governing_case():
    a, _ = _ids()
    result = lsj.tension_screen([(a, 50)], surface_torque_n_m=60000.0 * LBF_FT, **INPUTS)
    keys = ("tube_utilisation", "tool_joint_utilisation", "combined_utilisation")
    sec = result["sections"][0]
    assert result["governing"]["utilisation"] == pytest.approx(max(sec[k] for k in keys))
    assert "make-up torque" in result["torque_criterion"]
