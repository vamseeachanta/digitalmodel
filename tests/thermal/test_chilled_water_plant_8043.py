"""Issue #8043: chilled-water plant hand checks and published evaporator flows.

Water properties use NIST Chemistry WebBook SRD 69, isobar 0.101325 MPa.
Inputs outside the EnergyPlus rows below are assumed.
"""

import datetime
import math

import numpy as np

import pytest

from digitalmodel.thermal.chilled_water_plant import (
    NIST_WATER_ISOBAR_0101325_MPA,
    chilled_water_plant_screen,
    plant_count,
    select_bore,
    water_properties,
)

GPM_M3_S = 3.785411784e-3 / 60.0  # one US gallon per minute (exact gallon)

BASE = {
    "it_load_kw": 900.0,
    "non_it_load_kw": 100.0,
    "supply_c": 7.0,
    "return_c": 13.0,
    "chiller_capacity_kw": 350.0,
    "redundancy": "N+1",
    "pump_capacity_m3_s": 0.025,
    "velocity_limit_m_s": 2.0,
    "candidate_bores_m": [0.15, 0.2, 0.25],
    "main": {"length_m": 200.0, "friction_factor": 0.02, "minor_loss_k": 10.0},
    "fixed_head_m": 15.0,
    "pump_efficiency": 0.75,
}


def test_nist_rows_are_returned_at_the_tabulated_temperature():
    # NIST WebBook water, 0.101325 MPa, 10 C: 999.702 kg/m3, 4.19516 J/(g K), 1.30590e-3 Pa s.
    w = water_properties(10.0)
    assert w["density_kg_m3"] == 999.702
    assert w["cp_j_kgk"] == pytest.approx(4195.16, rel=1e-12)
    assert w["dynamic_viscosity_pa_s"] == 1.30590e-3
    assert w["kinematic_viscosity_m2_s"] == pytest.approx(1.30590e-3 / 999.702, rel=1e-12)
    assert len(NIST_WATER_ISOBAR_0101325_MPA) == 11


def test_properties_between_rows_are_linear():
    # Halfway between 7 C (999.904) and 8 C (999.851).
    assert water_properties(7.5)["density_kg_m3"] == pytest.approx(999.8775, rel=1e-12)


def test_properties_outside_the_table_are_refused():
    with pytest.raises(ValueError, match="5 to 15"):
        water_properties(16.0)


def test_hand_plant_count():
    # 1000 kW on 350 kW units: ceil(2.857) = 3; N+1 installs 4 (1400 kW),
    # 400 kW spare, 50 kW spare with one unit out; 2N installs 6.
    n1 = plant_count(1000.0, 350.0, "N+1")
    assert (n1["required"], n1["installed"]) == (3, 4)
    assert n1["spare_capacity"] == pytest.approx(400.0, rel=1e-12)
    assert n1["spare_capacity_one_unit_out"] == pytest.approx(50.0, rel=1e-12)
    assert plant_count(1000.0, 350.0, "2N")["installed"] == 6
    assert plant_count(1000.0, 350.0, "N")["installed"] == 3
    # An exact multiple needs no extra unit: 1050 / 350 = 3.
    assert plant_count(1050.0, 350.0, "N")["required"] == 3


def test_hand_bore_selection():
    q = 0.04
    pick = select_bore(q, [0.25, 0.15, 0.2], 2.0)
    # v = 4 Q / (pi D^2): 2.264 m/s at 0.15 m (over), 1.273 m/s at 0.2 m.
    assert pick["bore_m"] == 0.2
    assert pick["velocity_m_s"] == pytest.approx(4 * q / (math.pi * 0.04), rel=1e-12)
    none = select_bore(1.0, [0.15, 0.2], 2.0)
    assert none["status"] == "not established"


def test_hand_screen():
    r = chilled_water_plant_screen(**BASE)
    assert r["tool"] == "chilled_water_plant_screen"
    rho, cp = 999.702, 4195.16  # NIST at the 10 C mean of 7 and 13 C
    m = 1.0e6 / (cp * 6.0)
    q = m / rho
    assert r["flow"]["mass_flow_kg_s"] == pytest.approx(m, rel=1e-12)
    assert r["flow"]["volume_flow_l_s"] == pytest.approx(1000 * q, rel=1e-12)
    assert r["flow"]["volume_flow_gpm"] == pytest.approx(q / GPM_M3_S, rel=1e-12)
    assert r["flow"]["volume_flow_l_s"] == pytest.approx(39.740, abs=5e-4)
    assert r["chillers"]["installed"] == 4
    # Pumps: ceil(0.039740 / 0.025) = 2 running, N+1 installs 3.
    assert (r["pumps"]["required"], r["pumps"]["installed"]) == (2, 3)
    assert r["main"]["bore_m"] == 0.2
    v = q / (math.pi * 0.2 ** 2 / 4)
    head_loss = (0.02 * 200 / 0.2 + 10) * v * v / (2 * 9.80665)
    assert r["main"]["head_loss_m"] == pytest.approx(head_loss, rel=1e-12)
    head = head_loss + 15.0
    assert r["pump_head_m"] == pytest.approx(head, rel=1e-12)
    hydraulic = rho * 9.80665 * q * head
    assert r["pump_power"]["hydraulic_power_w"] == pytest.approx(hydraulic, rel=1e-12)
    assert r["pump_power"]["shaft_power_w"] == pytest.approx(hydraulic / 0.75, rel=1e-12)
    assert r["warnings"] == []


def test_colebrook_main_matches_the_reused_helper():
    from digitalmodel.process_piping.hydraulics import Pipe, pipe_head_loss
    from digitalmodel.water_pipelines.rising_main import Fluid

    main = {"length_m": 200.0, "roughness_m": 4.6e-5, "minor_loss_k": 10.0}
    r = chilled_water_plant_screen(**dict(BASE, main=main))
    w = water_properties(10.0)
    ref = pipe_head_loss(Pipe("s", "r", 200.0, 0.2, 4.6e-5, 10.0),
                         r["flow"]["volume_flow_l_s"] / 1000,
                         fluid=Fluid(w["density_kg_m3"], math.nan, w["kinematic_viscosity_m2_s"]))
    assert r["main"]["head_loss_m"] == pytest.approx(ref.head_loss_m, rel=1e-12)
    assert r["main"]["friction_factor"] == pytest.approx(ref.friction_factor, rel=1e-12)


def test_branch_adds_its_loss_at_its_flow():
    branch = {"length_m": 50.0, "friction_factor": 0.025, "minor_loss_k": 5.0, "flow_fraction": 0.25}
    r = chilled_water_plant_screen(**dict(BASE, branch=branch))
    qb = r["flow"]["volume_flow_l_s"] / 1000 * 0.25
    db = r["branch"]["bore_m"]
    assert db == 0.15  # 0.00994 m3/s gives 0.562 m/s in the smallest bore
    vb = qb / (math.pi * db ** 2 / 4)
    hb = (0.025 * 50 / db + 5) * vb * vb / (2 * 9.80665)
    assert r["branch"]["head_loss_m"] == pytest.approx(hb, rel=1e-12)
    assert r["pump_head_m"] == pytest.approx(r["main"]["head_loss_m"] + hb + 15.0, rel=1e-12)


@pytest.mark.parametrize("leg", ["main", "branch"])
def test_each_leg_needs_explicit_minor_loss_k(leg):
    spec = {"length_m": 200.0, "friction_factor": 0.02}
    if leg == "branch":
        spec["flow_fraction"] = 0.25
    with pytest.raises(ValueError, match=f"{leg}.minor_loss_k"):
        chilled_water_plant_screen(**dict(BASE, **{leg: spec}))
    spec["minor_loss_k"] = 0.0
    result = chilled_water_plant_screen(**dict(BASE, **{leg: spec}))
    assert result[leg]["minor_head_m"] == 0.0
    if leg == "main":
        assert result["pump_head_m"] == pytest.approx(16.63169, abs=1e-5)


@pytest.mark.parametrize("basis, method, head", [
    ({"friction_factor": 0.02}, "fixed", 0.01337),
    ({"roughness_m": 0.0}, "Colebrook-White", 0.02880),
])
def test_transition_warning_and_references_identify_leg_method(basis, method, head):
    branch = dict(basis, flow_fraction=0.004, length_m=100.0, minor_loss_k=0.0)
    result = chilled_water_plant_screen(**dict(BASE, branch=branch, candidate_bores_m=[0.05, 0.2]))
    # Darcy-Weisbach at 0.080958 m/s, L/D = 2000, f = 0.02 or 0.04309.
    assert result["branch"]["head_loss_m"] == pytest.approx(head, abs=1e-5)
    warning, = result["warnings"]
    assert "branch" in warning and "transitional" in warning and method in warning
    assert any("branch" in ref and method in ref for ref in result["references"])
    assert any("main" in ref and "fixed" in ref for ref in result["references"])


def test_warnings_and_gaps():
    r = chilled_water_plant_screen(**dict(BASE, delta_t_range_k=(7.0, 9.0), candidate_bores_m=[0.1]))
    text = " ".join(r["warnings"])
    assert "delta T 6.000 K is outside the stated range 7.000 to 9.000 K" in text
    assert "no candidate bore" in text
    assert r["main"]["status"] == "not established"
    assert r["pump_head_m"] is None and r["pump_power"]["status"] == "not established"


@pytest.mark.parametrize("change, match", [
    ({"redundancy": "N+2"}, "redundancy"),
    ({"supply_c": 13.0, "return_c": 7.0}, "return_c"),
    ({"pump_efficiency": 1.5}, "efficiency"),
    ({"candidate_bores_m": 0.2}, "candidate_bores_m"),
    ({"main": {"length_m": 200.0}}, "main"),
    ({"chiller_capacity_kw": float("nan")}, "chiller_capacity_kw"),
])
def test_bad_inputs_are_value_error(change, match):
    with pytest.raises(ValueError, match=match):
        chilled_water_plant_screen(**dict(BASE, **change))


# Review findings on #8049: each loop endpoint must lie on the NIST rows, and a
# null friction basis must not fall back to a smooth pipe.
@pytest.mark.parametrize("supply, ret", [(-10.0, 30.0), (4.0, 12.0), (8.0, 16.0)])
def test_each_endpoint_must_be_within_the_nist_rows(supply, ret):
    # -10 and 30 C average to 10 C, which the mean-only check let through.
    with pytest.raises(ValueError, match="5 to 15"):
        chilled_water_plant_screen(**dict(BASE, supply_c=supply, return_c=ret))


def test_endpoints_on_the_table_edges_are_accepted():
    supply, ret = 5.0, 15.0
    r = chilled_water_plant_screen(**dict(BASE, supply_c=supply, return_c=ret))
    assert r["flow"]["delta_t_k"] == pytest.approx(10.0, rel=1e-9)
    assert r["water"]["temperature_c"] == pytest.approx(10.0, rel=1e-9)
    assert water_properties(ret)["density_kg_m3"] == 999.103


@pytest.mark.parametrize("supply, ret", [
    (7.0, 15.001), (5.0, 3 * 0.1 * 50), (5 - 1e-12, 15.0), (5.0, 15 + 1e-12),
])
def test_just_outside_the_table_edge_is_refused(supply, ret):
    with pytest.raises(ValueError, match="5 to 15"):
        chilled_water_plant_screen(**dict(BASE, supply_c=supply, return_c=ret))


@pytest.mark.parametrize("leg", ["main", "branch"])
@pytest.mark.parametrize("key", ["friction_factor", "roughness_m"])
def test_null_friction_basis_is_refused(leg, key):
    spec = {"length_m": 50.0, key: None, "minor_loss_k": 1.0}
    if leg == "branch":
        change = {"branch": dict(spec, flow_fraction=0.5)}
    else:
        change = {"main": spec}
    with pytest.raises(ValueError, match=f"{leg}.{key}"):
        chilled_water_plant_screen(**dict(BASE, **change))


@pytest.mark.parametrize("field, value", [
    ("length_m", None), ("length_m", True), ("minor_loss_k", None), ("friction_factor", "0.02"),
])
def test_non_real_pipe_fields_are_type_error(field, value):
    with pytest.raises(TypeError, match=f"main.{field}"):
        chilled_water_plant_screen(**dict(BASE, main=dict(BASE["main"], **{field: value})))


@pytest.mark.parametrize("name", ["supply_c", "return_c", "it_load_kw", "non_it_load_kw",
                                  "chiller_capacity_kw", "pump_capacity_m3_s",
                                  "velocity_limit_m_s", "fixed_head_m", "pump_efficiency"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), None, 7 + 0j, "7", np.ma.masked,
                                 datetime.timedelta(seconds=7), datetime.datetime(2026, 1, 1)])
def test_non_real_scalars_are_type_error(name, bad):
    with pytest.raises(TypeError, match=name):
        chilled_water_plant_screen(**dict(BASE, **{name: bad}))


@pytest.mark.parametrize("supply, ret, limits", [
    (5.2, 11.2, (6, 9)),
    (6.7, 12.7, (6, 9)),
    (5.3, 11.3, (3, 6)),
])
def test_decimal_temperature_rise_on_inclusive_limit(supply, ret, limits):
    # Each pair differs by exactly 6 K in the stated decimal temperatures.
    r = chilled_water_plant_screen(**dict(BASE, supply_c=supply, return_c=ret,
                                          delta_t_range_k=limits))
    assert r["warnings"] == []


@pytest.mark.parametrize("it, other, rating, duty", [
    (100.0, 1.4, 33.8, 3),  # 101.4 kW = 3 x 33.8 kW
    (14.3, 14.4, 4.1, 7),  # 28.7 kW = 7 x 4.1 kW
])
def test_decimal_chiller_load_on_n_plus_one_boundary(it, other, rating, duty):
    r = chilled_water_plant_screen(**dict(BASE, it_load_kw=it, non_it_load_kw=other,
                                          chiller_capacity_kw=rating))
    c = r["chillers"]
    assert (c["required"], c["installed"]) == (duty, duty + 1)
    assert c["spare_capacity_one_unit_out"] == 0.0


def test_decimal_plant_capacity_at_exact_load():
    c = plant_count(1.05, 0.35, "N")
    assert (c["required"], c["installed"]) == (3, 3)
    assert c["installed_capacity"] == 1.05
    assert c["spare_capacity"] == 0.0


def test_plant_count_roundoff_cannot_hide_a_second_step_or_a_whole_unit():
    assert plant_count(1.05 + 2 * math.ulp(1.05), 0.35, "N")["required"] == 4
    assert plant_count(math.ulp(0.0), 1.0, "N")["required"] == 1
    assert plant_count(2**52 + 1, 1.0, "N")["required"] == 2**52 + 1


def test_small_shortfalls_require_more_capacity_and_a_larger_bore():
    # Three units leave a negative margin beyond arithmetic roundoff.
    assert plant_count(1050.0000001, 350.0, "N")["required"] == 4
    assert plant_count(1050.01, 350.0, "N")["required"] == 4
    # Flow just above the limit on the 0.2 m bore.
    q = 2.0 * math.pi * 0.2 ** 2 / 4.0 * (1 + 1e-12)
    assert select_bore(q, [0.15, 0.2, 0.25], 2.0)["bore_m"] == 0.25
    # The 6 K edge itself is included.
    r = chilled_water_plant_screen(**dict(BASE, supply_c=7.1, return_c=13.1, delta_t_range_k=(6.0, 9.0)))
    assert r["warnings"] == []


@pytest.mark.parametrize("change, error, match", [
    ({"delta_t_range_k": (9.0, 6.0)}, ValueError, "must not exceed"),
    ({"delta_t_range_k": (6.0, float("nan"))}, ValueError, r"delta_t_range_k\[1\]"),
    ({"branch": {"length_m": 50.0, "friction_factor": 0.02}}, TypeError, "flow_fraction"),
])
def test_range_and_branch_inputs_are_refused(change, error, match):
    with pytest.raises(error, match=match):
        chilled_water_plant_screen(**dict(BASE, **change))


# LBNL Buildings v12.0.0, Fluid.Chillers.Validation.AbsorptionIndirectSteam_EnergyPlus.
# https://github.com/lbl-srg/modelica-buildings/blob/v12.0.0/Buildings/Resources/Data/Fluid/Chillers/Validation/IndirectAbsorptionChiller/IndirectAbsorptionChiller.dat#L445-L456
# Columns 2-5 are cooling W, inlet (return) C, outlet (supply) C and kg/s.
# The publication checks evaporator mass flow only. See thermal/README.md
# for the assumed loop and the independent hand calculation.
@pytest.mark.parametrize(
    "watts, return_c, published, hand_mass, hand_l_s, bore, duty_pumps, head, shaft",
    [
        pytest.param(7908, 14.88, 0.2301, 0.22966782, 0.22975303, 0.015, 1, 7.64298, 22.9521, id="25800s"),
        pytest.param(6708, 11.09, 0.3620, 0.36159693, 0.36167215, 0.020, 2, 6.62178, 31.3082, id="26400s"),
    ],
)
def test_energyplus_evaporator_flow_and_assumed_loop(
    watts, return_c, published, hand_mass, hand_l_s, bore, duty_pumps, head, shaft
):
    result = chilled_water_plant_screen(
        it_load_kw=watts / 1000, supply_c=6.67, return_c=return_c,
        chiller_capacity_kw=10, redundancy="N+1", pump_capacity_m3_s=0.0003,
        velocity_limit_m_s=1.5, candidate_bores_m=[0.015, 0.020],
        main={"length_m": 20, "friction_factor": 0.02, "minor_loss_k": 4},
        fixed_head_m=5, pump_efficiency=0.75,
    )
    flow = result["flow"]
    # Assumed 0.3% comparison band allows for property and row precision differences.
    assert flow["mass_flow_kg_s"] == pytest.approx(published, rel=0.003)
    assert flow["mass_flow_kg_s"] == pytest.approx(hand_mass, abs=5e-9)
    assert flow["volume_flow_l_s"] == pytest.approx(hand_l_s, abs=5e-9)
    assert result["chillers"]["required"] == 1
    assert result["chillers"]["installed"] == 2
    assert result["main"]["bore_m"] == bore
    assert result["pumps"]["required"] == duty_pumps
    assert result["pumps"]["installed"] == duty_pumps + 1
    assert result["pump_head_m"] == pytest.approx(head, abs=5e-6)
    assert result["pump_power"]["shaft_power_w"] == pytest.approx(shaft, abs=5e-5)
    assert any("IndirectAbsorptionChiller.dat" in ref for ref in result["references"])
    assert any("plant counts" in gap for gap in result["not_established"])


def test_energyplus_previous_row_exceeds_water_range():
    # 25,740 s, line 445. A valid mean does not qualify a 15.30 C return.
    with pytest.raises(ValueError, match="return_c"):
        chilled_water_plant_screen(**dict(BASE, it_load_kw=7.988, non_it_load_kw=0,
                                          supply_c=6.67, return_c=15.30))


@pytest.mark.parametrize("bad", [False, 0, "", [], "invalid", math.nan])
def test_invalid_pump_redundancy_cannot_inherit_chiller_setting(bad):
    with pytest.raises(ValueError, match="pump_redundancy"):
        chilled_water_plant_screen(**dict(BASE, pump_redundancy=bad))


@pytest.mark.parametrize("bad", [None, True, "1", math.nan, math.inf, 0, -1])
def test_delta_t_limits_require_positive_numbers(bad):
    with pytest.raises((TypeError, ValueError), match="delta_t_range_k"):
        chilled_water_plant_screen(**dict(BASE, delta_t_range_k=(bad, 6)))


def test_undersized_main_cannot_establish_pump_duty():
    # A limit just below the hand velocity still rules out this bore.
    r = chilled_water_plant_screen(**dict(BASE, candidate_bores_m=[0.2],
                                          velocity_limit_m_s=1.264968721))
    assert r["main"]["status"] == "not established"
    assert r["pump_head_m"] is None
    assert r["pump_power"]["status"] == "not established"


def test_delta_t_just_below_the_stated_range_warns():
    r = chilled_water_plant_screen(**dict(BASE, delta_t_range_k=(6.000000001, 7)))
    assert any("outside" in warning and "6.000000001" in warning for warning in r["warnings"])


@pytest.mark.parametrize("change, match", [
    ({"candidate_bores_m": [1e-200]}, "candidate_bores_m"),
    ({"candidate_bores_m": [0.2, 1e200]}, "candidate_bores_m"),
    ({"candidate_bores_m": [1e200]}, "candidate_bores_m"),
    ({"chiller_capacity_kw": 1e-20}, "unit_capacity"),
    ({"chiller_capacity_kw": 1e-310}, "unit_capacity"),
    ({"pump_capacity_m3_s": 1e308}, "installed_capacity"),
])
def test_out_of_range_arithmetic_is_refused(change, match):
    with pytest.raises(ValueError, match=match):
        chilled_water_plant_screen(**dict(BASE, **change))
