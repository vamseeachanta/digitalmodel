"""Data-center fire-protection water demand screen (#8046).

Published values asserted here:
* NFPA 13-2019 design points and Table 19.3.3.1.2 hose allowance and duration,
  as reproduced in NFSA TechNotes #432 (28 Jan 2020) and a NICET study guide.
* UFC 3-600-01 (8 Aug 2016, Change 6, 6 May 2021) Tables 9-3 and 9-4.
* Tank-sizing worked example (OH2, 321.5 gpm sprinklers + 250 gpm hose,
  90 min): 51,435 gal with hose from the tank, 28,935 gal without
  (MeyerFire, "Tank sizing: where to add hose allowance").
* Exam-guide example: OH2, 350 gpm + 250 gpm hose, 60 min = 36,000 gal.
"""

import math

import pytest

from digitalmodel.thermal.fire_water_demand_screen import (
    fire_water_demand_screen,
    hazen_williams_psi_per_ft,
)


def test_nfpa13_ordinary_group1_design_point_flow_hose_duration_tank():
    r = fire_water_demand_screen("ordinary_1")
    assert r["density_gpm_ft2"] == pytest.approx(0.15)
    assert r["design_area_ft2"] == pytest.approx(1500.0)
    assert r["sprinkler_flow_gpm"] == pytest.approx(225.0)
    assert r["hose_allowance_gpm"] == pytest.approx(250.0)
    assert r["total_flow_gpm"] == pytest.approx(475.0)
    # Unsupervised: the upper duration of the 60-90 min range applies.
    assert r["duration_min"] == pytest.approx(90.0)
    assert r["tank_volume_gal"] == pytest.approx(42750.0)


def test_nfpa13_supervised_takes_lower_duration():
    r = fire_water_demand_screen("ordinary_1", supervised_monitored=True)
    assert r["duration_min"] == pytest.approx(60.0)
    assert r["tank_volume_gal"] == pytest.approx(28500.0)


@pytest.mark.parametrize(
    "hazard, density, area, hose, duration_hi",
    [
        ("light", 0.10, 1500.0, 100.0, 30.0),
        ("ordinary_2", 0.20, 1500.0, 250.0, 90.0),
        ("extra_1", 0.30, 2500.0, 500.0, 120.0),
        ("extra_2", 0.40, 2500.0, 500.0, 120.0),
    ],
)
def test_nfpa13_design_points(hazard, density, area, hose, duration_hi):
    r = fire_water_demand_screen(hazard)
    assert r["density_gpm_ft2"] == pytest.approx(density)
    assert r["design_area_ft2"] == pytest.approx(area)
    assert r["hose_allowance_gpm"] == pytest.approx(hose)
    assert r["duration_min"] == pytest.approx(duration_hi)


def test_extra_hazard_group2_point_is_marked_assumed():
    r = fire_water_demand_screen("extra_2")
    assert r["value_status"]["density_area"].startswith("assumed")
    assert fire_water_demand_screen("ordinary_1")["value_status"]["density_area"].startswith(
        "confirmed")


def test_published_tank_example_hose_from_tank_or_not():
    with_hose = fire_water_demand_screen("ordinary_2", sprinkler_flow_gpm=321.5)
    assert with_hose["tank_volume_gal"] == pytest.approx(51435.0)
    sprinklers_only = fire_water_demand_screen(
        "ordinary_2", sprinkler_flow_gpm=321.5, hose_from_tank=False)
    assert sprinklers_only["tank_volume_gal"] == pytest.approx(28935.0)


def test_exam_guide_volume_example():
    r = fire_water_demand_screen("ordinary_2", sprinkler_flow_gpm=350.0,
                                 supervised_monitored=True)
    assert r["total_flow_gpm"] == pytest.approx(600.0)
    assert r["tank_volume_gal"] == pytest.approx(36000.0)


def test_ufc_table_9_3_and_9_4_ordinary_wet_and_dry():
    wet = fire_water_demand_screen("ordinary_1", criteria="ufc_3_600_01", ceiling_height_ft=20.0)
    assert wet["density_gpm_ft2"] == pytest.approx(0.2)
    assert wet["design_area_ft2"] == pytest.approx(2500.0)
    assert wet["sprinkler_flow_gpm"] == pytest.approx(500.0)
    assert wet["hose_allowance_gpm"] == pytest.approx(250.0)
    assert wet["duration_min"] == pytest.approx(60.0)
    assert wet["tank_volume_gal"] == pytest.approx(45000.0)
    dry = fire_water_demand_screen("ordinary_2", criteria="ufc_3_600_01",
                                   ceiling_height_ft=20.0, system_type="dry")
    assert dry["design_area_ft2"] == pytest.approx(3500.0)
    assert dry["sprinkler_flow_gpm"] == pytest.approx(700.0)


def test_ufc_extra_hazard_high_ceiling_and_preaction_mapping():
    r = fire_water_demand_screen("extra_1", criteria="ufc_3_600_01", ceiling_height_ft=50.0)
    assert r["sprinkler_flow_gpm"] == pytest.approx(1500.0)  # 0.5 x 3000
    assert r["hose_allowance_gpm"] == pytest.approx(500.0)
    assert r["duration_min"] == pytest.approx(90.0)
    # Single-interlock preaction uses the wet row, double-interlock the dry row.
    single = fire_water_demand_screen("light", criteria="ufc_3_600_01", ceiling_height_ft=35.0,
                                      system_type="preaction_single")
    double = fire_water_demand_screen("light", criteria="ufc_3_600_01", ceiling_height_ft=35.0,
                                      system_type="preaction_double")
    assert single["design_area_ft2"] == pytest.approx(2500.0)
    assert double["design_area_ft2"] == pytest.approx(3500.0)


def test_ufc_ceiling_above_60_ft_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        fire_water_demand_screen("light", criteria="ufc_3_600_01", ceiling_height_ft=70.0)


def test_hazen_williams_matches_si_form():
    q_gpm, c, d_in = 500.0, 120.0, 6.065
    us = hazen_williams_psi_per_ft(q_gpm, c, d_in)
    # SI form h_f/L = 10.67 Q^1.852 / (C^1.852 d^4.8704), Q m3/s, d m; head m/m.
    q_si = q_gpm * 3.785411784e-3 / 60.0
    d_si = d_in * 0.0254
    head_m_per_m = 10.67 * q_si ** 1.852 / (c ** 1.852 * d_si ** 4.8704)
    psi_per_ft = head_m_per_m * 0.433  # water head, psi per ft of head
    assert us == pytest.approx(psi_per_ft, rel=0.02)


def test_base_of_riser_pressure_from_simple_path():
    path = {"length_ft": 200.0, "equivalent_length_ft": 50.0, "diameter_in": 4.026,
            "c_factor": 120.0, "elevation_ft": 30.0}
    r = fire_water_demand_screen("ordinary_1", sprinkler_k=5.6, sprinkler_coverage_ft2=130.0,
                                 path=path)
    end = (0.15 * 130.0 / 5.6) ** 2
    assert r["end_sprinkler_pressure_psi"] == pytest.approx(end)  # 12.125 psi
    friction = hazen_williams_psi_per_ft(225.0, 120.0, 4.026) * 250.0
    assert r["friction_loss_psi"] == pytest.approx(friction)
    assert r["elevation_psi"] == pytest.approx(0.433 * 30.0)
    assert r["base_of_riser_pressure_psi"] == pytest.approx(end + friction + 0.433 * 30.0)


@pytest.mark.parametrize("field", ["supervised_monitored", "hose_from_tank"])
@pytest.mark.parametrize("value", ["false", math.nan, None, 0, 1])
def test_tank_reductions_require_boolean_flags(field, value):
    with pytest.raises(ValueError, match=field):
        fire_water_demand_screen("ordinary_1", **{field: value})


@pytest.mark.parametrize("missing", ["equivalent_length_ft", "elevation_ft"])
def test_path_needs_explicit_fitting_length_and_rise(missing):
    path = dict(length_ft=200, diameter_in=4.026, c_factor=120,
                equivalent_length_ft=0, elevation_ft=0)
    head = dict(sprinkler_k=5.6, sprinkler_coverage_ft2=130)
    r = fire_water_demand_screen("ordinary_1", path=path, **head)
    assert r["base_of_riser_pressure_psi"] == pytest.approx((19.5 / 5.6)**2 + 200 * 0.0163853)
    del path[missing]
    with pytest.raises(ValueError, match=missing):
        fire_water_demand_screen("ordinary_1", path=path, **head)


def test_full_path_flow_bounds_only_friction_at_fixed_inputs():
    path = dict(length_ft=540, diameter_in=4.026, c_factor=120,
                equivalent_length_ft=0, elevation_ft=0)
    r = fire_water_demand_screen("ordinary_1", path=path, sprinkler_k=5.6,
                                 sprinkler_coverage_ft2=124)
    # 13 heads at 18.6 gpm need 241.8 gpm through the first 500 ft alone.
    feed_loss = 500 * 4.52 * 241.8**1.85 / (120**1.85 * 4.026**4.87)
    assert r["base_of_riser_pressure_psi"] < (18.6 / 5.6)**2 + feed_loss
    assert any("friction only" in w and "flow, bore and C" in w for w in r["warnings"])


def test_deluge_needs_simultaneous_flow():
    with pytest.raises(ValueError, match="sprinkler_flow_gpm"):
        fire_water_demand_screen("ordinary_1", system_type="deluge")
    r = fire_water_demand_screen("ordinary_1", system_type="deluge",
                                 sprinkler_flow_gpm=20 * 100 * 0.15)
    assert r["tank_volume_gal"] == (300 + 250) * 90


def test_hydraulic_flow_must_supply_at_least_the_remote_head():
    head = dict(sprinkler_k=5.6, sprinkler_coverage_ft2=130)
    with pytest.raises(ValueError, match="sprinkler_flow_gpm"):
        fire_water_demand_screen("ordinary_1", sprinkler_flow_gpm=15, **head)
    # One remote head needs 0.15 x 130 = 19.5 gpm, but the design area needs
    # 0.15 x 1500 = 225 gpm, so a 19.5 gpm system flow is refused too.
    with pytest.raises(ValueError, match="sprinkler_flow_gpm"):
        fire_water_demand_screen("ordinary_1", sprinkler_flow_gpm=19.5, **head)
    r = fire_water_demand_screen("ordinary_1", sprinkler_flow_gpm=225, **head)
    assert r["tank_volume_gal"] == (225 + 250) * 90


@pytest.mark.parametrize("system", ["dry", "preaction_double"])
def test_adjusted_area_inherits_assumed_factor(system):
    r = fire_water_demand_screen("ordinary_1", system_type=system)
    assert r["design_area_ft2"] == 1950
    assert r["value_status"]["density_area"].startswith("assumed")


def test_single_source_ufc_values_and_external_requirements_are_unverified():
    r = fire_water_demand_screen("ordinary_1", criteria="ufc_3_600_01", ceiling_height_ft=30)
    assert r["tank_volume_gal"] == (500 + 250) * 60
    for key in ("density_area", "hose_duration"):
        assert r["value_status"][key].startswith("assumed")
    assert all("not established" in item for item in r["requirements_set_elsewhere"])


def test_data_center_flags_and_references():
    r = fire_water_demand_screen("ordinary_1")
    text = " ".join(r["requirements_set_elsewhere"])
    assert "NFPA 75" in text and "NFPA 76" in text and "insurer" in text
    assert r["tool"] == "fire_water_demand_screen"
    assert any("TechNotes" in ref for ref in r["references"])
    assert math.isclose(r["tank_volume_m3"], r["tank_volume_gal"] * 3.785411784e-3)


@pytest.mark.parametrize("kwargs", [
    {"hazard_class": "storage"},
    {"hazard_class": "light", "criteria": "nfpa_99"},
    {"hazard_class": "light", "sprinkler_flow_gpm": -1.0},
    {"hazard_class": "light", "sprinkler_flow_gpm": True},
    {"hazard_class": "light", "system_type": "foam"},
    {"hazard_class": "light", "sprinkler_k": 5.6},
])
def test_bad_inputs_raise(kwargs):
    with pytest.raises(ValueError):
        fire_water_demand_screen(**kwargs)
