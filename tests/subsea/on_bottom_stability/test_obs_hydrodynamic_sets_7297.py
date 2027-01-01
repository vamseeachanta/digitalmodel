"""On-bottom stability hydrodynamic input sets by region and water depth (#7297, slice 3).

Spot values are the cited rows of ``data/regional_metocean``: API Bulletin
2INT-MET (May 2007) Table 4.5.1-1A, Western Gulf of Mexico, 100-year
independent extremes (Hs 13.1 m, Tp 15.1 s, surface current 2.0 m/s), and
the Hywind Buchan Deep Metocean Design Basis RE2014-002 Rev 2 Table 3.8,
100-year Hs 13.8 m with associated mean Tp 16.5 s (basis ``assumed``).
"""

from datetime import datetime

import numpy as np
import pytest

from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
    hydrodynamic_input_sets,
)

PIPES = [{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def _one(sets, set_id):
    return next(s for s in sets if s["set_id"] == set_id)


def test_gulf_of_mexico_values_match_table_4_5_1_1a():
    sets = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                   water_depths_m=[1500])
    assert len(sets) == 1
    s = sets[0]
    assert s["set_id"] == "gom_west-rp100-wd1500"
    assert s["water_depth_m"] == 1500.0
    assert s["hs_m"]["value"] == 13.1
    assert s["tp_s"]["value"] == 15.1
    assert s["tp_s"]["key"] == "tp_s"
    assert s["combination"] == "independent extremes"
    assert s["surface_current_m_s"]["value"] == 2.0
    assert s["hs_m"]["locator"] == "Table 4.5.1-1A"
    assert s["hs_m"]["basis_status"] == "cited"
    assert s["status"] == "incomplete"


def test_shallow_gulf_depth_keeps_the_wave_gate():
    s = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                water_depths_m=[200])[0]
    assert s["hs_m"]["value"] == NOT_ESTABLISHED
    assert "1000" in s["hs_m"]["reason"]
    assert s["tp_s"]["value"] == NOT_ESTABLISHED
    # Currents are listed from 150 m in the same table.
    assert s["surface_current_m_s"]["value"] == 2.0


def test_north_sea_uses_the_associated_mean_period_and_keeps_its_basis():
    s = hydrodynamic_input_sets(["north_sea_buchan_deep"], return_periods_years=[100],
                                water_depths_m=[120])[0]
    assert s["hs_m"]["value"] == 13.8
    assert s["tp_s"]["value"] == 16.5
    assert s["tp_s"]["key"] == "tp_associated_mean_s"
    assert s["combination"] == "extreme Hs with associated mean Tp"
    assert s["hs_m"]["basis_status"].startswith("assumed")
    assert s["surface_current_m_s"]["value"] == NOT_ESTABLISHED


def test_near_bed_current_is_a_named_gap_and_seabed_velocity_keeps_its_limitation():
    s = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                water_depths_m=[1500])[0]
    assert s["near_bed_current_m_s"]["value"] == NOT_ESTABLISHED
    assert s["near_bed_current_m_s"]["reason"]
    # Computed since #7297 slice 9 (see test_seabed_wave_velocity_7297.py); the
    # reason now states why the value is still a gap of the case.
    assert "F109 Sec. 3.4.3" in s["seabed_wave_velocity_m_s"]["reason"]


def test_matrix_count_is_regions_x_periods_x_depths():
    sets = hydrodynamic_input_sets(["gom_west", "gom_west_central"],
                                   return_periods_years=[10, 100, 1000],
                                   water_depths_m=[1000, 2000])
    assert len(sets) == 12
    assert len({s["set_id"] for s in sets}) == 12


def test_unlisted_return_period_is_refused():
    with pytest.raises(ValueError):
        hydrodynamic_input_sets(["gom_west"], return_periods_years=[75], water_depths_m=[1500])


def test_sets_carry_into_the_stability_cases():
    sets = hydrodynamic_input_sets(["gom_west"], return_periods_years=[10, 100],
                                   water_depths_m=[1500])
    cases = expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"], peak_load_sets=LOADS,
        friction_coefficients={"sand_rock": 0.6}, table="3-8", hydrodynamic_sets=sets,
        **DENSITIES,
    )
    assert len(cases) == 2
    env = cases[1]["environment"]
    assert cases[1]["case_id"].endswith("gom_west-rp100-wd1500")
    assert env["water_depth_m"] == 1500.0
    assert env["hydrodynamic_set"]["hs_m"]["value"] == 13.1
    result = evaluate_case(cases[1])
    assert result["status"] == "incomplete"
    assert any("near-bed" in gap for gap in result["gaps"])


def test_water_depth_and_sets_are_exclusive():
    sets = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                   water_depths_m=[1500])
    with pytest.raises(ValueError, match="water_depth_m"):
        expand_cases(
            pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"],
            peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6}, table="3-6",
            water_depth_m=100.0, hydrodynamic_sets=sets, **DENSITIES,
        )


def test_without_sets_the_case_ids_are_unchanged():
    cases = expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"], peak_load_sets=LOADS,
        friction_coefficients={"sand_rock": 0.6}, table="3-6", **DENSITIES,
    )
    assert [c["case_id"] for c in cases] == ["p324-c0.04-sand_rock-l1"]
    assert "hydrodynamic_set" not in cases[0]["environment"]


def test_sets_combine_with_the_table_3_1_roughness():
    """The sea-state axis and the seabed roughness option act together on each case."""
    sets = hydrodynamic_input_sets(["gom_west"], return_periods_years=[10, 100],
                                   water_depths_m=[1500])
    cases = expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"], peak_load_sets=LOADS,
        friction_coefficients={"sand_rock": 0.6}, table="3-8", seabed="medium_sand",
        hydrodynamic_sets=sets, **DENSITIES,
    )
    assert [c["environment"]["seabed_roughness"]["z0_m"] for c in cases] == [4e-5, 4e-5]
    gaps = evaluate_case(cases[0])["gaps"]
    assert "not established: Table 3-1" not in gaps
    # peak loads, friction, near-bed current, seabed wave velocity and U*/T*
    assert len(gaps) == 5


@pytest.mark.parametrize("bad", [
    True, np.True_, None, float("nan"), float("inf"), 0.0, -5.0, "100", 1 + 0j,
    np.ma.masked, datetime(2026, 1, 1), np.timedelta64(1, "s"),
], ids=repr)
def test_bad_set_water_depth_is_refused(bad):
    sets = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                   water_depths_m=[1500])
    with pytest.raises((TypeError, ValueError), match="hydrodynamic set water_depth_m"):
        expand_cases(
            pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"],
            peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6}, table="3-6",
            hydrodynamic_sets=[{**sets[0], "water_depth_m": bad}], **DENSITIES,
        )


@pytest.mark.parametrize("key", ["near_bed_current_m_s", "seabed_wave_velocity_m_s"])
@pytest.mark.parametrize("fault", ["missing", "null", "no reason", "blank reason"])
def test_expansion_refuses_incomplete_hydrodynamic_gap(key, fault):
    sets = hydrodynamic_input_sets(["gom_west"], return_periods_years=[10, 100],
                                   water_depths_m=[1500])
    if fault == "missing":
        del sets[1][key]
    elif fault == "null":
        sets[1][key] = None
    elif fault == "no reason":
        del sets[1][key]["reason"]
    else:
        sets[1][key]["reason"] = " "
    with pytest.raises(ValueError, match=key):
        expand_cases(
            pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"],
            peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6}, table="3-6",
            hydrodynamic_sets=sets, **DENSITIES,
        )


def _axes():
    return dict(pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"],
                peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6},
                hydrodynamic_sets=hydrodynamic_input_sets(
                    ["gom_west"], return_periods_years=[100], water_depths_m=[1500]),
                table="3-8", **DENSITIES)


@pytest.mark.parametrize("region", ["gom_west", "gom_west_central"])
def test_hurricane_table(region):
    args = _axes()
    args["hydrodynamic_sets"] = hydrodynamic_input_sets(
        [region], return_periods_years=[100], water_depths_m=[np.int32(1500)])
    args["peak_load_sets"] = [dict(LOADS[0], peak_horizontal_n_per_m=290)]
    with pytest.raises(ValueError, match="3-8.*assumed"):
        expand_cases(**dict(args, table="3-6"))
    result = evaluate_case(expand_cases(**args)[0])
    assert "Table 3-8 (assumed" in result["method"]
    assert result["required_weight_n_per_m"] == pytest.approx(1.64 * (290 / .6 + 200))
    assert not result["is_stable"]


@pytest.mark.parametrize("axis", ["pipes", "peak_load_sets", "hydrodynamic_sets"])
def test_single_pass_axis(axis):
    args = _axes()
    args[axis] = iter(args[axis])
    cases = expand_cases(**args)
    assert len(cases) == 1
    assert not evaluate_case(cases[0])["is_stable"]


def test_encoded_coatings():
    with pytest.raises(TypeError, match="coating"):
        expand_cases(**dict(_axes(), coating_thicknesses_m=bytearray(b".04")))
