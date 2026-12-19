"""Worked examples from Attwood (1899), EN400 (Summer 2020) and PNA."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import (
    hull_form,
    hydrostatics,
    resistance,
    stability,
)
from digitalmodel.naval_architecture.compliance import (
    check_imo_intact,
    run_compliance_checks,
)
from digitalmodel.naval_architecture.workflow_calculations import (
    run_damage_stability,
    run_hull_resistance,
)


def workflow_input(name):
    path = Path(__file__).parents[2] / "examples" / "workflows" / name / "input.yml"
    config = yaml.safe_load(path.read_text(encoding="utf-8"))
    return config["naval_arch"][name.replace("-", "_")]


def test_en400_example_7_4_corresponding_tow_speed():
    """EN400 p. 7-27, 435 ft destroyer at 35 kn and its 18 ft model."""
    tow_fps = resistance.model_tow_speed_fps(35.0, 435.0, 18.0)
    assert tow_fps == pytest.approx(12.02, abs=0.005)
    assert resistance.froude_speed_scaling(tow_fps, 435.0, 18.0) == pytest.approx(35.0)


def test_en400_chapter_7_problem_7c_power_at_maximum_speed():
    """At 25 kn the tabulated resistance is 500,000 lbf (p. 7-42)."""
    ehp = resistance.effective_horsepower(500_000.0, 25.0)
    assert ehp == pytest.approx(38_359.09, abs=0.005)
    assert resistance.shaft_horsepower(ehp, 0.60) == pytest.approx(63_931.82, abs=0.005)


def test_total_resistance_from_towing_coefficient():
    # Synthetic EN400 §7.6.1 case. At 10 kn the dynamic pressure is
    # 284.866884 lbf/ft² and the effective drag area is 200 ft².
    force = resistance.resistance_from_coefficient_lbf(
        ct=0.004, wetted_area_ft2=50_000.0, speed_knots=10.0, rho_slug_ft3=2.0
    )
    assert force == pytest.approx(56_973.3768)


def test_en400_examples_4_4_and_4_5_free_surface_and_transverse_offset():
    """EN400 pp. 4-31 to 4-33. Keep the unrounded FSC for both GZ values."""
    fsc, gm = stability.free_surface_correction(
        displacement_lt=4092,
        kg_ft=18.9,
        km_ft=22.49,
        tank_length_ft=60,
        tank_breadth_ft=30,
        rho_fluid=1.5924,
    )
    assert fsc == pytest.approx(0.75, abs=0.005)
    assert gm == pytest.approx(2.84, abs=0.005)
    centred = stability.gz_after_cg_shift(20.0, 1.33, delta_kg_ft=fsc)
    offset = stability.gz_after_cg_shift(20.0, 1.33, delta_kg_ft=fsc, tcg_ft=0.5)
    assert centred == pytest.approx(1.07, abs=0.005)
    assert offset == pytest.approx(0.60, abs=0.005)
    # Example 4.5 uses the printed GM from Example 4.4 for the list.
    assert stability.list_angle_deg(0.5, round(gm, 2)) == pytest.approx(9.98, abs=0.005)


def test_attwood_inclining_experiment():
    """Attwood, Text-book of Theoretical Naval Architecture, pp. 116-120."""
    tcg = hydrostatics.transverse_cg_after_weight_shift(
        5372.0, 0.0, 25.0, 36.0, direction="starboard"
    )
    # Using the printed GM of 2.92 ft, reproduce the observed deflection
    # of the 15 ft pendulum to half the last reported 1/16 inch.
    heel = stability.list_angle_deg(tcg, gm_ft=2.92)
    deviation_in = 180 * math.tan(math.radians(heel))
    assert deviation_in == pytest.approx(10 + 5 / 16, abs=1 / 32)


def test_en400_chapter_4_problem_9_lowering_g_increases_righting_arm():
    """Promoted EN400 p. 4-43, a 1.5 ft downward shift at 30° heel."""
    assert stability.gz_after_cg_shift(30, 5.5, -1.5) == pytest.approx(6.25)


def test_en400_chapter_4_problem_14_fuel_transfer_to_port():
    """Promoted EN400 p. 4-45. A 28 LT shift gives a port list (negative)."""
    tcg = hydrostatics.transverse_cg_after_weight_shift(
        3990.0, 0.0, 28.0, 15.0, direction="port"
    )
    assert tcg == pytest.approx(-0.10526316)
    assert stability.list_angle_deg(tcg, 22.8 - 19.3) == pytest.approx(-1.722662)


def test_series_60_hull_resistance_includes_pna_form_coefficients():
    """PNA Vol. I, p. 19, applied to the registry Series 60 case."""
    result = run_hull_resistance(workflow_input("hull-resistance"))
    # 7731.43488 m³ divided by the 1387.69344 m² waterplane times 6.50 m.
    assert result["coefficients"]["cvp"] == pytest.approx(0.857142857)
    assert result["displacement_tonnes"] == pytest.approx(7924.720752)
    # The PNA convention uses one tenth of the length, 12.192 m.
    assert result["coefficients"]["cv"] == pytest.approx(4.266141345)


def test_reference_values_match_en400_and_imo_2008_part_a_2_2():
    from digitalmodel.naval_architecture import reference_constants as ref

    assert ref.KNOTS_TO_FPS == pytest.approx(1852 / 3600 / 0.3048, abs=0.00005)
    assert ref.GRAVITY_FT_S2 == pytest.approx(9.80665 / 0.3048, abs=0.005)
    assert ref.FT_LBF_PER_SECOND_PER_HP == 550.0
    assert ref.LT_TO_LB == 2240.0
    assert ref.RHO_SEAWATER_T_M3 == 1.025
    assert ref.RHO_SEAWATER_KG_M3 == 1025.0
    assert (ref.IMO_AREA_30_MIN, ref.IMO_AREA_40_MIN, ref.IMO_AREA_30_40_MIN) == (
        0.055,
        0.09,
        0.03,
    )
    assert (ref.IMO_GZ_30_MIN, ref.IMO_MAX_GZ_ANGLE_MIN, ref.IMO_GM_MIN) == (
        0.20,
        25.0,
        0.15,
    )


def test_downflooding_limit_in_damage_and_compliance_workflows():
    case = workflow_input("damage-stability")
    intact = case["intact_stability"]
    # The registry GZ curve reaches 0.945 m at 30°. Just one more degree
    # contributes 0.0168 m·rad, below the 0.030 m·rad required by §2.2.1.
    limit = 31.0
    del intact["downflooding_not_limiting"]
    intact["downflooding_angle_deg"] = limit
    result = run_damage_stability(case)["imo_intact_stability"]
    assert not result["overall_pass"]
    assert result["criteria"][2]["value"] == 0.0168
    report = run_compliance_checks(
        {
            "angles_deg": intact["angles_deg"],
            "gz_m": intact["gz_m"],
            "gm_m": intact["gm_m"],
            "imo_weather": {"downflooding_angle_deg": limit},
        }
    )
    assert report["checks"][0]["status"] == "FAIL"
    assert report["checks"][0]["details"] == result["criteria"]


def test_curve_ending_at_downflooding_does_not_claim_area_to_40():
    case = workflow_input("damage-stability")
    case["intact_stability"] = {
        "angles_deg": [0, 30, 35],
        "gz_m": [0, 0.5, 0.6],
        "gm_m": 0.2,
        "downflooding_angle_deg": 35,
    }
    direct = check_imo_intact(**case["intact_stability"])
    assert direct["status"] == "PASS"
    result = run_damage_stability(case)
    assert result["area_to_40_m_rad"] is None
    assert result["imo_intact_stability"]["criteria"][1]["value"] == 0.1789


@pytest.mark.parametrize("limit", [0, math.inf, math.nan, False])
def test_compliance_does_not_ignore_an_invalid_downflooding_limit(limit):
    result = check_imo_intact(
        [0, 30, 40], [0, 0.5, 0.6], 0.2, downflooding_angle_deg=limit
    )
    assert result["status"] == "NOT_EVALUATED"
    assert not result["pass"]


@pytest.mark.parametrize(
    "function, args, name",
    [
        (resistance.model_tow_speed_fps, (35, 0, 18), "ship_length_ft"),
        (resistance.effective_horsepower, (-1, 10), "resistance_lbf"),
        (resistance.resistance_from_coefficient_lbf, (0.1, 50, 10, 0), "rho_slug_ft3"),
        (stability.gz_after_cg_shift, (20, 1.33, math.nan), "delta_kg_ft"),
        (stability.list_angle_deg, (0.5, 0), "gm_ft"),
        (hull_form.vertical_prismatic_coefficient, (0.6, 0), "cwp"),
        (hull_form.volumetric_coefficient, (100, math.inf), "lwl_m"),
    ],
)
def test_invalid_physical_inputs(function, args, name):
    with pytest.raises(ValueError, match=name):
        function(*args)
