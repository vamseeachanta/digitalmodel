"""Rock uplift, issue 7717. See data/buried_pipe_cover/sources.yml."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.pipeline import uplift_resistance
from digitalmodel.subsea.pipeline.cover_screen import buried_pipe_cover_screen

SOURCES = Path(__file__).resolve().parents[3] / "data/buried_pipe_cover/sources.yml"

ROCK = dict(name="fill", material="rock", thickness_m=2.0,
            submerged_unit_weight_n_per_m3=11000.0)
CASE = dict(pipe_outer_diameter_m=0.5, pipe_submerged_weight_n_per_m=1500.0,
            pipe_specific_gravity=1.76, trench_depth_m=2.5, trench_bottom_width_m=1.0,
            trench_side_slope_h_per_v=1.0, bedding_thickness_m=0.2, layers=[ROCK],
            required_download_n_per_m=12000.0)


def screen(**overrides):
    return buried_pipe_cover_screen(**{**CASE, **overrides})


def test_rock_range_by_hand_does_not_turn_a_shortfall_into_a_pass():
    result = screen()
    up = result["uplift_shear_resistance"]
    assert up["status"] == "assumed"
    assert up["layer"] == "fill"
    assert "October 2007" in up["basis"] and "Table B-2" in up["basis"]
    assert "TO CONFIRM" in up["basis"]
    # DNV-RP-F110 (Oct 2007) App. B.3, Eq. (B.1) and (B.3).
    # Centre depth 1.75 m. Gross weight 11000 x 1.75 x 0.5 = 9625 N/m.
    # Half the pipe displaces 343.75 pi = 1079.922475 N/m.
    # Two triangular shear diagrams give f x 11000 x 1.75^2 = 33687.5 f.
    assert up["h_over_d"] == pytest.approx(3.0)
    assert result["overburden_block_n_per_m"] == pytest.approx(8545.077525, abs=1e-6)
    low, high = up["low"], up["high"]
    # Published rock bounds reported in OPT 2010 and OTC 20912, both Table 1.
    bounds = yaml.safe_load(SOURCES.read_text(encoding="utf-8"))["sources"]["rock_bounds"]
    assert [low["uplift_factor"], high["uplift_factor"]] == bounds["uplift_factor"]
    assert low["shear_term_n_per_m"] == pytest.approx(16843.75)
    assert high["shear_term_n_per_m"] == pytest.approx(26950.0)
    assert low["eq_b1_n_per_m"] == pytest.approx(25388.827525, abs=1e-6)
    assert high["eq_b1_n_per_m"] == pytest.approx(35495.077525, abs=1e-6)
    assert low["eq_b3_n_per_m"] == pytest.approx(26468.75)
    assert high["eq_b3_n_per_m"] == pytest.approx(36575.0)
    assert up["max_over_min"] == pytest.approx(1.398059, abs=1e-6)
    assert result["download"]["margin_n_per_m"] == pytest.approx(-1954.922475, abs=1e-6)
    assert result["download"]["status"] == "fail"


def test_shared_slip_calculation_against_published_sand_factor_and_public_example():
    reference = yaml.safe_load(SOURCES.read_text(encoding="utf-8"))["sources"]["sand_check"]
    sand = dict(ROCK, material="sand", thickness_m=1.9, submerged_unit_weight_n_per_m3=9000)
    up = screen(layers=[sand], uplift_friction_angle_deg=35, uplift_roughness=-1)
    models = up["uplift_shear_resistance"]["models"]
    # F110 Table B-1 gives a mean. Compare deterministic f at the mean angle.
    assert models["kp"]["value"] == pytest.approx(reference["kp_factor"], abs=0.005)
    values = [models[key]["eq_b1_n_per_m"] / 1000 for key in ("lower_bound", "upper_bound")]
    assert values == pytest.approx([13.075427, 22.386377], abs=1e-6)
    assert values == pytest.approx(reference["eq_b1_kn_per_m"], abs=0.005)


def test_flush_rock_layer_with_roundoff_has_no_berm():
    result = screen(trench_depth_m=2.3, layers=[dict(ROCK, thickness_m=2.1)])
    assert result["berm"]["status"] == "none"
    assert result["uplift_shear_resistance"]["status"] == "assumed"


@pytest.mark.parametrize("thickness", [1.5, 4.5])
def test_published_rock_h_over_d_limits_are_inclusive(thickness):
    result = screen(layers=[dict(ROCK, thickness_m=thickness)], trench_depth_m=5)
    assert result["uplift_shear_resistance"]["status"] == "assumed"


@pytest.mark.parametrize("thickness", [0.5, 1.499999, 4.500001])
def test_no_extrapolation_of_rock_factors(thickness):
    result = screen(layers=[dict(ROCK, thickness_m=thickness)], trench_depth_m=5)
    up = result["uplift_shear_resistance"]
    assert up["status"] == "not established"
    assert "H/D" in up["reason"]
    assert "low" not in up and "high" not in up


@pytest.mark.parametrize("overrides", [
    dict(layers=[dict(ROCK, material="gravel")]),
    dict(layers=[dict(ROCK, material="clay", name="base", thickness_m=0.6), ROCK],
         trench_depth_m=3),
    dict(trench_depth_m=2, berm_crest_width_m=1, berm_side_slope_h_per_v=2),
    dict(uplift_friction_angle_deg=35),
])
def test_no_rock_credit_for_other_models_or_geometry(overrides):
    up = screen(**overrides)["uplift_shear_resistance"]
    assert up["status"] == "not established"
    assert "low" not in up and "high" not in up


@pytest.mark.parametrize("field", ["pipe_outer_diameter_m", "cover_height_m",
                                   "submerged_unit_weight_n_per_m3"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, "1", -1])
def test_rock_invalid_inputs(field, bad):
    values = dict(pipe_outer_diameter_m=0.5, cover_height_m=1.5,
                  submerged_unit_weight_n_per_m3=11000)
    with pytest.raises((TypeError, ValueError), match=field):
        uplift_resistance.rock_uplift(**{**values, field: bad})


@pytest.mark.parametrize("overrides", [
    dict(flotation_safety_factor=0.5),  # would pass despite failing F109 Sec. 3.3
    dict(required_download_n_per_m=0),
    dict(uplift_friction_angle_deg=math.nan),
    dict(uplift_roughness=True),
    dict(uplift_clay_roughness="0"),
    dict(layers=[dict(ROCK, submerged_unit_weight_n_per_m3=1e308)]),
])
def test_bad_screen_inputs_cannot_give_a_pass(overrides):
    with pytest.raises((ValueError, TypeError)):
        screen(**overrides)
