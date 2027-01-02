"""Buried pipe cover screen, first slice (issue 7717).

Comparators are closed-form geometry and Archimedes, worked by hand below:
- trapezoid trench area between heights a and b above the trench bottom,
  w (b - a) + s (b^2 - a^2), with w the bottom width and s the side slope (H:V);
- the soil in a vertical block of pipe width D above the springline,
  gamma' H D + gamma' D^2 (1/2 - pi/8) for one layer, H the cover over the crown;
- specific gravity of saturated soil, (gamma' + rho_w g) / (rho_w g).
"""

import inspect
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline import cover_screen as cs
from digitalmodel.subsea.pipeline.download_demand import required_download_n_per_m

G = 9.80665
RHO_W = 1025.0
# Buoyancy of the 0.5 m pipe, rho_w g pi D^2 / 4 = 10051.81625 x 0.19635
# = 1973.6695 N/m. SG 2.2 gives w_s = (2.2 - 1) b = 2368.4034 N/m (#7785 read:
# the fixture used to pair SG 2.2 with 1500 N/m, which is SG 1.76).
BUOYANCY = RHO_W * G * math.pi * 0.25**2
W_SUB = 1.2 * BUOYANCY
LIGHT_PIPE = {"pipe_specific_gravity": 1.5, "pipe_submerged_weight_n_per_m": 0.5 * BUOYANCY}
LAYERS = [
    {"name": "sand backfill", "material": "sand", "thickness_m": 0.8,
     "submerged_unit_weight_n_per_m3": 9000.0},
    {"name": "rock cover", "material": "rock", "thickness_m": 1.0,
     "submerged_unit_weight_n_per_m3": 11000.0},
]
CASE = {
    "pipe_outer_diameter_m": 0.5,
    "pipe_submerged_weight_n_per_m": W_SUB,
    "pipe_specific_gravity": 2.2,
    "trench_depth_m": 2.0,
    "trench_bottom_width_m": 1.0,
    "trench_side_slope_h_per_v": 1.5,
    "bedding_thickness_m": 0.2,
    "layers": LAYERS,
}


def screen(**overrides):
    return cs.buried_pipe_cover_screen(**{**CASE, **overrides})


def test_overburden_of_vertical_block_matches_closed_form():
    # Sand from the springline to 0.3 m over the crown, then 1.0 m of rock.
    expected = (
        9000.0 * 0.3 * 0.5 + 9000.0 * 0.5**2 * (0.5 - math.pi / 8)
        + 11000.0 * 1.0 * 0.5
    )
    result = screen()
    assert expected == pytest.approx(7091.427, abs=1e-3)
    assert result["cover_over_crown_m"] == pytest.approx(1.3, abs=1e-12)
    assert result["overburden_block_n_per_m"] == pytest.approx(expected, rel=1e-12)


def test_quantities_per_km_from_trapezoid_trench():
    q = screen()["quantities_per_km_m3"]
    pipe = math.pi * 0.25**2
    assert q["trench"] == pytest.approx(1000 * (1.0 * 2.0 + 1.5 * 4.0), rel=1e-12)
    assert q["bedding"] == pytest.approx(1000 * (0.2 + 1.5 * 0.04), rel=1e-12)
    assert q["sand backfill"] == pytest.approx(
        1000 * (0.8 + 1.5 * (1.0 - 0.04) - pipe), rel=1e-12
    )
    assert q["rock cover"] == pytest.approx(1000 * (1.0 + 1.5 * 3.0), rel=1e-12)
    assert q["open trench"] == pytest.approx(0.0, abs=1e-9)
    assert q["pipe"] + q["bedding"] + q["sand backfill"] + q["rock cover"] == (
        pytest.approx(q["trench"], rel=1e-12)
    )


def test_pipe_split_across_layers_conserves_area():
    layers = [dict(LAYERS[0], thickness_m=0.45), dict(LAYERS[1], thickness_m=1.35)]
    q = screen(layers=layers)["quantities_per_km_m3"]
    pipe = math.pi * 0.25**2
    # Layer boundary at 0.65 m: 0.2 m above the pipe centre (0.45 m).
    seg = (0.2 * math.sqrt(0.25**2 - 0.2**2) + 0.25**2 * math.asin(0.2 / 0.25))
    upper_cap = pipe / 2 - seg
    assert q["rock cover"] == pytest.approx(
        1000 * (1.35 + 1.5 * (4.0 - 0.65**2) - upper_cap), rel=1e-12
    )
    assert sum(v for k, v in q.items() if k not in ("trench", "open trench")) == (
        pytest.approx(q["trench"], rel=1e-12)
    )


def test_liquefied_backfill_flotation_check():
    sg_soil = (9000.0 + RHO_W * G) / (RHO_W * G)
    result = screen(flotation_safety_factor=1.1)
    flot = result["liquefied_backfill"]
    assert flot["soil_specific_gravity"] == pytest.approx(sg_soil, rel=1e-12)
    assert flot["ratio"] == pytest.approx(2.2 / sg_soil, rel=1e-12)
    assert flot["status"] == "pass"
    light = screen(**LIGHT_PIPE, flotation_safety_factor=1.1)
    assert light["liquefied_backfill"]["status"] == "fail"
    assert screen()["liquefied_backfill"]["status"] == "not established"


def test_sinking_is_reported_not_excluded_for_heavy_pipe():
    sink = screen()["sinking"]
    assert sink["status"] == "not established"
    assert "bearing" in sink["reason"]


def test_download_margin_against_required_value():
    result = screen(required_download_n_per_m=8000.0)
    d = result["download"]
    available = W_SUB + result["overburden_block_n_per_m"]
    assert d["available_n_per_m"] == pytest.approx(available, rel=1e-12)
    assert d["margin_n_per_m"] == pytest.approx(available - 8000.0, rel=1e-12)
    assert d["status"] == "pass"
    assert available == pytest.approx(9459.830, abs=1e-3)
    assert screen(required_download_n_per_m=9500.0)["download"]["status"] == "fail"


def test_uplift_shear_term_is_named_not_established():
    gap = screen()["uplift_shear_resistance"]
    assert gap["status"] == "not established"
    assert "F110" in gap["reason"]


def test_warnings_for_thin_cover_and_fine_backfill():
    thin = screen(layers=[dict(LAYERS[0], thickness_m=0.8)])  # 0.3 m < D
    assert any("thinner than the pipe diameter" in w for w in thin["warnings"])
    clay = screen(layers=[dict(LAYERS[0], material="clay"), LAYERS[1]])
    assert any("clay" in w for w in clay["warnings"])
    assert not screen()["warnings"]


@pytest.mark.parametrize(
    "overrides",
    [
        {"layers": [dict(LAYERS[0], thickness_m=0.2)]},  # crown above the stack
        {"layers": LAYERS + [dict(LAYERS[1], thickness_m=0.5)]},  # above seabed
        {"pipe_outer_diameter_m": -0.5},
        {"trench_side_slope_h_per_v": float("nan")},
        {"layers": [dict(LAYERS[0], material="peat")]},
    ],
)
def test_invalid_inputs_are_refused(overrides):
    with pytest.raises(ValueError):
        screen(**overrides)


def test_signature_is_keyword_only_for_the_tool():
    params = inspect.signature(cs.buried_pipe_cover_screen).parameters
    assert all(p.kind is inspect.Parameter.KEYWORD_ONLY for p in params.values())


# Berm above the seabed. A symmetric trapezoid of crest width c and side slope
# s (H:V), height Hb, centred over the pipe. The horizontal slice between
# heights h1 and h2 above the seabed has area c (h2 - h1) + s [2 Hb (h2 - h1)
# - (h2^2 - h1^2)]; for the whole berm it is (c + c + 2 s Hb) / 2 x Hb.
BERM = {"berm_crest_width_m": 2.0, "berm_side_slope_h_per_v": 2.0}
BERM_LAYERS = [LAYERS[0], dict(LAYERS[1], thickness_m=1.5)]  # rock 1.0 to 2.5 m


def test_berm_quantities_and_overburden_match_closed_form():
    result = screen(layers=BERM_LAYERS, **BERM)
    q = result["quantities_per_km_m3"]
    berm_area = (2.0 + (2.0 + 2 * 2.0 * 0.5)) / 2 * 0.5
    assert berm_area == pytest.approx(1.5, abs=1e-12)
    # In the trench the rock fills 1.0 m to 2.0 m: 1.0 x 1.0 + 1.5 x (4 - 1).
    assert q["rock cover"] == pytest.approx(1000 * (5.5 + berm_area), rel=1e-12)
    assert q["open trench"] == pytest.approx(0.0, abs=1e-9)
    assert result["berm"]["height_m"] == pytest.approx(0.5, abs=1e-12)
    assert result["berm"]["area_per_km_m3"] == pytest.approx(1000 * berm_area, rel=1e-12)
    assert result["cover_over_crown_m"] == pytest.approx(1.8, abs=1e-12)
    flush = screen()["overburden_block_n_per_m"]
    assert result["overburden_block_n_per_m"] == pytest.approx(
        flush + 11000.0 * 0.5 * 0.5, rel=1e-12
    )


def test_berm_split_between_two_layers_above_seabed():
    layers = LAYERS + [
        {"name": "armour", "material": "rock", "thickness_m": 0.3,
         "submerged_unit_weight_n_per_m3": 12000.0},
        {"name": "top", "material": "rock", "thickness_m": 0.2,
         "submerged_unit_weight_n_per_m3": 11500.0},
    ]
    q = screen(layers=layers, **BERM)["quantities_per_km_m3"]
    lower = 2.0 * 0.3 + 2.0 * (2 * 0.5 * 0.3 - 0.3**2)
    upper = 2.0 * 0.2 + 2.0 * (2 * 0.5 * 0.2 - (0.5**2 - 0.3**2))
    assert q["armour"] == pytest.approx(1000 * lower, rel=1e-12)
    assert q["top"] == pytest.approx(1000 * upper, rel=1e-12)
    assert q["armour"] + q["top"] == pytest.approx(1000 * 1.5, rel=1e-12)


def test_flush_cover_reports_no_berm():
    assert screen()["berm"] == {"status": "none", "height_m": 0.0}
    assert screen(**BERM)["berm"]["height_m"] == 0.0


@pytest.mark.parametrize("options", [{}, BERM])
def test_decimal_flush_stack_has_no_berm(options):
    result = screen(trench_depth_m=1.2, bedding_thickness_m=0.1,
                    layers=[dict(LAYERS[0], thickness_m=1.1)], **options)
    assert result["berm"] == {"status": "none", "height_m": 0.0}
    q = result["quantities_per_km_m3"]
    # Trapezoid of depth 1.2 m and widths 1 and 4.6 m.
    assert q["bedding"] + q["sand backfill"] + q["pipe"] == pytest.approx(3360.0)


def test_bedding_stops_at_seabed_even_with_berm():
    with pytest.raises(ValueError, match="bedding"):
        screen(trench_depth_m=0.1, layers=LAYERS[:1], **BERM)
    q = screen(trench_depth_m=0.2, layers=LAYERS[:1], **BERM)["quantities_per_km_m3"]
    assert q["bedding"] == pytest.approx(260.0)
    assert q["sand backfill"] + q["pipe"] == pytest.approx(0.8 * (5.2 + 2) / 2 * 1000)


@pytest.mark.parametrize(
    "overrides",
    [
        {"layers": BERM_LAYERS, "berm_crest_width_m": 0.4,
         "berm_side_slope_h_per_v": 2.0},  # crest narrower than the pipe
        {"layers": BERM_LAYERS, "berm_crest_width_m": 2.0},  # slope missing
        {"layers": BERM_LAYERS, "berm_crest_width_m": 2.0,
         "berm_side_slope_h_per_v": -1.0},
    ],
)
def test_invalid_berm_inputs_are_refused(overrides):
    with pytest.raises(ValueError):
        screen(**overrides)


# Required download in the same form as upheaval_buckling.py's
# pipeline.required_download: {value, unit}, unit N/m or lbf/in. The comparator
# is the exact conversion 1 lbf/in = 4.4482216152605 N / 0.0254 m.
LBF_PER_IN = 4.4482216152605 / 0.0254


def test_required_download_with_unit_matches_n_per_m_value():
    result = screen(required_download={"value": 40.0, "unit": "lbf/in"})
    d = result["download"]
    assert d["required_n_per_m"] == pytest.approx(40.0 * LBF_PER_IN, rel=1e-12)
    assert d["required_input"] == {"value": 40.0, "unit": "lbf/in"}
    same = screen(required_download_n_per_m=40.0 * LBF_PER_IN)["download"]
    assert d["margin_n_per_m"] == pytest.approx(same["margin_n_per_m"], rel=1e-12)
    assert d["status"] == same["status"]


def test_numpy_integer_download_matches_scalar_demand():
    demand = {"value": np.int32(8000), "unit": "N/m"}
    mapped = screen(required_download=demand)["download"]
    direct = screen(required_download_n_per_m=8000)["download"]
    assert mapped["margin_n_per_m"] == direct["margin_n_per_m"]


def test_required_download_is_read_as_upheaval_buckling_reads_it():
    from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling

    for demand in ({"value": 8000.0, "unit": "N/m"}, {"value": 40.0, "unit": "lbf/in"}):
        upheaval = UpheavalBuckling().get_required_download({"required_download": demand})
        cover = screen(required_download=demand)["download"]["required_n_per_m"]
        assert cover == upheaval


@pytest.mark.parametrize(
    "overrides",
    [
        {"required_download": {"value": 40.0, "unit": "kN/m"}},
        {"required_download": {"value": 0.0, "unit": "N/m"}},
        {"required_download": {"value": 40.0}},
        {"required_download": 8000.0},
        {"required_download": {"value": 8000.0, "unit": "N/m"},
         "required_download_n_per_m": 8000.0},
    ],
)
def test_invalid_required_download_is_refused(overrides):
    with pytest.raises(ValueError, match="required_download"):
        screen(**overrides)


# DNV-RP-F109, October 2010, page 9, sections 3.2 and 3.3.
F109 = "DNV-RP-F109 (October 2010)"


def test_f109_flotation_in_water_eq_3_1():
    water = screen()["vertical_stability_in_water"]
    assert water["safety_factor"] == 1.1
    assert water["utilisation"] == pytest.approx(1.1 / 2.2, rel=1e-12)
    assert water["status"] == "pass"
    assert water["basis"] == f"{F109} Sec. 3.2, Eq. (3.1)"
    light = screen(pipe_specific_gravity=1.05,
                   pipe_submerged_weight_n_per_m=0.05 * BUOYANCY)["vertical_stability_in_water"]
    assert light["utilisation"] == pytest.approx(1.1 / 1.05, rel=1e-12)
    assert light["status"] == "fail"


def test_f109_sinking_light_pipe_needs_no_further_analysis():
    sg_soil = (9000.0 + RHO_W * G) / (RHO_W * G)  # 1.8954
    sink = screen(**LIGHT_PIPE)["sinking"]
    assert sink["status"] == "pass"
    assert sink["soil_specific_gravity"] == pytest.approx(sg_soil, rel=1e-12)
    assert sink["basis"] == f"{F109} Sec. 3.3"
    heavy = screen()["sinking"]  # 2.2 > 1.8954: depth of sinking not established
    assert heavy["status"] == "not established"
    assert heavy["basis"] == f"{F109} Sec. 3.3"


def test_f109_liquefied_backfill_minimum_ratio():
    flot = screen()["liquefied_backfill"]
    assert flot["f109_minimum_ratio"] == 1.0
    assert flot["f109_status"] == "pass"
    assert flot["basis"] == f"{F109} Sec. 3.3"
    assert screen(**LIGHT_PIPE)["liquefied_backfill"]["f109_status"] == "fail"


def test_total_download_includes_pipe_weight():
    # Synthetic soil requirement of 8000 N/m plus the submerged pipe.
    result = screen(required_download={"value": 8000 + W_SUB, "unit": "N/m"})
    download = result["download"]
    assert download["status"] == "fail"
    assert download["margin_n_per_m"] == pytest.approx(7091.427 - 8000, abs=0.001)
    assert "assumed total download" in download["basis"]
    assert "soil resistance" in download["basis"]


# After-merge read of #7785. Hand arithmetic, rho_w g = 1025 x 9.80665 = 10051.81625 N/m3.
def _one_sand(gamma):
    return [{"name": "sand", "material": "sand", "thickness_m": 1.0,
             "submerged_unit_weight_n_per_m3": gamma}]


@pytest.mark.parametrize("soil_sg, f109, sinking", [
    (1.9, "pass", "not established"),  # equal: not lighter, and not lighter for sinking
    (1.89, "pass", "not established"),  # pipe heavier than the soil
    (1.91, "fail", "pass"),  # pipe lighter than the soil
])
def test_equal_pipe_and_soil_density_is_a_tie(soil_sg, f109, sinking):
    # Pipe SG 1.9: w_s = 0.9 b = 1776.302554850691 N/m. Soil SG 1.9 is gamma' = 0.9 x
    # 10051.81625 = 9046.634625 N/m3, which computes as SG 1.9000000000000004.
    gamma = (soil_sg - 1.0) * RHO_W * G
    result = screen(pipe_specific_gravity=1.9, pipe_submerged_weight_n_per_m=0.9 * BUOYANCY,
                    layers=_one_sand(gamma), flotation_safety_factor=1.0)
    flot = result["liquefied_backfill"]
    assert flot["ratio"] == pytest.approx(1.9 / soil_sg, rel=1e-12)
    assert flot["f109_status"] == f109
    assert flot["status"] == f109  # the caller's factor 1.0 is the same comparison
    assert result["sinking"]["status"] == sinking


def test_equal_density_tie_from_the_review_value():
    result = screen(pipe_specific_gravity=1.9, pipe_submerged_weight_n_per_m=1776.302554850691,
                    layers=_one_sand(9046.634625))
    assert result["liquefied_backfill"]["f109_status"] == "pass"
    assert result["sinking"]["status"] == "not established"


SPLIT_CASE = {"pipe_outer_diameter_m": 0.6, "bedding_thickness_m": 0.0,
              "pipe_specific_gravity": 2.0, "trench_bottom_width_m": 1.0,
              # b = 10051.81625 x pi x 0.09 = 2842.0840877611054 N/m; SG 2 gives w_s = b.
              "pipe_submerged_weight_n_per_m": 2842.0840877611054}
UPPER = {"name": "upper", "material": "sand", "thickness_m": 1.0,
         "submerged_unit_weight_n_per_m3": 11000.0}


def _sand(name, t):
    return {"name": name, "material": "sand", "thickness_m": t,
            "submerged_unit_weight_n_per_m3": 9000.0}


@pytest.mark.parametrize("lower", [
    [_sand("lower", 0.3)],
    [_sand("lower a", 0.1), _sand("lower b", 0.2)],  # sums to 0.30000000000000004
    [_sand("lower a", 0.2), _sand("lower b", 0.1)],
    [_sand("lower a", 0.1), _sand("lower b", 0.1), _sand("lower c", 0.1)],
])
def test_equivalent_stacks_give_the_same_springline_layer(lower):
    # The interface bisects the pipe. Both halves displace the same volume
    # however the lower sand is subdivided. "layer" labels the springline.
    result = screen(**SPLIT_CASE, layers=lower + [UPPER])
    flot = result["liquefied_backfill"]
    assert flot["layer"] == "upper"
    soil_sg = 1 + (9000 + 11000) / (2 * RHO_W * G)
    assert flot["soil_specific_gravity"] == pytest.approx(soil_sg, rel=1e-12)
    assert flot["ratio"] == pytest.approx(2 / soil_sg, rel=1e-12)
    assert flot["f109_status"] == "pass"
    assert result["sinking"]["status"] == "not established"


def test_layer_above_crown_displaces_no_soil_on_raised_bedding():
    # The pipe lies entirely in the lower sand. Subtracting the centre
    # height from the bedding elevation can round just inside the circle.
    case = dict(SPLIT_CASE, bedding_thickness_m=0.35)
    result = screen(**case, layers=[_sand("lower", 0.6), UPPER])
    soil_sg = result["liquefied_backfill"]["soil_specific_gravity"]
    assert soil_sg == pytest.approx(1 + 9000 / (RHO_W * G), rel=1e-12)


@pytest.mark.parametrize("thicknesses", [(0.3,), (0.1, 0.2)], ids=["unsplit", "split"])
def test_denser_lower_sand_prevents_false_flotation_pass(thicknesses):
    # Archimedes in two fluids, Fluid Mechanics FE Review, p. 12:
    # https://inside.mines.edu/UserFiles/File/FEexam/FE%20Fluids%20Review_notes%20and%20problems113pdf.pdf#page=12
    # Half of pi r² in each sand gives 10000 pi r² - w_s net upward.
    layers = [dict(UPPER, name=f"base {i}", thickness_m=t) for i, t in enumerate(thicknesses)]
    layers.append(_sand("top", np.int32(1)))
    case = dict(SPLIT_CASE, pipe_specific_gravity=1.92,
                pipe_submerged_weight_n_per_m=0.92 * RHO_W * G * math.pi * 0.3**2)
    result = screen(**case, layers=layers, flotation_safety_factor=np.int32(1))
    flot = result["liquefied_backfill"]
    assert flot["status"] == flot["f109_status"] == "fail"
    assert flot["layer"] == "top"
    assert flot["soil_specific_gravity"] == pytest.approx(1.994845085832125, rel=1e-12)
    assert flot["ratio"] == pytest.approx(0.962480752834547, rel=1e-12)
    assert result["sinking"]["soil_specific_gravity"] == flot["soil_specific_gravity"]
    assert result["sinking"]["status"] == "pass"
    force = ((flot["soil_specific_gravity"] - 1) * RHO_W * G * math.pi * 0.3**2
             - case["pipe_submerged_weight_n_per_m"])
    assert force == pytest.approx(212.716027, abs=1e-6)


@pytest.mark.parametrize("sg, weight", [
    (np.int32(2), 2837.5367532206874),
    (1.9984, SPLIT_CASE["pipe_submerged_weight_n_per_m"]),
], ids=["lighter-by-weight", "lighter-by-sg"])
def test_pipe_densities_straddling_soil_cannot_pass_either_screen(sg, weight):
    # F109 Sec. 3.3. Equal displaced halves give (9000 + 11080) / 2 = 10040 N/m³.
    # The two pipe SGs differ by 0.08%, but only the lighter one floats.
    case = dict(SPLIT_CASE, pipe_specific_gravity=sg, pipe_submerged_weight_n_per_m=weight)
    layers = [_sand("lower", 0.3), dict(UPPER, submerged_unit_weight_n_per_m3=np.int32(11080))]
    result = screen(**case, layers=layers, flotation_safety_factor=np.int32(1))
    flot = result["liquefied_backfill"]
    assert flot["f109_status"] == flot["status"] == "fail"
    assert result["sinking"]["status"] == "not established"
    assert result["vertical_stability_in_water"]["status"] == "pass"
    area = math.pi * 0.3**2
    buoyancy = RHO_W * G * area
    displaced = buoyancy + 10040 * area
    assert flot["ratio_by_sg"] == pytest.approx(sg * buoyancy / displaced, rel=1e-12)
    assert flot["ratio_by_weight"] == pytest.approx((weight + buoyancy) / displaced, rel=1e-12)
    assert flot["ratio"] == pytest.approx(0.999787642095323, rel=1e-12)
    assert result["sinking"]["ratio"] == pytest.approx(1.000588112585392, rel=1e-12)
    assert (1 - flot["ratio"]) * displaced == pytest.approx(1.206369, abs=1e-6)


def test_caller_factor_requires_both_ratios_even_when_f109_passes():
    # Here the mean is 10000 N/m³. The ratios 1.001782 and 1.002584 straddle 1.002.
    case = dict(SPLIT_CASE, pipe_submerged_weight_n_per_m=2837.5367532206874,
                layers=[_sand("lower", 0.3), UPPER])
    flot = screen(**case, flotation_safety_factor=1.002)["liquefied_backfill"]
    assert flot["f109_status"] == "pass"
    assert flot["status"] == "fail"
    expected = 1.9984 * RHO_W * G / (RHO_W * G + 10000)
    assert flot["ratio"] == pytest.approx(expected, rel=1e-12)
    edge = screen(**case, flotation_safety_factor=expected * (1 + 1e-12))
    assert edge["liquefied_backfill"]["status"] == "pass"


@pytest.mark.parametrize("sg, weight", [
    (2.0, 2614.717361),
    (1.92, SPLIT_CASE["pipe_submerged_weight_n_per_m"]),
], ids=["lighter-by-weight", "lighter-by-sg"])
def test_mismatched_pipe_inputs_withhold_all_stability_verdicts(sg, weight):
    case = dict(SPLIT_CASE, pipe_specific_gravity=sg, pipe_submerged_weight_n_per_m=weight)
    layers = [_sand("lower", 0.3), dict(UPPER, submerged_unit_weight_n_per_m3=11080)]
    result = screen(**case, layers=layers, flotation_safety_factor=1.0,
                    required_download_n_per_m=np.int32(8000))
    flot = result["liquefied_backfill"]
    water = result["vertical_stability_in_water"]
    assert flot["f109_status"] == flot["status"] == "not established"
    assert water["status"] == result["sinking"]["status"] == "not established"
    assert flot["reason"] == result["sinking"]["reason"] == water["reason"]
    assert "same content case" in flot["reason"]
    assert flot["required_ratio"] == 1.0
    assert any("0.1%" in w and "withheld" in w for w in result["warnings"])
    assert any("required" in s and "0.1%" in s for s in result["assumptions"])
    # The 1 m block above the springline excludes the top half of the pipe.
    block = 11080 * (0.6 - math.pi * 0.3**2 / 2)
    assert result["download"]["available_n_per_m"] == pytest.approx(weight + block, rel=1e-12)
    assert result["download"]["status"] == "fail"


@pytest.mark.parametrize("lighter_by_weight", [True, False])
def test_stability_agreement_includes_exactly_one_part_in_a_thousand(lighter_by_weight):
    # The difference 2.0 - 1.998 is exactly 0.1% of 2.0, but subtraction
    # in binary can give 0.0020000000000000018. Both SGs exceed soil SG 1.994845.
    buoyancy = RHO_W * G * math.pi * 0.3**2
    for low, expected in [(1.998, "pass"), (1.998 - 1e-6, "not established")]:
        sg, from_weight = (2.0, low) if lighter_by_weight else (low, 2.0)
        case = dict(SPLIT_CASE, pipe_specific_gravity=sg,
                    pipe_submerged_weight_n_per_m=(from_weight - 1) * buoyancy)
        result = screen(**case, layers=[_sand("lower", 0.3), UPPER], flotation_safety_factor=1)
        assert result["vertical_stability_in_water"]["status"] == expected
        flot = result["liquefied_backfill"]
        assert flot["f109_status"] == flot["status"] == expected


@pytest.mark.parametrize("height, layer, status", [(0.25, "upper", "fail"), (0.35, "lower", "pass")])
def test_off_centre_interface_weights_each_circular_segment(height, layer, status):
    # Circular cap as sector minus triangle. The two interfaces are mirror images.
    theta = math.acos(0.05 / 0.3)
    cap_fraction = (theta - math.sin(theta) * math.cos(theta)) / math.pi
    lower_fraction = cap_fraction if height < 0.3 else 1 - cap_fraction
    soil_sg = 1 + (11000 - 2000 * lower_fraction) / (RHO_W * G)
    result = screen(**SPLIT_CASE, layers=[_sand("lower", height), UPPER])
    flot = result["liquefied_backfill"]
    assert flot["layer"] == layer
    assert flot["ratio"] == pytest.approx(2 / soil_sg, rel=1e-12)
    assert flot["f109_status"] == status


@pytest.mark.parametrize("bad", [True, np.bool_(False), None, np.nan, np.ma.masked,
                                 np.datetime64("2026-01-01"), np.timedelta64(1, "s"),
                                 1j, "", "   "])
def test_layer_name_must_be_nonblank_text(bad):
    with pytest.raises(ValueError, match="name"):
        screen(layers=[dict(LAYERS[0], name=bad)])


def test_water_flotation_by_weight_and_by_sg_agree():
    water = screen()["vertical_stability_in_water"]
    assert water["buoyancy_n_per_m"] == pytest.approx(1973.669505, abs=1e-6)
    assert water["specific_gravity_from_weight"] == pytest.approx(2.2, rel=1e-12)
    assert water["utilisation_by_weight"] == pytest.approx(0.5, rel=1e-12)
    assert water["status"] == "pass"
    # SG 1.1 with w_s = 0.1 b: utilisation 1.0 either way, a pass.
    edge = screen(pipe_specific_gravity=1.1, pipe_submerged_weight_n_per_m=0.1 * BUOYANCY)
    assert edge["vertical_stability_in_water"]["status"] == "pass"
    light = screen(pipe_specific_gravity=1.05, pipe_submerged_weight_n_per_m=0.05 * BUOYANCY)
    assert light["vertical_stability_in_water"]["status"] == "fail"


@pytest.mark.parametrize("sg, w_sub", [
    (1.1, 0.0),  # by weight SG 1.0, utilisation 1.1 > 1
    (2.2, 1500.0),  # by weight SG 1 + 1500 / 1973.6695 = 1.760006
    (np.float32(1.1), np.int64(0)),
])
def test_conflicting_pipe_inputs_withhold_the_water_pass(sg, w_sub):
    result = screen(pipe_specific_gravity=sg, pipe_submerged_weight_n_per_m=w_sub)
    water = result["vertical_stability_in_water"]
    assert water["status"] == "not established"
    assert "same content case" in water["reason"]
    assert any("differs from" in w for w in result["warnings"])


def test_pipe_inputs_within_agreement_are_checked():
    # 0.05 % above SG 2.2 by weight, inside the 0.1 % agreement.
    result = screen(pipe_submerged_weight_n_per_m=(1.2 + 0.0011) * BUOYANCY)
    assert result["vertical_stability_in_water"]["status"] == "pass"
    assert not result["warnings"]


@pytest.mark.parametrize("bad", [
    True, np.True_, float("nan"), None, np.timedelta64(1, "s"), np.datetime64("2020-01-01"),
    1 + 0j, "2.2", np.ma.masked,
])
@pytest.mark.parametrize("name", ["pipe_specific_gravity", "pipe_submerged_weight_n_per_m"])
def test_pipe_weight_and_sg_refuse_non_real_values(name, bad):
    with pytest.raises((TypeError, ValueError)):
        screen(**{name: bad})


@pytest.mark.parametrize("name", [
    "required_download_n_per_m", "required_download", "flotation_safety_factor",
    "berm_crest_width_m", "berm_side_slope_h_per_v", "uplift_friction_angle_deg",
    "uplift_roughness", "uplift_remoulded_shear_strength_n_per_m2",
    "uplift_clay_roughness", "uplift_jetted_clay",
])
def test_optional_inputs_must_be_omitted_instead_of_null(name):
    with pytest.raises((TypeError, ValueError), match=name):
        screen(**{name: None})


def test_null_particle_size_is_refused():
    with pytest.raises((TypeError, ValueError), match="particle_size_mm"):
        screen(layers=[dict(LAYERS[1], particle_size_mm=None)])


def test_null_jetted_clay_option_is_refused_even_on_sand():
    jet = dict(roughness=0, trench_width_m=1, fluidised_height_m=1,
               consolidation_coefficient_m2_per_year=1, time_years=1,
               wall_friction_angle_deg=30, k_gamma=None)
    with pytest.raises((TypeError, ValueError), match="k_gamma"):
        screen(uplift_jetted_clay=jet)


def test_download_equal_to_rounding_passes():
    # Available 2368.4034 + 7091.4271 = 9459.8305 N/m; a demand one part in 1e12
    # above it is equal to rounding (common.limits, 1e-9 relative), 1e-6 is not.
    available = screen()["download"]["available_n_per_m"]
    assert available == pytest.approx(9459.830, abs=1e-3)
    same = screen(required_download_n_per_m=available * (1 + 1e-12))["download"]
    assert same["status"] == "pass"
    more = screen(required_download_n_per_m=available * (1 + 1e-6))["download"]
    assert more["status"] == "fail"


@pytest.mark.parametrize("label", [None, np.ma.masked, np.timedelta64(1, "D"), " "])
def test_demand_name_must_be_nonblank_text(label):
    with pytest.raises(ValueError, match="name"):
        required_download_n_per_m({"value": 1, "unit": "N/m"}, name=label)


def test_jetted_clay_docstring_marks_the_model_assumed():
    doc = " ".join(cs.buried_pipe_cover_screen.__doc__.split())
    assert "assumed F110 Table B-8 jetting model" in doc
    assert "TO CONFIRM against a second public source" in doc
