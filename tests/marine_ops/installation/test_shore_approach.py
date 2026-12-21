# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Independent force, geometry and section checks for synthetic landfalls."""

from dataclasses import replace
import math

import pytest

from digitalmodel.marine_ops.installation.shore_approach import (
    BuoyancySegment,
    HDDPath,
    RouteSegment,
    ShorePipe,
    flotation_profile,
    hdd_pull,
    open_cut,
    pull_in,
    recommend_method,
    required_cwc_thickness_m,
)

PIPE = ShorePipe(0.5, 0.01, youngs_modulus_mpa=200_000)
AREA = math.pi / 4 * (0.5**2 - 0.48**2)
SECTION_MODULUS = math.pi / 64 * (0.5**4 - 0.48**4) / 0.25
# A 3:4:5 triangle fixes each arc's projections at 600 m and 200 m.
ANGLE_DEG = math.degrees(math.atan(3 / 4))
PATH = HDDPath(1400, 230, ANGLE_DEG, ANGLE_DEG, 1000, exit_elevation_m=30)


def test_hdd_geometry_closes_with_offset_rig():
    sections = PATH.sections()
    assert [s.name for s in sections] == [
        "entry",
        "entry_arc",
        "bottom",
        "exit_arc",
        "exit",
    ]
    assert [s.rise_m for s in sections] == pytest.approx([-30, -200, 0, 200, 60])
    assert [s.horizontal_m for s in sections] == pytest.approx([40, 600, 80, 600, 80])
    arc = 1000 * math.asin(0.6)
    assert [s.length_m for s in sections] == pytest.approx([50, arc, 80, arc, 100])
    for first, second in zip(sections, sections[1:]):
        assert first.end_angle_rad == second.start_angle_rad


def test_hdd_neutral_weight_reduces_to_capstan_equation():
    result = hdd_pull(PIPE, PATH, weight_kn_m=0, friction=0.25, tail_tension_kn=50)
    expected = 50 * math.exp(0.25 * 2 * math.asin(0.6))
    assert result["required_pull_kn"] == pytest.approx(expected)
    assert result["pipe_head_tension_kn"] == pytest.approx(expected)
    assert result["friction_kn"] == pytest.approx(expected - 50)
    # E*r/R = 200000 * 0.25 / 1000 = 50 MPa. Axial includes friction once.
    axial = expected * 1e3 / AREA / 1e6
    assert result["sections"][-2]["axial_mpa"] == pytest.approx(axial)
    assert result["peak_combined_stress_mpa"] == pytest.approx(50 + axial)


def test_hdd_buoyant_pipe_peaks_inside_exit_arc():
    result = hdd_pull(PIPE, PATH, weight_kn_m=-1, friction=0, fluid_drag_kn_m=0.2)
    length = 230 + 2000 * math.asin(0.6)
    assert result["path_length_m"] == pytest.approx(length)
    assert result["gravity_kn"] == -30
    assert result["fluid_drag_kn"] == pytest.approx(0.2 * length)
    assert result["pipe_head_tension_kn"] == pytest.approx(0.2 * length - 30)
    # dT/ds = 0.2 - sin(theta) vanishes inside the ascending bend.
    theta = math.asin(0.2)
    to_peak = 50 + 1000 * math.asin(0.6) + 80 + 1000 * theta
    depth = 230 - 1000 * (1 - math.cos(theta))
    assert result["required_pull_kn"] == pytest.approx(depth + 0.2 * to_peak)
    assert (
        result["sections"][-2]["peak_tension_kn"]
        > result["sections"][2]["end_tension_kn"]
    )


@pytest.mark.parametrize("weight", [1, -1])
def test_hdd_friction_opposes_motion_for_either_contact_side(weight):
    result = hdd_pull(PIPE, PATH, weight_kn_m=weight, friction=0.2, tail_tension_kn=300)
    # On the first tangent, normal weight acts over 40 m horizontal projection.
    assert result["sections"][0]["end_tension_kn"] == pytest.approx(
        300 + 8 - 30 * weight
    )
    # The entry bend stays on one contact side in both cases. Its exact
    # balance is T' + bT = Rw(sin(theta) + b cos(theta)), b = +/- friction.
    b = 0.2 * weight
    angle = math.asin(0.6)

    def particular(theta):
        return (
            1000
            * weight
            * ((b**2 - 1) * math.cos(theta) + 2 * b * math.sin(theta))
            / (1 + b**2)
        )

    initial = 308 - 30 * weight
    expected = particular(0) + (initial - particular(-angle)) * math.exp(-b * angle)
    assert result["sections"][1]["end_tension_kn"] == pytest.approx(expected)
    assert result["friction_kn"] > 0
    assert result["pipe_head_tension_kn"] == pytest.approx(
        300 + 30 * weight + result["friction_kn"]
    )


def test_hdd_rejects_compression_even_with_positive_arc_end_tensions():
    # Entry arc starts at 35 kN and ends above 28 kN, dipping below zero in between.
    with pytest.raises(ValueError, match="entry_arc requires compression"):
        hdd_pull(
            PIPE,
            PATH,
            weight_kn_m=1,
            friction=0,
            fluid_drag_kn_m=0.3,
            tail_tension_kn=50,
        )


@pytest.mark.parametrize(
    "change",
    [
        {"depth_m": 199},
        {"horizontal_span_m": 1319},
        {"entry_angle_deg": 0},
        {"exit_angle_deg": 90},
        {"bend_radius_m": -1},
        {"exit_elevation_m": math.nan},
    ],
)
def test_infeasible_hdd_profile(change):
    with pytest.raises(ValueError):
        replace(PATH, **change).sections()


@pytest.mark.parametrize(
    "change",
    [
        {"weight_kn_m": math.nan},
        {"fluid_drag_kn_m": -1},
        {"friction": math.inf},
        {"tail_tension_kn": -1},
    ],
)
def test_invalid_hdd_load(change):
    with pytest.raises(ValueError):
        hdd_pull(PIPE, PATH, **({"weight_kn_m": 0, "friction": 0.1} | change))


def test_beach_roller_resistance_and_local_stress_precede_winch_losses():
    route = [
        RouteSegment(50, 2, 0.05, rise_m=30, bend_radius_m=500, roller_spacing_m=10),
        RouteSegment(100, 2, 0.5),
    ]
    result = pull_in(route, pipe=PIPE, efficiency=0.8, tail_tension_kn=10)
    # First segment: N = 80 kN, rolling resistance = 4 kN, gravity = 60 kN.
    assert result["segment_end_tensions_kn"] == pytest.approx([74, 174])
    assert result["winch_demand_kn"] == pytest.approx(217.5)
    beach, straight = result["segment_stresses"]
    # Roller moment = (80/50) * 10^2 / 8 = 20 kNm. Local E*r/R = 100 MPa.
    assert beach["bending_mpa"] == pytest.approx(100 + 20e3 / SECTION_MODULUS / 1e6)
    assert beach["axial_mpa"] == pytest.approx(74e3 / AREA / 1e6)
    assert straight["combined_mpa"] == pytest.approx(174e3 / AREA / 1e6)
    assert result["peak_combined_stress_mpa"] == beach["combined_mpa"]


def test_downhill_stress_uses_higher_start_tension():
    result = pull_in([RouteSegment(10, 2, 0, rise_m=-3)], pipe=PIPE, tail_tension_kn=10)
    assert result["pipe_head_tension_kn"] == 4
    assert result["peak_combined_stress_mpa"] == pytest.approx(10e3 / AREA / 1e6)


@pytest.mark.parametrize(
    "pipe, segment",
    [
        (None, RouteSegment(5, 2, 0, bend_radius_m=300)),
        (PIPE, RouteSegment(5, 2, 0, roller_spacing_m=6)),
        (PIPE, RouteSegment(5, 2, 0, bend_radius_m=0)),
        (PIPE, RouteSegment(5, 2, 0, bend_radius_m=math.nan)),
    ],
)
def test_invalid_beach_geometry(pipe, segment):
    with pytest.raises(ValueError):
        pull_in([segment], pipe=pipe)


def test_flooding_and_released_buoyancy_aids_change_weight_along_route():
    flooded = (7850 - 1025) * AREA * 9.80665 / 1000
    water = 1025 * math.pi * 0.24**2 * 9.80665 / 1000
    profile = flotation_profile(
        PIPE,
        [
            BuoyancySegment(40),
            BuoyancySegment(10, 0.5, 0.2),
            BuoyancySegment(20, 1, flooded),
            BuoyancySegment(30, 1),
        ],
    )
    assert [s["start_m"] for s in profile] == [0, 40, 50, 70]
    assert [s["end_m"] for s in profile] == [40, 50, 70, 100]
    assert [s["net_weight_kn_m"] for s in profile] == pytest.approx(
        [flooded - water, flooded - water / 2 - 0.2, 0, flooded]
    )
    assert [s["state"] for s in profile] == [
        "floating",
        "floating",
        "neutral",
        "sinking",
    ]


def test_cwc_total_thickness_recovers_target_including_extra_displacement():
    # Choose the target independently for a 50 mm annulus, 25% flooded in fresh water.
    mass = 7850 * AREA + 3000 * math.pi * (0.3**2 - 0.25**2)
    target = (mass + 250 * math.pi * 0.24**2 - 1000 * math.pi * 0.3**2) * 9.80665 / 1000
    thickness = required_cwc_thickness_m(
        replace(PIPE, cwc_thickness_m=0.02),
        target_weight_kn_m=target,
        flood_fraction=0.25,
        water_density_kg_m3=1000,
    )
    assert thickness == pytest.approx(0.05)
    coated = replace(PIPE, cwc_thickness_m=thickness)
    segment = BuoyancySegment(10, 0.25, water_density_kg_m3=1000)
    assert flotation_profile(coated, [segment])[0]["net_weight_kn_m"] == pytest.approx(
        target
    )
    assert required_cwc_thickness_m(PIPE, target_weight_kn_m=0, flood_fraction=1) == 0


def test_impossible_coating_and_invalid_flooding():
    with pytest.raises(ValueError, match="denser"):
        required_cwc_thickness_m(
            replace(PIPE, cwc_density_kg_m3=1000), target_weight_kn_m=1
        )
    with pytest.raises(ValueError):
        flotation_profile(PIPE, [])
    with pytest.raises(ValueError):
        BuoyancySegment(5, buoyancy_kn_m=-1)
    for fraction in [-0.1, math.nan, 1.01]:
        with pytest.raises(ValueError):
            BuoyancySegment(5, fraction)
        with pytest.raises(ValueError):
            required_cwc_thickness_m(
                PIPE, target_weight_kn_m=1, flood_fraction=fraction
            )


@pytest.mark.parametrize(
    "change",
    [
        {"wall_thickness_m": 0.25},
        {"steel_density_kg_m3": math.inf},
        {"youngs_modulus_mpa": 0},
        {"cwc_thickness_m": -0.01},
    ],
)
def test_reject_invalid_pipe(change):
    with pytest.raises(ValueError):
        replace(PIPE, **change)


def trench_case(**changes):
    inputs = dict(
        length_m=100,
        depth_m=2,
        bottom_width_m=1,
        side_slope_h_v=2,
        soil_friction_angle_deg=45,
        required_slope_fos=1.5,
        lowering_span_m=10,
        weight_kn_m=2,
    )
    return open_cut(replace(PIPE, cwc_thickness_m=0.05), **(inputs | changes))


def test_open_cut_slope_lowering_and_backfill():
    result = trench_case()
    assert result["slope_fos"] == pytest.approx(2)
    assert result["slope_stable"]
    assert result["cover_m"] == pytest.approx(1.4)
    assert result["top_width_m"] == 9
    assert result["excavation_volume_m3"] == 1000
    assert result["backfill_volume_m3"] == pytest.approx(1000 - 9 * math.pi)
    # Two supports carry 20 kN. The steel alone resists 25 kNm.
    assert result["lowering_end_reaction_kn"] == 10
    assert result["lowering_stress_mpa"] == pytest.approx(25e3 / SECTION_MODULUS / 1e6)
    assert not trench_case(side_slope_h_v=1)["slope_stable"]


def test_slope_accepts_equality_despite_roundoff_in_tangent():
    assert trench_case(required_slope_fos=2)["slope_stable"]
    assert not trench_case(required_slope_fos=2.0001)["slope_stable"]


@pytest.mark.parametrize(
    "change",
    [
        {"depth_m": 0.59},
        {"bottom_width_m": 0.5},
        {"soil_friction_angle_deg": 90},
        {"lowering_span_m": 101},
        {"weight_kn_m": math.nan},
        {"side_slope_h_v": 0},
        {"required_slope_fos": 0.5},
    ],
)
def test_invalid_trench(change):
    with pytest.raises(ValueError):
        trench_case(**change)


@pytest.fixture
def options():
    return dict(
        required_cover_m=0,
        surface_disturbance_allowed=True,
        allowable_stress_mpa=150,
        surface=pull_in([RouteSegment(100, 2, 0.25)], pipe=PIPE, capacity_kn=50),
        trench=trench_case(),
        hdd=hdd_pull(PIPE, PATH, weight_kn_m=0, friction=0.25, tail_tension_kn=50),
        hdd_site_suitable=True,
        available_hdd_pull_kn=100,
    )


@pytest.mark.parametrize(
    "conditions, expected",
    [
        ({}, "surface_pull_in"),
        ({"required_cover_m": 1}, "open_cut"),
        ({"required_cover_m": 1.5}, "hdd"),
        ({"surface_disturbance_allowed": False}, "hdd"),
        ({"surface_disturbance_allowed": False, "hdd_site_suitable": False}, None),
        ({"surface_disturbance_allowed": False, "available_hdd_pull_kn": 40}, None),
        ({"allowable_stress_mpa": 1}, None),
    ],
)
def test_choice_uses_site_and_computed_limits(options, conditions, expected):
    result = recommend_method(**(options | conditions))
    assert result["recommended_method"] == expected
    if expected is None:
        assert all(result["exclusions"].values())


def test_unassessed_or_failed_cases_do_not_receive_recommendations(options):
    options.update(
        surface=pull_in([RouteSegment(10, 1, 0.25)]),
        trench=trench_case(side_slope_h_v=0.5, weight_kn_m=-2),
        available_hdd_pull_kn=None,
    )
    result = recommend_method(**options)
    assert result["eligible_methods"] == []
    assert (
        "Stress limit exceeded or stress unknown"
        in result["exclusions"]["surface_pull_in"]
    )
    assert "Insufficient slope safety factor" in result["exclusions"]["open_cut"]
    assert options["trench"]["lowering_end_reaction_kn"] == -10
    assert "Pipe cannot settle under its own weight" in result["exclusions"]["open_cut"]
    assert "HDD pull capacity exceeded or unknown" in result["exclusions"]["hdd"]


def test_only_supplied_cases_considered_and_capacity_checked(options):
    options.update(
        surface=pull_in([RouteSegment(100, 2, 0.3)], pipe=PIPE, capacity_kn=59),
        trench=None,
        hdd=None,
    )
    assert recommend_method(**options)["recommended_method"] is None


@pytest.mark.parametrize(
    "change",
    [
        {"hdd_site_suitable": "false"},
        {"surface_disturbance_allowed": "false"},
        {"required_cover_m": -1},
        {"available_hdd_pull_kn": math.nan},
        {"allowable_stress_mpa": 0},
    ],
)
def test_invalid_site_conditions(options, change):
    with pytest.raises(ValueError):
        recommend_method(**(options | change))
