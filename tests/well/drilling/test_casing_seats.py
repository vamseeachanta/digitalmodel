# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Synthetic hand checks for the vertical, static screen in issue #3842.

All inputs are synthetic examples, not field data or standard-derived limits.
"""

from dataclasses import replace
import math

import numpy as np
import pytest

from digitalmodel.well.drilling.casing_seats import (
    SCREENING_BASIS,
    CasingPressureProfile,
    InfluxAboveShoeRefused,
    _differences,
    _top_down_rows,
    compare_seat_methods,
    kick_tolerance,
    select_casing_seats,
)
from digitalmodel.well.drilling.dual_gradient import (
    DrillingWindow,
    DualGradientScreen,
)


def profile(**overrides):
    inputs = dict(
        depths_ft=(0.0, 6000.0, 12000.0),
        pore_ppg=(9.0, 9.0, 15.0),
        fracture_ppg=(11.0, 14.6, 17.6),
        basis="Synthetic piecewise-linear example from issue #3842",
    )
    inputs.update(overrides)
    return CasingPressureProfile(**inputs)


def selection(pressure_profile=None, **overrides):
    inputs = dict(
        td_ft=12000.0,
        trip_margin_ppg=0.5,
        kick_margin_ppg=0.5,
        trip_margin_basis="Synthetic trip allowance",
        kick_margin_basis="Synthetic shoe allowance",
    )
    inputs.update(overrides)
    return select_casing_seats(pressure_profile or profile(), **inputs)


def tolerance(section=None, **overrides):
    inputs = dict(
        influx_density_ppg=2.0,
        hole_diameter_in=8.5,
        pipe_diameter_in=5.0,
        design_kick_intensity_ppg=0.0,
        minimum_volume_bbl=10.0,
        influx_density_basis="Synthetic gas influx density",
        kick_intensity_basis="Synthetic swabbed influx",
        minimum_volume_basis="Synthetic acceptance threshold",
    )
    inputs.update(overrides)
    return kick_tolerance(section or selection().sections[0], **inputs)


def test_issue_hand_check_seats_and_governing_criteria():
    result = selection()
    assert result.seat_depths_ft == pytest.approx((8800.0, 3000.0))
    assert [s.bottom_ft for s in result.sections] == pytest.approx(
        [12000.0, 8800.0, 3000.0]
    )
    assert [s.mud_weight_ppg for s in result.sections] == pytest.approx(
        [15.5, 12.3, 9.5]
    )
    assert [s.required_fracture_ppg for s in result.sections] == pytest.approx(
        [16.0, 12.8, 10.0]
    )
    assert [s.criterion for s in result.sections] == [
        "fracture_gradient", "fracture_gradient", "profile_top"
    ]
    assert result.profile.basis == profile().basis
    assert result.trip_margin_basis == "Synthetic trip allowance"
    assert result.kick_margin_basis == "Synthetic shoe allowance"


def test_issue_swabbed_kick_hand_check():
    result = tolerance()
    assert result.shoe_margin_psi == pytest.approx(228.8)
    assert result.zero_volume_kick_intensity_ppg == pytest.approx(11 / 30)
    assert result.influx_height_ft == pytest.approx(8800 / 27)
    assert result.annular_capacity_bbl_ft == pytest.approx(47.25 / 1029.4)
    # The hand example states volume to one decimal place.
    assert result.volume_bbl == pytest.approx(15.0, abs=0.05)
    assert result.status == "meets minimum volume"
    assert result.screening_basis == SCREENING_BASIS
    assert result.passes
    assert result.kick_intensity_basis == "Synthetic swabbed influx"
    assert result.minimum_volume_basis == "Synthetic acceptance threshold"
    assert result.design_kick_intensity_ppg == 0.0
    assert result.minimum_volume_bbl == 10.0


def test_issue_design_kick_has_no_tolerance_even_at_zero_minimum():
    result = tolerance(design_kick_intensity_ppg=0.5, minimum_volume_bbl=0.0)
    assert result.influx_height_ft == 0.0
    assert result.volume_bbl == 0.0
    assert result.status == "no tolerance"
    assert not result.passes


def test_zero_height_boundary_and_volume_acceptance_are_distinct():
    zero = tolerance(design_kick_intensity_ppg=11 / 30)
    assert zero.status == "no tolerance"
    below = tolerance(minimum_volume_bbl=20.0)
    assert below.volume_bbl > 0.0
    assert below.status == "below minimum volume"
    assert not below.passes
    assert tolerance(minimum_volume_bbl=below.volume_bbl).passes


@pytest.mark.parametrize("top_ft", [0.0, 1000.0])
def test_terminal_interval_without_a_selected_shoe_is_rejected(top_ft):
    terminal = selection(profile(depths_ft=(top_ft, 6000.0, 12000.0))).sections[-1]
    assert terminal.criterion == "profile_top"
    with pytest.raises(ValueError, match="selected casing seat"):
        tolerance(terminal)


def test_all_selected_sections_can_be_checked_independently():
    design = selection()
    checks = [tolerance(section) for section in design.sections
              if section.criterion == "fracture_gradient"]
    assert len(checks) == len(design.seat_depths_ft) == 2
    assert checks[1].zero_volume_kick_intensity_ppg == pytest.approx(15 / 88)


def test_fracture_trough_controls_even_when_top_exceeds_requirement():
    p = profile(
        depths_ft=(0.0, 2000.0, 4000.0, 6000.0),
        pore_ppg=(9.0, 9.0, 9.0, 12.0),
        fracture_ppg=(15.0, 15.0, 11.0, 17.0),
    )
    result = selection(p, td_ft=6000.0)
    assert result.seat_depths_ft == pytest.approx((4000 + 2000 / 3,))
    assert result.sections[0].required_fracture_ppg == 13.0


def test_last_upward_crossing_controls_multiple_fracture_troughs():
    p = profile(
        depths_ft=(0.0, 1000.0, 2000.0, 3000.0, 4000.0),
        pore_ppg=(9.0, 9.0, 9.0, 9.0, 12.0),
        fracture_ppg=(11.0, 15.0, 11.0, 15.0, 17.0),
    )
    assert selection(p, td_ft=4000.0).seat_depths_ft == pytest.approx((2500.0,))


def test_td_inside_a_segment_and_top_equality():
    result = selection(td_ft=10000.0)
    assert result.sections[0].shoe_ft == pytest.approx(5000.0)
    assert result.sections[0].mud_weight_ppg == pytest.approx(13.5)
    p = profile(pore_ppg=(10.0, 10.0, 10.0))
    assert selection(p).seat_depths_ft == ()
    assert selection(p).sections[0].criterion == "profile_top"


def test_profile_copies_lists_and_does_not_extrapolate():
    depths = [0.0, 6000.0, 12000.0]
    p = profile(depths_ft=depths)
    depths[1] = 7000.0
    assert p.depths_ft == (0.0, 6000.0, 12000.0)
    assert p.pore_at(8800.0) == pytest.approx(11.8)
    assert p.fracture_at(8800.0) == pytest.approx(16.0)
    for depth in (-1.0, 12001.0, math.nan, math.inf):
        with pytest.raises(ValueError):
            p.pore_at(depth)
        with pytest.raises(ValueError):
            p.fracture_at(depth)


@pytest.mark.parametrize("overrides", [
    {"depths_ft": ()},
    {"depths_ft": (0.0,)},
    {"depths_ft": (0.0, 6000.0, 6000.0)},
    {"depths_ft": (0.0, 12000.0, 6000.0)},
    {"depths_ft": (-1.0, 6000.0, 12000.0)},
    {"depths_ft": (0.0, math.nan, 12000.0)},
    {"pore_ppg": (9.0, 10.0)},
    {"pore_ppg": (9.0, -1.0, 15.0)},
    {"pore_ppg": (9.0, math.inf, 15.0)},
    {"fracture_ppg": (11.0, 8.0, 17.6)},
    {"fracture_ppg": (11.0, math.nan, 17.6)},
    {"basis": " "},
    {"basis": None},
])
def test_invalid_profiles_are_rejected(overrides):
    with pytest.raises(ValueError):
        profile(**overrides)


@pytest.mark.parametrize("overrides", [
    {"td_ft": 0.0},
    {"td_ft": 13000.0},
    {"td_ft": math.nan},
    {"trip_margin_ppg": -0.1},
    {"kick_margin_ppg": -0.1},
    {"trip_margin_ppg": math.inf},
    {"kick_margin_ppg": math.nan},
    {"trip_margin_basis": ""},
    {"kick_margin_basis": " "},
])
def test_invalid_selection_inputs_are_rejected(overrides):
    with pytest.raises(ValueError):
        selection(**overrides)


def test_impossible_bottom_window_is_rejected():
    with pytest.raises(ValueError, match="bottom"):
        selection(kick_margin_ppg=3.0)


def test_zero_length_section_is_rejected_instead_of_repeating_forever():
    p = profile(pore_ppg=(9.0, 9.0, 16.6))
    with pytest.raises(ValueError, match="progress"):
        selection(p)


def test_nonmonotone_pore_profile_cannot_silently_underbalance_a_section():
    p = profile(pore_ppg=(9.0, 14.5, 10.0))
    with pytest.raises(ValueError, match="pore"):
        selection(p)


@pytest.mark.parametrize("peak_ppg", [10.1, 10.3, 10.5])
def test_internal_pore_peak_cannot_erode_the_stated_trip_margin(peak_ppg):
    # MW = 10.0 + 0.5 = 10.5; a 10.3 peak leaves only 0.2 ppg.
    p = profile(pore_ppg=(9.0, peak_ppg, 10.0))
    with pytest.raises(ValueError, match="trip margin"):
        selection(p)


def test_internal_pore_peak_may_equal_bottom_pore_with_full_trip_margin():
    p = profile(pore_ppg=(9.0, 10.0, 10.0))
    result = selection(p)
    assert len(result.sections) == 1
    assert result.sections[0].mud_weight_ppg == 10.5
    assert result.sections[0].mud_weight_ppg - p.pore_at(6000.0) == 0.5


def test_interpolated_shoe_boundary_cannot_erode_the_trip_margin():
    p = profile(pore_ppg=(9.8, 9.0, 10.0))
    # The first shoe is at 4166.7 ft; the next is at 2907.4 ft, where
    # pore = 9.412 ppg exceeds pore(4166.7) = 9.244 ppg and erodes the margin.
    with pytest.raises(ValueError, match="trip margin"):
        selection(p, kick_margin_ppg=3.0)


def test_near_parallel_profiles_stop_at_explicit_computation_limit():
    p = profile(
        depths_ft=(0.0, 12000.0),
        pore_ppg=(9.0, 21.0),
        fracture_ppg=(9.999999, 22.000011),
    )
    with pytest.raises(ValueError, match="max_sections"):
        selection(p, max_sections=20)


@pytest.mark.parametrize("limit", [0, -1, 1.5, True])
def test_section_computation_limit_must_be_a_positive_integer(limit):
    with pytest.raises(ValueError, match="max_sections"):
        selection(max_sections=limit)


@pytest.mark.parametrize("overrides", [
    {"influx_density_ppg": 15.5},
    {"influx_density_ppg": 16.0},
    {"influx_density_ppg": -1.0},
    {"influx_density_ppg": math.nan},
    {"hole_diameter_in": 5.0},
    {"hole_diameter_in": math.inf},
    {"pipe_diameter_in": 0.0},
    {"pipe_diameter_in": -1.0},
    {"design_kick_intensity_ppg": -0.1},
    {"design_kick_intensity_ppg": math.nan},
    {"minimum_volume_bbl": -1.0},
    {"minimum_volume_bbl": math.inf},
    {"kick_intensity_basis": " "},
    {"minimum_volume_basis": None},
    {"influx_density_basis": ""},
])
def test_invalid_kick_inputs_are_rejected(overrides):
    with pytest.raises(ValueError):
        tolerance(**overrides)


@pytest.mark.parametrize("overrides", [
    {"shoe_ft": -1.0},
    {"shoe_ft": 12000.0},
    {"bottom_ft": math.inf},
    {"mud_weight_ppg": 0.0},
    {"fracture_at_shoe_ppg": math.nan},
    {"criterion": "unrecognised"},
])
def test_invalid_manual_sections_are_rejected(overrides):
    with pytest.raises(ValueError):
        tolerance(replace(selection().sections[0], **overrides))


def test_influx_taller_than_open_section_is_refused_with_hand_check():
    # Shoe 11,900 ft, bottom 12,000 ft, FG_shoe 16.0, MW 15.5, influx 2.0 ppg,
    # KI 0 (review finding 1 of PR #3864).
    # Formula height H = 11,900 x 0.5 / 13.5 = 440.7 ft > open section 100 ft.
    # P_form = 0.052 x 15.5 x 12,000 = 9,672.0 psi.
    # Open section full of influx: P_shoe = 9,672.0 - 0.052 x 2.0 x 100
    #   = 9,661.6 psi; P_frac = 0.052 x 16.0 x 11,900 = 9,900.8 psi.
    # The previous capped volume, 100 x 0.04590 = 4.59 bbl, failed a 10 bbl
    # minimum although the shoe holds 239.2 psi margin at any volume.
    section = replace(selection().sections[0], shoe_ft=11900.0)
    with pytest.raises(InfluxAboveShoeRefused) as refused:
        tolerance(section)
    err = refused.value
    assert isinstance(err, ValueError)
    assert err.formula_height_ft == pytest.approx(440.7, abs=0.05)
    assert err.open_section_ft == pytest.approx(100.0)
    assert err.shoe_pressure_filled_psi == pytest.approx(9661.6)
    assert err.shoe_fracture_pressure_psi == pytest.approx(9900.8)
    assert err.margin_filled_psi == pytest.approx(239.2)


def test_casing_geometry_above_the_shoe_gives_no_breakdown_volume():
    # The alternative, H x capacity with casing capacity above the shoe,
    # would report a limit at H = 440.7 ft. With the bubble top 340.7 ft
    # inside the casing the shoe is still inside the influx and sees the same
    # 9,661.6 psi, below 9,900.8 psi: no breakdown at that volume, so no
    # geometry above the shoe turns H into a limit. Hence the refusal.
    p_form = 0.052 * 15.5 * 12000.0
    bubble_top = 12000.0 - 11900.0 * 0.5 / 13.5
    assert bubble_top == pytest.approx(11559.3, abs=0.05)
    shoe_pressure = p_form - 0.052 * 2.0 * (12000.0 - 11900.0)
    assert shoe_pressure == pytest.approx(9661.6)
    assert shoe_pressure < 0.052 * 16.0 * 11900.0


def test_influx_reaching_the_shoe_exactly_is_refused():
    section = replace(selection().sections[0], shoe_ft=100.0, bottom_ft=200.0)
    # H = 100 x (16 - 15.5) / (15.5 - 15) = 100 ft = open section.
    # P_shoe filled = 0.052 x (15.5 x 200 - 15 x 100) = 83.2 psi = P_frac.
    with pytest.raises(InfluxAboveShoeRefused) as refused:
        tolerance(section, influx_density_ppg=15.0)
    assert refused.value.margin_filled_psi == pytest.approx(0.0, abs=1e-9)


def test_positive_kick_intensity_filling_the_open_section_is_refused():
    section = replace(selection().sections[0], shoe_ft=11900.0)
    # 5,950 - 12,000 x 0.1 = 4,750 ft*ppg; H = 351.9 ft > 100 ft.
    # P_form = 0.052 x 15.6 x 12,000 = 9,734.4 psi; filled shoe 9,724.0 psi.
    with pytest.raises(InfluxAboveShoeRefused) as refused:
        tolerance(section, design_kick_intensity_ppg=0.1)
    assert refused.value.formula_height_ft == pytest.approx(351.85, abs=0.01)
    assert refused.value.shoe_pressure_filled_psi == pytest.approx(9724.0)
    assert refused.value.margin_filled_psi == pytest.approx(176.8)


def test_short_section_still_fails_when_pressure_limits_height_below_shoe():
    section = replace(selection().sections[0], shoe_ft=11900.0)
    result = tolerance(section, design_kick_intensity_ppg=0.4)
    # H = (5950 - 12000 * 0.4) / 13.5 = 85.2 ft, below B - S = 100 ft.
    assert result.influx_height_ft == pytest.approx(85.2, abs=0.05)
    assert result.volume_bbl < result.minimum_volume_bbl
    assert result.status == "below minimum volume"
    assert not result.passes


def test_overweight_mud_reports_no_tolerance():
    section = replace(selection().sections[0], mud_weight_ppg=17.0, required_fracture_ppg=17.5)
    result = tolerance(section)
    assert result.shoe_margin_psi < 0.0
    assert result.status == "no tolerance"


def test_conversion_rounding_against_geometric_unit_definitions():
    # 12 in/ft, 231 in3/US gal and 42 gal/bbl independently define capacity.
    exact_capacity = math.pi / 4 * (8.5 ** 2 - 5 ** 2) * 12 / (231 * 42)
    assert tolerance().annular_capacity_bbl_ft == pytest.approx(
        exact_capacity, rel=5e-5
    )
    # Weight density / 144 in2/ft2 gives 12/231 psi/ft per lb/gal.
    exact_margin = 12 / 231 * 8800 * 0.5
    assert tolerance().shoe_margin_psi == pytest.approx(exact_margin, rel=0.0011)


# -- top-down against bottom-up, same profile --------------------------------
# Synthetic shallow-water well: air gap 75 ft + water 925 ft = mud line
# 1,000 ft RKB. The issue #3842 profile shape starts at the mud line.
CMP_DEPTHS = (1000.0, 6000.0, 12000.0)
CMP_PORE = (9.0, 9.0, 15.0)
CMP_FRACTURE = (11.6, 14.6, 17.6)


def comparison_inputs(**screen_overrides):
    sel = selection(profile(depths_ft=CMP_DEPTHS, pore_ppg=CMP_PORE,
                            fracture_ppg=CMP_FRACTURE))
    screen_inputs = dict(
        water_depth_ft=925.0,
        air_gap_ft=75.0,
        window=DrillingWindow(depths_ft=list(CMP_DEPTHS),
                              pore_emw_ppg=list(CMP_PORE),
                              fracture_emw_ppg=list(CMP_FRACTURE)),
        kick_margin_ppg=0.5,
        fracture_margin_ppg=0.5,
    )
    screen_inputs.update(screen_overrides)
    return sel, DualGradientScreen(**screen_inputs)


def test_methods_differ_with_governing_criteria_hand_check():
    sel, screen = comparison_inputs()
    result = compare_seat_methods(sel, screen, step_ft=250.0)
    # Bottom-up: as the issue case; the profile above 3,000 ft holds 10.0 ppg.
    assert [r.seat_ft for r in result.bottom_up] == pytest.approx(
        [1000.0, 3000.0, 8800.0])
    assert [r.criterion for r in result.bottom_up] == [
        "profile_top", "fracture_gradient", "fracture_gradient"]
    # Top-down, grid from 1,250 ft in 250 ft steps, bounds pore+0.5, FG-0.5:
    # section 1: FG limit at 1,250 ft = 11.0 + 0.75 - 0.5 = 11.25 ppg;
    #   pore + 0.5 = 9.5 + (D - 6,000)/1,000 <= 11.25 gives D <= 7,750 ft.
    # section 2 from 8,000 ft is also held at the 7,750 ft shoe:
    #   FG limit 14.6 + 0.0005*1,750 - 0.5 = 14.975 ppg; D <= 11,475 ft,
    #   last grid depth 11,250 ft, MW = 9.5 + 5.25 = 14.75 ppg.
    # section 3: 11,500 ft to TD, MW = 15.5 ppg; the 11,250 ft shoe
    #   limit is 14.6 + 0.0005*5,250 - 0.5 = 16.725 ppg.
    assert [r.seat_ft for r in result.top_down] == [7750.0, 11250.0, 12000.0]
    assert [r.section_top_ft for r in result.top_down] == [1250.0, 8000.0, 11500.0]
    assert [r.mud_weight_ppg for r in result.top_down] == pytest.approx(
        [11.25, 14.75, 15.5])
    assert [r.criterion for r in result.top_down] == [
        "pore_side", "pore_side", "td"]
    assert "11.50 ppg" in result.top_down[0].reason
    assert "11.25 ppg at 1,250 ft" in result.top_down[0].reason
    assert "14.97 ppg at 7,750 ft" in result.top_down[1].reason
    assert len(result.differences) == 4
    assert result.differences[0].startswith("top-down seat 7,750 ft")
    assert "nearest bottom-up seat is 8,800 ft" in result.differences[0]
    assert any(d.startswith("bottom-up seat 3,000 ft") for d in result.differences)
    assert result.screening_basis == SCREENING_BASIS


def test_shared_shoe_with_disjoint_open_windows_reports_both_depths():
    p = profile(depths_ft=(5000, 5500, 6000), pore_ppg=(8, 8.5, 9.5),
                fracture_ppg=(9.6, 9.7, 10.7))
    sel = selection(p, td_ft=6000, trip_margin_ppg=0.3, kick_margin_ppg=0.3)
    screen = DualGradientScreen(
        water_depth_ft=5000, air_gap_ft=0,
        window=DrillingWindow(depths_ft=p.depths_ft, pore_emw_ppg=p.pore_ppg,
                              fracture_emw_ppg=p.fracture_ppg),
    )
    # Pore + 0.3 and fracture - 0.3 leave two open but disjoint bands.
    assert screen.mud_weight_bounds("conventional", 5500) == pytest.approx((8.8, 9.4))
    assert screen.mud_weight_bounds("conventional", 6000) == pytest.approx((9.8, 10.4))
    result = compare_seat_methods(sel, screen, step_ft=np.int32(500))
    seat, row = result.top_down
    assert seat.seat_ft == 5500
    # FG = 9.5 + 0.3 + 0.3 = 10.1 ppg, 0.4 of the way from 5500 to 6000 ft.
    assert sel.seat_depths_ft == pytest.approx((5700,))
    assert row.criterion == "interval_infeasible"
    assert "9.80 ppg at 6,000 ft" in row.reason
    assert "9.40 ppg at 5,500 ft" in row.reason
    note, = result.differences
    assert "top-down design is infeasible" in note
    assert row.reason in note
    assert "seat count" not in note


def test_locally_closed_window_identifies_one_governing_depth():
    # Bottom-up selection refuses a closed TD, so inspect the top-down row.
    screen = DualGradientScreen(
        water_depth_ft=5000, air_gap_ft=0,
        window=DrillingWindow(depths_ft=[5000, 5500], pore_emw_ppg=[8, 9.5],
                              fracture_emw_ppg=[9.6, 9.7]),
    )
    row, = _top_down_rows(screen, 500)
    assert row.criterion == "window_closed"
    assert "9.80 ppg at 5,500 ft" in row.reason
    assert "9.40 ppg at 5,500 ft" in row.reason
    note, = _differences((), (row,), 5500, 500)
    assert "top-down design is infeasible" in note
    assert row.reason in note


def test_methods_agree_when_single_section_reaches_td():
    flat = dict(depths_ft=(1000.0, 4000.0), pore_ppg=(9.0, 9.0),
                fracture_ppg=(14.0, 14.0))
    sel = selection(profile(**flat), td_ft=4000.0)
    screen = DualGradientScreen(
        water_depth_ft=925.0, air_gap_ft=75.0,
        window=DrillingWindow(depths_ft=list(flat["depths_ft"]),
                              pore_emw_ppg=list(flat["pore_ppg"]),
                              fracture_emw_ppg=list(flat["fracture_ppg"])),
        kick_margin_ppg=0.5, fracture_margin_ppg=0.5)
    result = compare_seat_methods(sel, screen, step_ft=500.0)
    assert [r.criterion for r in result.top_down] == ["td"]
    assert sel.seat_depths_ft == ()
    assert result.differences[0].startswith("seats agree")


@pytest.mark.parametrize("change, match", [
    ({"kick_margin_ppg": 0.3}, "margins"),
    ({"fracture_margin_ppg": 0.3}, "margins"),
    ({"window": DrillingWindow(depths_ft=list(CMP_DEPTHS),
                               pore_emw_ppg=[9.0, 9.0, 14.0],
                               fracture_emw_ppg=list(CMP_FRACTURE))}, "differ"),
    ({"water_depth_ft": 800.0}, "mud line"),
])
def test_comparison_refusals(change, match):
    sel, screen = comparison_inputs(**change)
    with pytest.raises(ValueError, match=match):
        compare_seat_methods(sel, screen, step_ft=250.0)


def test_comparison_refuses_different_td_and_bad_step():
    sel, screen = comparison_inputs()
    shallow = select_casing_seats(
        sel.profile, td_ft=10000.0, trip_margin_ppg=0.5, kick_margin_ppg=0.5,
        trip_margin_basis="Synthetic trip allowance",
        kick_margin_basis="Synthetic shoe allowance")
    with pytest.raises(ValueError, match="TD"):
        compare_seat_methods(shallow, screen, step_ft=250.0)
    for step in (0.0, -250.0, math.nan):
        with pytest.raises(ValueError, match="grid step"):
            compare_seat_methods(sel, screen, step_ft=step)


def test_difference_summary_refuses_invalid_depth_or_step():
    sel, screen = comparison_inputs()
    report = compare_seat_methods(sel, screen, step_ft=np.int32(250))
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, 0, -1,
                np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises((TypeError, ValueError), match="TD"):
            _differences(report.bottom_up, report.top_down, bad, 250)
        with pytest.raises((TypeError, ValueError), match="grid step"):
            _differences(report.bottom_up, report.top_down, sel.td_ft, bad)


def test_committed_synthetic_example_reports_both_methods():
    import runpy
    from pathlib import Path

    root = Path(__file__).resolve().parents[3]
    example = runpy.run_path(str(root / "examples/well/casing_seats.py"))
    out = example["worked_example"]()
    assert [r["seat_ft"] for r in out["bottom_up"]] == [1000.0, 3000.0, 8800.0]
    assert [r["seat_ft"] for r in out["top_down"]] == [7750.0, 11250.0, 12000.0]
    # 3,000 to 8,800 ft, KI 0: H = 3,000 x 0.5 / 10.3 = 145.6 ft;
    # capacity (12.25^2 - 5^2) / 1029.4 = 0.12149 bbl/ft, volume 17.7 bbl.
    rows = {(r["shoe_ft"], r["design_kick_intensity_ppg"]): r
            for r in out["kick_tolerance"]}
    assert rows[(3000.0, 0.0)]["influx_height_ft"] == 145.6
    assert rows[(3000.0, 0.0)]["volume_bbl"] == 17.7
    assert rows[(8800.0, 0.0)]["volume_bbl"] == 15.0
    assert rows[(8800.0, 0.5)]["status"] == "no tolerance"
    assert rows[(3000.0, 0.5)]["status"] == "no tolerance"


# Issue #6386: the squared diameters must not overflow into an error of the
# wrong type, an infinite passing volume or a wrapped negative volume.
@pytest.mark.parametrize("overrides", [
    {"hole_diameter_in": 1e160},
    {"hole_diameter_in": 1e200},
])
def test_overflowing_annular_capacity_is_refused(overrides):
    import numpy as np

    with pytest.raises(ValueError, match="annular capacity"):
        tolerance(**overrides)
    with pytest.raises(ValueError, match="annular capacity"):
        tolerance(**{k: np.float64(v) for k, v in overrides.items()})


def test_numpy_integer_diameters_do_not_wrap_around():
    import numpy as np

    big = tolerance(hole_diameter_in=np.int64(4_000_000_000),
                    pipe_diameter_in=np.int64(5))
    # (4e9^2 - 25) / 1029.4 bbl/ft, computed in float, not wrapped int64.
    assert big.annular_capacity_bbl_ft == pytest.approx(1.6e19 / 1029.4)
    assert big.volume_bbl > 0.0
    small = tolerance(hole_diameter_in=np.int32(9), pipe_diameter_in=np.int32(5))
    assert small.annular_capacity_bbl_ft == pytest.approx((81 - 25) / 1029.4)
    assert type(small.hole_diameter_in) is float
    assert type(small.pipe_diameter_in) is float


# Issue #6385: a boolean is not a number for any kick tolerance input.
@pytest.mark.parametrize("overrides", [
    {"hole_diameter_in": True, "pipe_diameter_in": 0.5},
    {"hole_diameter_in": np.True_, "pipe_diameter_in": 0.5},
    {"pipe_diameter_in": True},
    {"design_kick_intensity_ppg": True},
    {"design_kick_intensity_ppg": False},
    {"design_kick_intensity_ppg": np.False_},
    {"influx_density_ppg": True},
    {"minimum_volume_bbl": True},
    {"minimum_volume_bbl": None},
    {"influx_density_ppg": "2.0"},
])
def test_boolean_and_nonnumeric_kick_inputs_are_refused(overrides):
    with pytest.raises(TypeError, match="real scalar"):
        tolerance(**overrides)


@pytest.mark.parametrize("field", [
    "shoe_ft", "bottom_ft", "mud_weight_ppg", "fracture_at_shoe_ppg",
])
@pytest.mark.parametrize("flag", [True, False, np.True_])
def test_boolean_section_fields_are_refused(field, flag):
    with pytest.raises(TypeError, match="real scalar"):
        tolerance(replace(selection().sections[0], **{field: flag}))


def test_boolean_profile_and_selection_inputs_are_refused():
    with pytest.raises(TypeError, match="real scalar"):
        profile(depths_ft=(False, 6000.0, 12000.0))
    with pytest.raises(TypeError, match="real scalar"):
        selection(trip_margin_ppg=True)


def test_numpy_scalar_kick_inputs_match_plain_floats():
    plain = tolerance()
    numpy_inputs = tolerance(
        influx_density_ppg=np.int32(2),
        hole_diameter_in=np.float64(8.5),
        pipe_diameter_in=np.int64(5),
        design_kick_intensity_ppg=np.float32(0.0),
        minimum_volume_bbl=np.int32(10),
    )
    assert numpy_inputs.volume_bbl == pytest.approx(plain.volume_bbl, rel=1e-12)
    assert numpy_inputs.status == plain.status


# Issue #6387: the three limit comparisons use within_limit (1e-9 relative),
# the rule of the Deckhand port. Probes sit 1e-10 relative inside each limit;
# controls sit 1e-8 relative outside it and keep the plain result.


def _probe_section(shoe_ft, bottom_ft, fracture_ppg, mud_ppg):
    return replace(
        selection().sections[0], shoe_ft=shoe_ft, bottom_ft=bottom_ft,
        fracture_at_shoe_ppg=fracture_ppg, mud_weight_ppg=mud_ppg,
        required_fracture_ppg=fracture_ppg,
    )


def test_kick_intensity_within_rounding_of_zero_volume_limit_has_no_tolerance():
    section = _probe_section(9600.0, 12000.0, 15.7, 15.2)
    # KI_0 = 9,600 x 0.5 / 12,000 = 0.4 ppg; KI is 1e-10 relative below it.
    result = tolerance(
        section, design_kick_intensity_ppg=0.39999999996, minimum_volume_bbl=0.0
    )
    assert result.influx_height_ft == 0.0
    assert result.volume_bbl == 0.0
    assert result.status == "no tolerance"
    assert not result.passes


def test_kick_intensity_clearly_below_zero_volume_limit_keeps_a_volume():
    section = _probe_section(9600.0, 12000.0, 15.7, 15.2)
    result = tolerance(
        section, design_kick_intensity_ppg=0.4 * (1 - 1e-8), minimum_volume_bbl=0.0
    )
    # H = 12,000 x 4e-9 / 13.2 = 3.64e-6 ft.
    assert result.influx_height_ft == pytest.approx(3.636e-6, rel=1e-3)
    assert result.status == "meets minimum volume"
    assert result.passes


def test_influx_within_rounding_of_the_shoe_is_refused():
    # H = 9,000 x 1 / (15 - 6) = 1,000 ft; open section 1e-10 relative longer.
    section = _probe_section(9000.0, 10000.0000001, 16.0, 15.0)
    with pytest.raises(InfluxAboveShoeRefused):
        tolerance(section, influx_density_ppg=6.0)


def test_influx_clearly_below_the_shoe_reports_a_volume():
    section = _probe_section(9000.0, 10000.00001, 16.0, 15.0)
    result = tolerance(section, influx_density_ppg=6.0)
    # 1,000 ft x (8.5^2 - 5^2) / 1029.4 = 45.90 bbl.
    assert result.volume_bbl == pytest.approx(45.90, abs=0.005)
    assert result.status == "meets minimum volume"


def test_influx_density_within_rounding_of_mud_weight_is_refused():
    section = _probe_section(9000.0, 12000.0, 15.5, 15.0)
    with pytest.raises(ValueError, match="influx density must be below mud weight"):
        tolerance(section, influx_density_ppg=14.99999999999,
                  design_kick_intensity_ppg=1.0)


def test_influx_density_clearly_below_mud_weight_is_checked():
    section = _probe_section(9000.0, 12000.0, 15.5, 15.0)
    # 4,500 - 12,000 x 1 < 0 ft*ppg: no tolerance, not a refusal.
    result = tolerance(section, influx_density_ppg=np.float32(15.0 * (1 - 1e-6)),
                       design_kick_intensity_ppg=np.int32(1))
    assert result.status == "no tolerance"


@pytest.mark.parametrize("required", [math.nan, math.inf, None, True, "16", 0, -1, 15])
def test_invalid_shoe_requirement_cannot_give_a_passing_volume(required):
    section = replace(selection().sections[0], required_fracture_ppg=required)
    with pytest.raises((ValueError, TypeError), match="required fracture"):
        tolerance(section)


def test_below_mud_requirement_is_invalid_even_with_overweight_mud():
    section = replace(selection().sections[0], mud_weight_ppg=17.0)
    with pytest.raises(ValueError, match="required fracture"):
        tolerance(section)


def test_unmet_shoe_requirement_fails_even_with_sufficient_volume():
    # #3842 swabbed case with a stricter requirement. FG is still 16.0 ppg.
    section = replace(selection().sections[0], required_fracture_ppg=16.1)
    result = tolerance(section)
    assert result.volume_bbl == pytest.approx((8800 / 27) * 47.25 / 1029.4)
    assert result.volume_bbl > result.minimum_volume_bbl
    assert result.status == "below required fracture EMW"
    assert not result.passes


def test_shoe_requirement_within_rounding_keeps_the_swabbed_pass():
    section = replace(selection().sections[0], required_fracture_ppg=16.0 * (1 + 1e-10))
    assert tolerance(section).passes


def test_unsigned_shoe_deficit_stays_negative():
    # 0.052 * 8800 * (16 - 17) = -457.6 psi. Unsigned subtraction wraps to 255.
    section = replace(selection().sections[0], mud_weight_ppg=np.uint8(17),
                      fracture_at_shoe_ppg=np.uint8(16), required_fracture_ppg=17)
    result = tolerance(section, minimum_volume_bbl=0)
    assert result.shoe_margin_psi == pytest.approx(-457.6)
    assert result.status == "no tolerance"
    assert not result.passes


def test_integer_kick_demand_cannot_wrap_into_a_pass():
    # 12000 * 6 = 72000 ft ppg exceeds 8800 * 1 = 8800 ft ppg.
    # In uint16 the demand would wrap to 6464 and imply a positive volume.
    section = replace(selection().sections[0], bottom_ft=np.uint16(12000),
                      mud_weight_ppg=15)
    result = tolerance(section, design_kick_intensity_ppg=np.uint16(6),
                       minimum_volume_bbl=0)
    assert result.volume_bbl == 0
    assert not result.passes


def test_unsigned_decreasing_profile_interpolates_without_wrap():
    p = profile(fracture_ppg=np.array([18, 16, 17], dtype=np.uint8))
    assert p.fracture_at(3000) == 17


def test_unrepresentable_kick_calculations_are_refused():
    with pytest.raises(ValueError, match="kick demand"):
        tolerance(design_kick_intensity_ppg=1e308)
    with pytest.raises(ValueError, match="annular capacity"):
        tolerance(hole_diameter_in=2e-200, pipe_diameter_in=1e-200, minimum_volume_bbl=0)
    with pytest.raises(ValueError, match="shoe margin"):
        tolerance(replace(selection().sections[0], fracture_at_shoe_ppg=1e308))


def test_comparison_refuses_steps_that_cannot_advance_the_grid():
    selection, screen = comparison_inputs()
    with pytest.raises(ValueError, match="grid step"):
        compare_seat_methods(selection, screen, step_ft=1e-20)


def test_shoe_at_datum_has_no_tolerance_even_at_zero_minimum():
    section = replace(selection().sections[0], shoe_ft=0.0)
    result = tolerance(section, minimum_volume_bbl=0)
    assert result.shoe_margin_psi == result.volume_bbl == 0
    assert result.status == "no tolerance"
    assert not result.passes
