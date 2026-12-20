"""Riser travel at the tensioner (PRO-137, #5466): hand-worked cases at 6,000 ft and 10,000 ft.

All inputs are invented for screening: they are not the data of any platform or riser.
"""

import math

import pytest

from digitalmodel.drilling_riser.heave_response import (
    RiserTravelInput,
    riser_travel,
)

FT = 0.3048


def _case(**overrides):
    values = {
        "riser_length_m": 6000 * FT,  # 1,828.8 m
        "top_tension_n": 4.0e6,
        "weight_in_water_n_m": 1500.0,
        "axial_stiffness_n": 8.0e9,
        "steady_offset_m": 0.03 * 6000 * FT,  # 3 % of length: 54.864 m
        "dynamic_offset_m": 0.02 * 6000 * FT,  # 2 %: 36.576 m
        "heave_amplitude_m": 1.5,
        "tide_amplitude_m": 0.5,
        "draft_change_m": 1.0,
        "up_travel_available_m": 7.5,
        "down_travel_available_m": 7.5,
        "neutral_position_basis": "tensioned",
    }
    values.update(overrides)
    return values


def test_6000_ft_case_by_hand():
    # Set-down is the drop of the top of a straight riser of fixed length: L - sqrt(L^2 - X^2).
    # Steady: X = 54.864 m, X^2 = 3,010.058; sqrt(3,344,509.44 - 3,010.058) = 1,827.97685;
    #   1,828.8 - 1,827.97685 = 0.82315 m.
    # Steady + dynamic: X = 91.44 m, X^2 = 8,361.274; sqrt(3,344,509.44 - 8,361.274) = 1,826.51257;
    #   1,828.8 - 1,826.51257 = 2.28743 m.
    # Stretch: (4.0e6 x 1,828.8 - 1,500 x 1,828.8^2 / 2) / 8.0e9
    #   = (7.3152e9 - 2.508382e9) / 8.0e9 = 0.600852 m; the neutral position is tensioned,
    #   so it takes no travel.
    # Down: 2.28743 + 1.5 + 0.5 + 1.0 = 5.28743 m; margin 7.5 - 5.28743 = 2.21257 m.
    # Up: 1.5 + 0.5 + 1.0 = 3.0 m; margin 4.5 m.
    out = riser_travel(RiserTravelInput.from_mapping(_case()))
    assert out.set_down_steady_m == pytest.approx(0.82315, abs=2e-5)
    assert out.set_down_total_m == pytest.approx(2.28743, abs=2e-5)
    assert out.stretch_m == pytest.approx(0.600852, abs=1e-6)
    assert out.stretch_in_up_travel_m == 0.0
    assert out.bottom_tension_n == pytest.approx(4.0e6 - 1500 * 1828.8)
    assert out.down_travel_m == pytest.approx(5.28743, abs=2e-5)
    assert out.up_travel_m == pytest.approx(3.0)
    assert out.down_margin_m == pytest.approx(2.21257, abs=2e-5)
    assert out.up_margin_m == pytest.approx(4.5)
    assert out.verdict.startswith("PASS")
    # Each part is shown, so a checker can add them up.
    assert sum(out.down_parts_m.values()) == pytest.approx(out.down_travel_m)
    assert sum(out.up_parts_m.values()) == pytest.approx(out.up_travel_m)


def test_10000_ft_case_by_hand_fails_in_words():
    # L = 3,048 m, T = 7.0e6 N, w = 1,500 N/m, EA = 8.0e9 N; offsets 91.44 + 60.96 = 152.4 m.
    # Set-down: 152.4^2 = 23,225.76; sqrt(9,290,304 - 23,225.76) = 3,044.18762;
    #   3,048 - 3,044.18762 = 3.81238 m.
    # Stretch: (7.0e6 x 3,048 - 1,500 x 3,048^2 / 2) / 8.0e9
    #   = (2.1336e10 - 6.967728e9) / 8.0e9 = 1.796034 m, taken as up-travel (untensioned).
    # Down: 3.81238 + 3.0 = 6.81238 m against 6.5 m: margin -0.31238 m, a FAIL.
    # Up: 3.0 + 1.796034 = 4.796034 m; margin 7.5 - 4.796034 = 2.703966 m.
    length = 10000 * FT
    out = riser_travel(RiserTravelInput.from_mapping(_case(
        riser_length_m=length, top_tension_n=7.0e6, steady_offset_m=0.03 * length,
        dynamic_offset_m=0.02 * length, down_travel_available_m=6.5,
        neutral_position_basis="untensioned")))
    assert out.set_down_total_m == pytest.approx(3.81238, abs=2e-5)
    assert out.stretch_m == pytest.approx(1.796034, abs=1e-6)
    assert out.stretch_in_up_travel_m == pytest.approx(1.796034, abs=1e-6)
    assert out.down_margin_m == pytest.approx(-0.31238, abs=2e-5)
    assert out.up_margin_m == pytest.approx(2.703966, abs=1e-6)
    assert out.verdict == "FAIL: travel past the down stop by 0.312 m"


def test_large_offset_uses_the_fixed_length_drop():
    # A 3-4-5 triangle: L = 1,000 m and X = 600 m put the riser top 800 m above the well,
    # a drop of 200 m. Against 180 m of down-travel that is 20 m past the stop.
    out = riser_travel(RiserTravelInput.from_mapping(_case(
        riser_length_m=1000.0, top_tension_n=4.0e6, steady_offset_m=600.0, dynamic_offset_m=0.0,
        heave_amplitude_m=0.0, tide_amplitude_m=0.0, draft_change_m=0.0,
        down_travel_available_m=180.0)))
    assert out.set_down_total_m == pytest.approx(200.0, rel=1e-12)
    assert out.verdict == "FAIL: travel past the down stop by 20.000 m"


def test_set_down_agrees_with_the_small_angle_forms_in_the_package():
    # At small offset both the fixed-length drop L - sqrt(L^2 - X^2) and the forms already in
    # the package tend to X^2 / (2 L): the fleet study's stroke tool uses X^2 / (2 L), and
    # subsea.riser.ttr_screening uses sqrt(L^2 + X^2) - L (the extra length to reach an
    # offset point at the same height). At 5 % offset X^2 / (2 L) is 0.06 % below the drop
    # and the ttr form is 0.12 % below it.
    length, offset = 3048.0, 152.4
    out = riser_travel(RiserTravelInput.from_mapping(_case(
        riser_length_m=length, top_tension_n=7.0e6, steady_offset_m=offset, dynamic_offset_m=0.0)))
    assert out.set_down_total_m == pytest.approx(length - math.sqrt(length**2 - offset**2), rel=1e-9)
    assert offset**2 / (2 * length) / out.set_down_total_m == pytest.approx(0.999375, rel=1e-5)
    assert (math.hypot(length, offset) - length) / out.set_down_total_m == pytest.approx(0.998751, rel=1e-5)


def test_method_states_formula_source_combination_and_limits():
    out = riser_travel(RiserTravelInput.from_mapping(_case()))
    assert set(out.method) >= {"set_down", "stretch", "combination", "source", "limits"}
    assert "arithmetically" in out.method["combination"]


@pytest.mark.parametrize("name", ["top_tension_n", "draft_change_m", "neutral_position_basis"])
def test_missing_input_is_refused_by_name(name):
    values = _case()
    del values[name]
    with pytest.raises(ValueError, match=f"missing input {name}"):
        RiserTravelInput.from_mapping(values)


@pytest.mark.parametrize(
    ("override", "message"),
    [
        ({"top_tension_n": 2.0e6}, "does not carry the riser's weight"),
        ({"neutral_position_basis": "mid"}, "neutral_position_basis must be one of"),
        ({"heave_amplitude_m": -1.0}, "heave_amplitude_m must be nonnegative"),
        ({"axial_stiffness_n": 0.0}, "axial_stiffness_n must be positive"),
        ({"steady_offset_m": 2000.0}, "less than riser_length_m"),
    ],
)
def test_bad_inputs_are_refused(override, message):
    with pytest.raises(ValueError, match=message):
        riser_travel(RiserTravelInput.from_mapping(_case(**override)))


def test_unknown_input_is_refused_by_name():
    with pytest.raises(ValueError, match="unknown input stroke_m"):
        RiserTravelInput.from_mapping({**_case(), "stroke_m": 1.0})
