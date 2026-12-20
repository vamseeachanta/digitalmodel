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
    # Set-down, steady: X = 54.864 m, X^2 = 3,010.06; hypot(1,828.8, 54.864) = 1,829.6228;
    #   3,010.06 / (1,829.6228 + 1,828.8) = 0.82277 m.
    # Set-down, steady + dynamic: X = 91.44 m, X^2 = 8,361.27; hypot = 1,831.0846;
    #   8,361.27 / 3,659.8846 = 2.28457 m.
    # Stretch: (4.0e6 x 1,828.8 - 1,500 x 1,828.8^2 / 2) / 8.0e9
    #   = (7.3152e9 - 2.508382e9) / 8.0e9 = 0.600852 m; the neutral position is tensioned,
    #   so it takes no travel.
    # Down: 2.28457 + 1.5 + 0.5 + 1.0 = 5.28457 m; margin 7.5 - 5.28457 = 2.21543 m.
    # Up: 1.5 + 0.5 + 1.0 = 3.0 m; margin 4.5 m.
    out = riser_travel(RiserTravelInput.from_mapping(_case()))
    assert out.set_down_steady_m == pytest.approx(0.82277, abs=2e-5)
    assert out.set_down_total_m == pytest.approx(2.28457, abs=2e-5)
    assert out.stretch_m == pytest.approx(0.600852, abs=1e-6)
    assert out.stretch_in_up_travel_m == 0.0
    assert out.bottom_tension_n == pytest.approx(4.0e6 - 1500 * 1828.8)
    assert out.down_travel_m == pytest.approx(5.28457, abs=2e-5)
    assert out.up_travel_m == pytest.approx(3.0)
    assert out.down_margin_m == pytest.approx(2.21543, abs=2e-5)
    assert out.up_margin_m == pytest.approx(4.5)
    assert out.verdict.startswith("PASS")
    # Each part is shown, so a checker can add them up.
    assert sum(out.down_parts_m.values()) == pytest.approx(out.down_travel_m)
    assert sum(out.up_parts_m.values()) == pytest.approx(out.up_travel_m)


def test_10000_ft_case_by_hand_fails_in_words():
    # L = 3,048 m, T = 7.0e6 N, w = 1,500 N/m, EA = 8.0e9 N; offsets 91.44 + 60.96 = 152.4 m.
    # Set-down: 152.4^2 = 23,225.76; hypot(3,048, 152.4) = 3,051.8075;
    #   23,225.76 / 6,099.8075 = 3.80762 m.
    # Stretch: (7.0e6 x 3,048 - 1,500 x 3,048^2 / 2) / 8.0e9
    #   = (2.1336e10 - 6.967728e9) / 8.0e9 = 1.796034 m, taken as up-travel (untensioned).
    # Down: 3.80762 + 3.0 = 6.80762 m against 6.5 m: margin -0.30762 m, a FAIL.
    # Up: 3.0 + 1.796034 = 4.796034 m; margin 7.5 - 4.796034 = 2.703966 m.
    length = 10000 * FT
    out = riser_travel(RiserTravelInput.from_mapping(_case(
        riser_length_m=length, top_tension_n=7.0e6, steady_offset_m=0.03 * length,
        dynamic_offset_m=0.02 * length, down_travel_available_m=6.5,
        neutral_position_basis="untensioned")))
    assert out.set_down_total_m == pytest.approx(3.80762, abs=2e-5)
    assert out.stretch_m == pytest.approx(1.796034, abs=1e-6)
    assert out.stretch_in_up_travel_m == pytest.approx(1.796034, abs=1e-6)
    assert out.down_margin_m == pytest.approx(-0.30762, abs=2e-5)
    assert out.up_margin_m == pytest.approx(2.703966, abs=1e-6)
    assert out.verdict == "FAIL: travel past the down stop by 0.308 m"


def test_set_down_agrees_with_the_existing_forms_in_the_package():
    # subsea.riser.ttr_screening uses X^2 / (hypot(L, X) + L); the fleet study's stroke tool
    # uses the small-angle form X^2 / (2 L), which is 0.06 % higher at 5 % offset.
    length, offset = 3048.0, 152.4
    out = riser_travel(RiserTravelInput.from_mapping(_case(
        riser_length_m=length, top_tension_n=7.0e6, steady_offset_m=offset, dynamic_offset_m=0.0)))
    assert out.set_down_total_m == pytest.approx(math.hypot(length, offset) - length, rel=1e-9)
    small_angle = offset**2 / (2 * length)
    assert small_angle / out.set_down_total_m == pytest.approx(1.000625, rel=1e-5)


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
