# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Generic static tow checks against an independent in-house calculation.

Det Norske Veritas, DNV-RP-H103 (2011), §7.2.6.4 and Table 7-1.
All forces below are tonnes-force and all speeds are in m/s.
"""

import math

import pytest

from digitalmodel.tug.bollard_pull import WindPart, bollard_pull, required_bollard_pull
from digitalmodel.tug.constants import REFLECTION_COEFFICIENTS
from digitalmodel.tug.towline import bridle_forces


def test_reflection_coefficients():
    """DNV-RP-H103 (April 2011), Table 7-1, p. 108."""
    assert REFLECTION_COEFFICIENTS == {
        "square_face": 1.00,
        "condeep_base": 0.97,
        "vertical_cylinder": 0.88,
        "barge_raked_bow": 0.67,
        "barge_spoon_bow": 0.55,
        "ship_bow": 0.45,
    }


def test_raked_barge_bollard_pull():
    """24 m beam, 3 m freeboard, 2.5 m draft and a 6 m square deck load."""
    result = required_bollard_pull(
        wind_parts=[WindPart(24 * 3, 1.0, 1.0), WindPart(6 * 6, 1.5, 1.1)],
        wind_speed_m_s=18,
        current_speed_m_s=1.3,
        bow_area_m2=24 * 2.5,
        drag_coefficient=0.8,
        beam_m=24,
        hs_m=2.4,
        reflection_coefficient=REFLECTION_COEFFICIENTS["barge_raked_bow"],
        tug_efficiency=0.8,
        gravity_m_s2=9.81,
    )
    # Compute in newtons. The wave load uses local g, the unit uses g0.
    wind = 0.61 * 18**2 * (72 + 36 * 1.65)
    current = 512.5 * 1.3**2 * 60 * 0.8
    drift = 1025 * 9.81 * 3 * (0.67 * 2.4)**2
    tow = (wind + current + drift) / 9806.65
    assert result.wind_t == pytest.approx(wind / 9806.65)
    assert result.current_t == pytest.approx(current / 9806.65)
    assert result.wave_drift_t == pytest.approx(drift / 9806.65)
    assert result.tow_force_t == pytest.approx(tow)
    assert result.required_bp_t == pytest.approx(tow / 0.8)

    # Compare continuous ahead capacity to demand after efficiency losses.
    assert bollard_pull(1200, "asd").bp_ahead_t < result.required_bp_t
    assert bollard_pull(1300, "asd").bp_ahead_t > result.required_bp_t

    # At equilibrium the bridle transmits the environmental load.
    eyes = bridle_forces(result.tow_force_t, padeye_spacing_m=12, reach_m=8)
    for eye in eyes:
        assert eye.tension_t == pytest.approx(tow * 5 / 8)


def _wave_only(**overrides):
    inputs = dict(
        wind_parts=[],
        wind_speed_m_s=0,
        current_speed_m_s=0,
        bow_area_m2=10,
        drag_coefficient=1,
        beam_m=8,
        hs_m=1,
        reflection_coefficient=1,
        tug_efficiency=1,
    )
    return required_bollard_pull(**(inputs | overrides))


def test_wave_only_and_calm_water():
    wave = _wave_only()
    assert wave.wind_t == wave.current_t == 0
    assert wave.required_bp_t == pytest.approx(1.025)
    assert _wave_only(hs_m=0).required_bp_t == 0


def test_local_gravity_changes_drift_but_not_the_force_unit():
    result = _wave_only(gravity_m_s2=9.7, wind_parts=[WindPart(100, 1, 1)],
                        wind_speed_m_s=10, current_speed_m_s=2, tug_efficiency=0.8)
    # 6100 N wind, 20500 N current, 1025 kg times local g drift.
    assert result.wind_t == pytest.approx(6100 / 9806.65)
    assert result.current_t == pytest.approx(20500 / 9806.65)
    assert result.wave_drift_t == pytest.approx(9942.5 / 9806.65)
    assert result.required_bp_t == pytest.approx(36542.5 / (9806.65 * 0.8))


@pytest.mark.parametrize(
    "invalid",
    [
        {"tug_efficiency": 0},
        {"tug_efficiency": 1.01},
        {"beam_m": 0},
        {"hs_m": -1},
        {"current_speed_m_s": -1},
        {"wind_speed_m_s": math.nan},
        {"bow_area_m2": -1},
        {"reflection_coefficient": 1.1},
        {"gravity_m_s2": 0},
        {"drag_coefficient": -1},
        {"wind_parts": [WindPart(2, 1, -1)]},
    ],
)
def test_invalid_environment(invalid):
    with pytest.raises(ValueError):
        _wave_only(**invalid)


def test_level_bridle():
    # Each leg follows a 3-4-5 triangle in plan.
    port, starboard = bridle_forces(16, padeye_spacing_m=6, reach_m=4)
    assert port.tension_t == starboard.tension_t == pytest.approx(10)
    assert port.forward_t + starboard.forward_t == pytest.approx(16)
    assert port.transverse_t == -starboard.transverse_t == pytest.approx(6)
    assert port.vertical_t == starboard.vertical_t == 0


@pytest.mark.parametrize("rise", [-2, 2])
def test_inclined_bridle(rise):
    # The direction vector (6, ±3, ±2) has length 7.
    port, starboard = bridle_forces(24, padeye_spacing_m=6, reach_m=6, rise_m=rise)
    for eye in (port, starboard):
        assert eye.forward_t == pytest.approx(12)
        assert eye.vertical_t == pytest.approx(2 * rise)
        assert eye.tension_t == pytest.approx(14)
    assert port.transverse_t == -starboard.transverse_t == pytest.approx(6)


@pytest.mark.parametrize(
    "args", [(-1, 6, 4), (10, -1, 4), (10, 6, 0), (10, 6, math.inf)]
)
def test_invalid_bridle(args):
    with pytest.raises(ValueError):
        bridle_forces(*args)
