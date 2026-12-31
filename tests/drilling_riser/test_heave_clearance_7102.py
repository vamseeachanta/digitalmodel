# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand values and input refusals for heave_response and motion_clearance (#7102 rev B)."""

import math

import pytest

from digitalmodel.drilling_riser.heave_response import (
    BuoyancyStretchInput,
    PeriodInput,
    RiserTravelInput,
    StopMarginInput,
    StrokeBudgetInput,
    WaterplaneInput,
    WaveHeaveInput,
    buoyancy_stretch,
    heave_period_with_risers,
    riser_travel,
    stop_margin,
    stroke_budget,
    waterplane_stiffness,
    wave_heave,
)
from digitalmodel.drilling_riser.motion_clearance import (
    DeckClearanceInput,
    deck_clearance_with_heave,
)


def clearance(deck=25.0, heave=-3.0):
    return DeckClearanceInput(deck, 1.5, 12.0, heave, 1.5, "LAT")


@pytest.mark.parametrize("field", ["deck", "heave"])
def test_f7_integer_too_large_for_float_is_refused_with_value_error(field):
    # Before the fix: OverflowError "int too large to convert to float".
    with pytest.raises(ValueError, match="finite number"):
        deck_clearance_with_heave(clearance(**{field: 10**400}))


def test_deck_clearance_hand_value():
    result = deck_clearance_with_heave(clearance())
    assert result.clearance_m == pytest.approx(25.0 - 3.0 - 1.5 - 12.0)
    assert result.margin_m == pytest.approx(7.0)
    assert result.meets_required_clearance


def test_deck_clearance_equal_to_minimum_meets_it():
    result = deck_clearance_with_heave(clearance(heave=-10.0))
    assert result.clearance_m == pytest.approx(1.5)
    assert result.meets_required_clearance


def test_heave_chain_hand_values():
    wp = waterplane_stiffness(WaterplaneInput(10.0, 8.0, 4, 10050.0))
    assert wp.total_stiffness_n_m == pytest.approx(4 * 80.0 * 10050.0, rel=1e-12)
    period = heave_period_with_risers(PeriodInput(20.0, 3_216_000.0, 100_000.0, 4))
    assert period.period_s == pytest.approx(20.0 / math.sqrt(1 + 400_000 / 3_216_000), rel=1e-12)
    heave = wave_heave(WaveHeaveInput(10.0, 0.5, 1.86))
    assert heave.amplitude_m == pytest.approx(4.65, rel=1e-12)
    budget = stroke_budget(StrokeBudgetInput(1.0, 4.65, 0.7, 4.65, 0.3, 0.5, 1.0))
    assert budget.net_upstroke_m == pytest.approx(5.65 - 2.5, rel=1e-12)
    assert stop_margin(StopMarginInput(5.0, budget.net_upstroke_m)) == pytest.approx(1.85, rel=1e-12)
    stretch = buoyancy_stretch(BuoyancyStretchInput(3_216_000.0, 0.5, 100_000.0, 4, 1.3))
    assert stretch.quasi_static_stretch_m == pytest.approx(4.02, rel=1e-12)
    assert stretch.dynamic_load_per_riser_n == pytest.approx(522_600.0, rel=1e-12)


def test_riser_travel_untensioned_hand_values():
    data = RiserTravelInput(1500.0, 3.0e6, 1000.0, 5.0e9, 30.0, 15.0, 2.0, 1.0, 0.5,
                            8.0, 8.0, "untensioned")
    result = riser_travel(data)
    assert result.set_down_total_m == pytest.approx(1500.0 - math.sqrt(1500.0**2 - 45.0**2), rel=1e-9)
    assert result.stretch_m == pytest.approx((3.0e6 * 1500.0 - 1000.0 * 1500.0**2 / 2) / 5.0e9, rel=1e-12)
    assert result.up_travel_m == pytest.approx(3.5 + 0.675, rel=1e-12)
    assert result.verdict.startswith("PASS")


def test_f7_still_water_integer_too_large_is_refused_by_air_gap_check():
    data = DeckClearanceInput(25.0, 10**400, 12.0, -3.0, 1.5, "LAT")
    with pytest.raises(ValueError, match="elevation"):
        deck_clearance_with_heave(data)
