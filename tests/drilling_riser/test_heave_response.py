"""Heave, stroke budget and riser stretch.

All inputs are neutral illustrative values. Expected values are hand formulas
or closed-form identities written in the test, not calls to the module.
"""

from math import inf, isclose, nan, sqrt

import pytest

from digitalmodel.drilling_riser.heave_response import (
    BuoyancyStretchInput,
    PeriodInput,
    StopMarginInput,
    StrokeBudgetInput,
    WaterplaneInput,
    WaveHeaveInput,
    WaveScaleInput,
    buoyancy_stretch,
    heave_period_with_risers,
    scale_wave_stroke,
    stop_margin,
    stroke_budget,
    waterplane_stiffness,
    wave_heave,
)

REL = 1e-12


def test_waterplane_stiffness_is_weight_density_times_area():
    result = waterplane_stiffness(WaterplaneInput(12.0, 8.0, 3, 10_000.0))
    assert isclose(result.column_area_m2, 96.0, rel_tol=REL)
    assert isclose(result.total_area_m2, 288.0, rel_tol=REL)
    assert isclose(result.column_stiffness_n_m, 960_000.0, rel_tol=REL)
    assert isclose(result.total_stiffness_n_m, 2_880_000.0, rel_tol=REL)


def test_period_with_risers_matches_fixed_mass_closed_form():
    # T = T0 / sqrt(1 + Kr/Kw) with Kw = 9e5 and Kr = 3 * 9e5: T = 24 / 2.
    result = heave_period_with_risers(PeriodInput(24.0, 900_000.0, 900_000.0, 3))
    assert isclose(result.total_riser_stiffness_n_m, 2_700_000.0, rel_tol=REL)
    assert isclose(result.waterplane_to_riser_ratio, 1.0 / 3.0, rel_tol=REL)
    assert isclose(result.period_s, 12.0, rel_tol=REL)


def test_period_identity_for_general_stiffness():
    result = heave_period_with_risers(PeriodInput(20.0, 2.0e6, 4.5e5, 2))
    assert isclose(result.period_s, 20.0 / sqrt(1.0 + 9.0e5 / 2.0e6), rel_tol=REL)


def test_period_without_risers_is_baseline():
    result = heave_period_with_risers(PeriodInput(18.5, 1.0e6, 5.0e5, 0))
    assert result.waterplane_to_riser_ratio is None
    assert result.total_riser_stiffness_n_m == 0.0
    assert isclose(result.period_s, 18.5, rel_tol=REL)


def test_wave_heave_range_and_amplitude():
    result = wave_heave(WaveHeaveInput(12.0, 0.25, 2.0))
    assert isclose(result.range_m, 12.0 * 2.0 * 0.25, rel_tol=REL)
    assert isclose(result.amplitude_m, 3.0, rel_tol=REL)


def test_wave_heave_unit_rao_amplitude_is_half_height():
    # Limiting case: RAO 1 gives the linear (Airy) crest amplitude H/2.
    assert isclose(wave_heave(WaveHeaveInput(14.0, 1.0, 1.0)).amplitude_m, 7.0, rel_tol=REL)


def test_scale_wave_stroke_by_rao_and_height_divisor():
    value = scale_wave_stroke(WaveScaleInput(9.0, 0.6, 0.2, 1.5))
    assert isclose(value, 9.0 * 0.2 / 0.6 / 1.5, rel_tol=REL)
    assert isclose(scale_wave_stroke(WaveScaleInput(9.0, 0.6, 0.6, 1.0)), 9.0, rel_tol=REL)


def test_stroke_budget_sums_by_direction():
    result = stroke_budget(StrokeBudgetInput(0.25, 4.5, 2.0, 5.5, 0.75, 1.25, 0.35))
    assert isclose(result.upstroke_m, 4.75, rel_tol=REL)
    assert isclose(result.downstroke_m, 9.85, rel_tol=REL)
    assert isclose(result.total_stroke_m, 14.6, rel_tol=REL)
    # Net upstroke subtracts only the non-wave downstroke: 4.75 - 4.35.
    assert isclose(result.net_upstroke_m, 0.40, rel_tol=1e-12)


def test_stroke_budget_net_upstroke_may_be_negative():
    result = stroke_budget(StrokeBudgetInput(0.0, 1.0, 2.0, 3.0, 0.0, 0.0, 0.0))
    assert isclose(result.net_upstroke_m, -1.0, rel_tol=REL)


def test_stop_margin_sign():
    assert isclose(stop_margin(StopMarginInput(2.25, 0.4)), 1.85, rel_tol=REL)
    assert isclose(stop_margin(StopMarginInput(1.0, -0.5)), 1.5, rel_tol=REL)
    assert stop_margin(StopMarginInput(0.1, 0.4)) < 0


def test_buoyancy_stretch_hand_values():
    result = buoyancy_stretch(BuoyancyStretchInput(800_000.0, 2.0, 200_000.0, 5, 1.5))
    assert isclose(result.buoyancy_force_n, 1.6e6, rel_tol=REL)
    assert isclose(result.total_riser_stiffness_n_m, 1.0e6, rel_tol=REL)
    assert isclose(result.quasi_static_stretch_m, 1.6, rel_tol=REL)
    assert isclose(result.dynamic_stretch_m, 2.4, rel_tol=REL)
    assert isclose(result.dynamic_load_per_riser_n, 4.8e5, rel_tol=REL)
    # Cross-check: load per riser equals riser stiffness times dynamic stretch.
    assert isclose(result.dynamic_load_per_riser_n, 200_000.0 * result.dynamic_stretch_m, rel_tol=REL)


def test_waterplane_feeds_stretch():
    k_w = waterplane_stiffness(WaterplaneInput(10.0, 9.0, 2, 10_000.0)).total_stiffness_n_m
    result = buoyancy_stretch(BuoyancyStretchInput(k_w, 2.5, 900_000.0, 3, 1.0))
    assert isclose(result.buoyancy_force_n, 10_000.0 * 180.0 * 2.5, rel_tol=REL)
    assert isclose(result.quasi_static_stretch_m, 4.5e6 / 2.7e6, rel_tol=REL)


@pytest.mark.parametrize("bad", [nan, inf, -1.0, True, "1"])
def test_waterplane_rejects_invalid_length(bad):
    with pytest.raises(ValueError):
        waterplane_stiffness(WaterplaneInput(bad, 8.0, 3, 10_000.0))


@pytest.mark.parametrize("count", [0, -1, 2.0, True])
def test_waterplane_rejects_invalid_column_count(count):
    with pytest.raises(ValueError):
        waterplane_stiffness(WaterplaneInput(12.0, 8.0, count, 10_000.0))


@pytest.mark.parametrize("data", [
    PeriodInput(0.0, 1.0e6, 1.0e5, 1),
    PeriodInput(20.0, 0.0, 1.0e5, 1),
    PeriodInput(20.0, 1.0e6, -1.0, 1),
    PeriodInput(20.0, 1.0e6, 1.0e5, -1),
    PeriodInput(1e200, 1e200, 1.0e5, 1),
])
def test_period_rejects_invalid_inputs(data):
    with pytest.raises(ValueError):
        heave_period_with_risers(data)


def test_wave_inputs_rejected():
    with pytest.raises(ValueError):
        wave_heave(WaveHeaveInput(12.0, -0.1, 1.0))
    with pytest.raises(ValueError):
        wave_heave(WaveHeaveInput(12.0, 0.5, 0.0))
    with pytest.raises(ValueError):
        scale_wave_stroke(WaveScaleInput(9.0, 0.0, 0.2, 1.0))
    with pytest.raises(ValueError):
        scale_wave_stroke(WaveScaleInput(9.0, 0.6, 0.2, 0.0))


def test_stroke_budget_rejects_negative_allowance():
    with pytest.raises(ValueError):
        stroke_budget(StrokeBudgetInput(0.0, 1.0, -2.0, 3.0, 0.0, 0.0, 0.0))
    with pytest.raises(ValueError):
        stop_margin(StopMarginInput(-1.0, 0.0))


@pytest.mark.parametrize("data", [
    BuoyancyStretchInput(0.0, 1.0, 1.0e5, 2, 1.2),
    BuoyancyStretchInput(1.0e6, -1.0, 1.0e5, 2, 1.2),
    BuoyancyStretchInput(1.0e6, 1.0, 0.0, 2, 1.2),
    BuoyancyStretchInput(1.0e6, 1.0, 1.0e5, 0, 1.2),
    BuoyancyStretchInput(1.0e6, 1.0, 1.0e5, 2, 0.0),
])
def test_stretch_rejects_invalid_inputs(data):
    with pytest.raises(ValueError):
        buoyancy_stretch(data)
