"""Synthetic hand checks for stress histories, spectra and S-N inversion."""

import numpy as np
import pytest

from digitalmodel.structural.fatigue.analysis import (
    FatigueAnalysisConfig, FatigueAnalysisEngine, MultislopeSNCurve,
    quick_frequency_domain_analysis,
)
from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve


HISTORY = np.array([0, 100] * 5)
LINE = np.array([0., 1000., 0.])
HZ = np.arange(3)


def engine(**settings):
    return FatigueAnalysisEngine(FatigueAnalysisConfig(**settings))


def test_single_slope_inverse():
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [])
    # N = 10^12 / S^3 at 100 and 50 MPa.
    assert curve.get_stress_range(1e6) == pytest.approx(100)
    np.testing.assert_allclose(curve.get_stress_range(np.array([1e6, 8e6])), [100, 50])


def test_inverse_keeps_each_integer_request_in_its_stress_interval():
    # At 100 MPa life jumps from 10^12 / 100^3 to 1.2*10^16 / 100^5.
    # The last law stops at 50 MPa (38.4 million cycles), so only the
    # endurance limit qualifies for the 200 million cycle request.
    curve = MultislopeSNCurve("synthetic", [3, 5], [1e12, 1.2e16], [1e6, 38.4e6], 20)
    cycles = np.array([[125_000, 1_050_000], [1_100_000, 200_000_000]], dtype=np.int32)
    stress = curve.get_stress_range(cycles)
    np.testing.assert_allclose(stress, [[200, 100], [100, 20]], rtol=1e-12)
    assert np.all(curve.get_allowable_cycles(stress) >= cycles)


@pytest.mark.parametrize("slopes,constants,knees", [
    ([], [], []), ([3, 5], [1e12, 1e16], []),
    ([0], [1e12], []), ([3], [np.nan], []), ([3, 5], [1e12, 1e16], [0]),
])
def test_each_positive_power_law_needs_one_interval(slopes, constants, knees):
    with pytest.raises(ValueError):
        MultislopeSNCurve("synthetic", slopes, constants, knees)


@pytest.mark.parametrize("bad", [np.nan, True, None, "100", -1])
def test_invalid_curve_queries(bad):
    curve = MultislopeSNCurve("synthetic", [3, 4], [1e12, 1e14], [1e6], 20)
    with pytest.raises(ValueError, match="stress_range"):
        curve.get_allowable_cycles(bad)
    with pytest.raises(ValueError, match="cycles"):
        curve.get_stress_range(bad)


def test_curve_endpoints():
    curve = MultislopeSNCurve("synthetic", [3, 4], [1e12, 1e14], [1e6], 20)
    assert curve.get_stress_range(np.inf) == 20
    assert curve.get_allowable_cycles(0) == np.inf
    with pytest.raises(ValueError, match="cycles"):
        curve.get_stress_range(0)


@pytest.mark.parametrize("bad", [np.nan, True, None, "100", -1, 0])
@pytest.mark.parametrize("method", ["calculate_high_stress_range_life", "analyze_shear_data"])
def test_invalid_life_inputs(method, bad):
    with pytest.raises(ValueError, match="stress"):
        getattr(engine(), method)([bad] if method.startswith("calculate") else bad)


@pytest.mark.parametrize("bad", [np.nan, np.inf, -1, True])
def test_invalid_shear_bounds(bad):
    with pytest.raises(ValueError, match="low_stress_range"):
        engine().analyze_shear_data(100, (bad, 16))


def test_zero_range_is_omitted_from_life_table():
    calc = engine(custom_sn_curve=MultislopeSNCurve("synthetic", [3], [1e12], []))
    table = calc.calculate_high_stress_range_life([0, 100])
    # N = 10^12 / 100^3, divided by the default design factor of two.
    assert list(table) == ["100_MPa"]
    assert table["100_MPa"]["allowable_cycles"] == pytest.approx(1e6)
    assert table["100_MPa"]["design_cycles"] == pytest.approx(5e5)


def test_zero_shear_endpoint_preserves_positive_grid():
    calc = engine(custom_sn_curve=MultislopeSNCurve("synthetic", [3], [1e12], []))
    result = calc.analyze_shear_data(1000, (0, 16))
    rows = result["low_stress_analysis"]
    # Fifteen points span fourteen equal intervals. Zero has infinite life.
    expected = [16 * i / 14 for i in range(1, 15)]
    assert [row["stress"] for row in rows] == pytest.approx(expected)
    assert rows[-1]["cycles"] == pytest.approx(1e12 / 16**3)
    assert result["high_stress_analysis"]["allowable_cycles"] == pytest.approx(1000)


@pytest.mark.parametrize("standard,detail,thickness", [
    ("DNV", "D", True), ("API", "X", 0), ("BS", "D", 0),
])
def test_invalid_thickness(standard, detail, thickness):
    with pytest.raises(ValueError, match="thickness"):
        engine(sn_standard=standard, sn_curve_class=detail, thickness=thickness)


@pytest.mark.parametrize("bad", [0, -1, None, True, np.nan, "2"])
def test_invalid_design_factor(bad):
    with pytest.raises(ValueError, match="safety_factor_target"):
        engine(safety_factor_target=bad).calculate_high_stress_range_life([100])


def test_signed_samples_are_promoted_before_adding_the_mean():
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [])
    result = engine(custom_sn_curve=curve).analyze_time_series(
        HISTORY.astype(np.int8), mean_stress=np.full(10, 50, dtype=np.int8))
    assert result["input_statistics"]["stress_range"] == (50, 150)
    # Nine half cycles of range 100 MPa, N = 10^6.
    assert result["damage_results"]["total_damage"] == pytest.approx(4.5e-6)


@pytest.mark.parametrize("bad", [np.nan, True, None, "20"])
def test_invalid_mean_cannot_erase_cycles(bad):
    with pytest.raises(ValueError, match="mean_stress"):
        engine().analyze_time_series(HISTORY, mean_stress=[bad] * 10)


@pytest.mark.parametrize("time", [np.zeros(10), np.arange(10)[::-1], [0]*9 + [np.nan]])
def test_invalid_sampling_times(time):
    with pytest.raises(ValueError, match="[Tt]ime"):
        engine().analyze_time_series(HISTORY, time=time)


def test_sampling_rate_counts_intervals():
    assert engine().analyze_time_series(HISTORY)["input_statistics"]["sampling_rate"] == 1


def test_standardized_moments_use_the_reported_standard_deviation():
    # Nine standardized values of -1/3 and one of +3, population std = 30.
    result = engine().analyze_time_series([0]*9 + [100])
    stats = result["analysis_statistics"]["stress_statistics"]
    assert stats["skewness"] == pytest.approx(8/3)
    assert stats["kurtosis"] == pytest.approx(46/9)


def test_governing_range_by_miner_damage():
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [])
    result = engine(custom_sn_curve=curve).analyze_time_series([0, 100]*12 + [0, 150, 0])
    # 12 * 100^3 / 10^12 exceeds 1 * 150^3 / 10^12.
    stats = result["analysis_statistics"]
    assert stats["damage_distribution"]["max_contribution"] == pytest.approx(12e-6)
    assert stats["cycle_statistics"]["most_damaging_range"] == 100


@pytest.mark.parametrize("bad", [-10, 0, np.nan, True, None, "10"])
def test_duration_must_be_positive_seconds(bad):
    with pytest.raises(ValueError, match="duration"):
        engine().analyze_psd(LINE, HZ, bad)
    with pytest.raises(ValueError, match="duration"):
        quick_frequency_domain_analysis(LINE, HZ, bad)


def test_empty_spectrum():
    with pytest.raises(ValueError, match="frequency"):
        engine().analyze_psd(np.array([]), np.array([]))


def test_rms_uses_full_precision_variance():
    # Unit-width trapezoids give 10000 + 20000 + 10000 MPa^2.
    result = engine().analyze_psd(np.array([0, 20000, 20000, 0], np.int16), np.arange(4))
    assert result["input_statistics"]["rms_stress"] == 200
    assert any("High RMS" in w for w in result["validation"].warnings)


@pytest.mark.parametrize("target,passes", [(20, False), (12.5, True)])
def test_spectral_safety_target(target, passes):
    # 1 Hz line, mean squared Rayleigh range = 8 m0. D = 10 * 8000 / 10^6.
    calc = engine(custom_sn_curve=PowerLawSNCurve("synthetic", 1e6, 2, cutoff_cycles=np.inf),
                  safety_factor_target=target)
    result = calc.analyze_psd(LINE, HZ, 10)
    assert result["damage_results"]["safety_factor"] == pytest.approx(12.5)
    assert result["validation"].is_valid is passes
    assert ("ACCEPTABLE" in calc.generate_report(result)) is passes


def test_time_report_respects_failed_target():
    calc = engine(custom_sn_curve=MultislopeSNCurve("synthetic", [3], [6e7], []),
                  safety_factor_target=20)
    result = calc.analyze_time_series(HISTORY)
    assert result["damage_results"]["total_damage"] == pytest.approx(4.5 / 60)
    assert not result["validation"].is_valid
    report = calc.generate_report(result)
    assert "ACCEPTABLE" not in report and "good condition" not in report


@pytest.mark.parametrize("target", [10, 20])
@pytest.mark.parametrize("factor", [6, 4, 2.5, 1.5, 1])
def test_failed_target_overrides_damage_advice(target, factor):
    # Nine half cycles at 100 MPa. N = A / 100^3, so 1/D = N / 4.5.
    curve = MultislopeSNCurve("synthetic", [3], [4.5e6 * factor], [])
    calc = engine(custom_sn_curve=curve, safety_factor_target=target)
    result = calc.analyze_time_series(HISTORY)
    assert result["damage_results"]["safety_factor"] == pytest.approx(factor)
    assert not result["validation"].is_valid
    assert "Assessment: FAIL" in calc.generate_report(result)


@pytest.mark.parametrize("target,verdict", [(4, "MONITOR"), (10, "FAIL")])
def test_spectral_assessment_uses_calculated_target(target, verdict):
    # D = 10 * 8 * 1000 / 320000 = 0.25, so the factor is 4.
    curve = PowerLawSNCurve("synthetic", 320000, 2, cutoff_cycles=np.inf)
    result = engine(custom_sn_curve=curve, safety_factor_target=target).analyze_psd(LINE, HZ, 10)
    assert result["damage_results"]["safety_factor"] == pytest.approx(4)
    assert f"Assessment: {verdict}" in engine().generate_report(result)


def test_failed_target_preserves_critical_damage_warning():
    # D = 50 * 8 * 1000 / 320000 = 1.25, factor 0.8 below the default 2.
    curve = PowerLawSNCurve("synthetic", 320000, 2, cutoff_cycles=np.inf)
    calc = engine(custom_sn_curve=curve)
    result = calc.analyze_psd(LINE, HZ, 50)
    assert result["damage_results"]["total_damage"] == pytest.approx(1.25)
    report = calc.generate_report(result)
    assessment = next(line for line in report.splitlines() if line.startswith("Assessment:"))
    assert assessment.startswith("Assessment: CRITICAL")
    assert "immediate action" in assessment and "FAIL" in assessment


def test_missing_fatigue_limit_cannot_give_zero_life():
    with pytest.raises(ValueError, match="fatigue_limit"):
        MultislopeSNCurve("synthetic", [3], [1e12], [], np.nan)


def test_empty_stress_ranges():
    with pytest.raises(ValueError, match="stress_ranges"):
        engine().calculate_high_stress_range_life([])


@pytest.mark.parametrize("frequency", [None, np.array(["0", "1", "2"])])
def test_invalid_frequency(frequency):
    with pytest.raises(ValueError, match="frequency"):
        engine().analyze_psd(LINE, frequency)


def test_column_mean_does_not_broadcast_to_ten_histories():
    result = engine().analyze_time_series(HISTORY, mean_stress=np.zeros((10, 1)))
    assert result["input_statistics"]["stress_range"] == (0, 100)


@pytest.mark.parametrize("frequency", [
    np.ma.array([0., 1., 2.], mask=True),
    np.ma.array([0., 1., 2.], mask=[False, True, False]),
    [np.ma.array([0., 1.], mask=[False, True]), 2.],
])
def test_masked_frequency_is_refused(frequency):
    # Unmasked, the 1 Hz line gives D = 1 * 8 * 1000 / 10^6 = 0.008, factor 125.
    calc = engine(custom_sn_curve=PowerLawSNCurve("synthetic", 1e6, 2, cutoff_cycles=np.inf),
                  safety_factor_target=20)
    with pytest.raises(ValueError, match="frequency"):
        calc.analyze_psd(LINE, frequency, 1)


@pytest.mark.parametrize("cycles", [
    np.ma.array([1e6, 8e6], mask=[False, True]),
    np.ma.array(8e6, mask=True),
    np.array([1000000, 8000000], dtype="m8[s]"),
    np.timedelta64(8000000, "s"),
    np.array([1e6, None], dtype=object),
    np.array([1e6, np.inf], dtype=object),
    np.array([1e6 + 0j]),
])
def test_masked_or_hidden_cycles_are_refused(cycles):
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [])
    with pytest.raises(ValueError, match="cycles"):
        curve.get_stress_range(cycles)


def test_integer_cycles_and_frequencies_are_accepted():
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [])
    np.testing.assert_allclose(curve.get_stress_range(np.array([1000000, 8000000], np.int32)),
                               [100, 50])
    calc = engine(custom_sn_curve=PowerLawSNCurve("synthetic", 1e6, 2, cutoff_cycles=np.inf))
    result = calc.analyze_psd(LINE.astype(np.int32), HZ.astype(np.int32), 1)
    assert result["damage_results"]["total_damage"] == pytest.approx(0.008)


@pytest.mark.parametrize("cycles,expected", [
    (1e9, 20.0),          # 10^12/10^9 = 1000, cube root 10 < 20
    (1.25e8, 20.0),       # 10^12/20^3 = 1.25*10^8, the knee itself
    (1e6, 100.0),         # above the limit the curve governs
    (np.inf, 20.0),
])
def test_single_slope_inverse_honours_fatigue_limit(cycles, expected):
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [], 20)
    power = PowerLawSNCurve("synthetic", 1e12, 3, fatigue_limit=20, cutoff_cycles=np.inf)
    assert curve.get_stress_range(cycles) == pytest.approx(expected)
    assert power.get_stress_range(cycles) == pytest.approx(expected)
    # Every range above the result has fewer allowable cycles than requested.
    assert curve.get_allowable_cycles(expected * 1.001) < cycles


def test_multislope_inverse_floor_below_last_knee():
    # 10^14/10^10 = 10^4, fourth root 10 < 20, so the limit governs.
    curve = MultislopeSNCurve("synthetic", [3, 4], [1e12, 1e14], [1e6], 20)
    np.testing.assert_allclose(curve.get_stress_range(np.array([1e10, 1e6])), [20, 100])


def _goodman_engine():
    from digitalmodel.structural.fatigue.sn_curves import MaterialProperties
    curve = MultislopeSNCurve("synthetic", [3], [1e12], [],
                              material=MaterialProperties(400, 300))
    return engine(custom_sn_curve=curve, mean_stress_correction="goodman")


def test_goodman_governing_range_is_observed():
    result = _goodman_engine().analyze_time_series(HISTORY)
    stats = result["analysis_statistics"]
    # Each 0-100 cycle has mean 50: corrected range 100 / (1 - 50/400) = 800/7.
    assert stats["cycle_statistics"]["max_range"] == 100
    assert stats["cycle_statistics"]["most_damaging_range"] == 100
    assert stats["damage_distribution"]["most_damaging_stress"] == pytest.approx(800 / 7)


def test_goodman_ranking_uses_corrected_damage():
    import pandas as pd
    calc = _goodman_engine()
    # 100 at mean 50 -> 800/7 = 114.29; 120 at mean -200 -> 120 / 1.5 = 80.
    cycles = pd.DataFrame({"range": [120., 100.], "mean": [-200., 50.], "count": [1., 1.]})
    damage = calc.damage_calculator.calculate_damage(cycles, calc.sn_curve)
    stats = calc._calculate_analysis_statistics(np.asarray(HISTORY, float), cycles, damage)
    assert stats["cycle_statistics"]["max_range"] == 120
    assert stats["cycle_statistics"]["most_damaging_range"] == 100
    assert stats["damage_distribution"]["max_contribution"] == pytest.approx(
        (800 / 7) ** 3 / 1e12)
