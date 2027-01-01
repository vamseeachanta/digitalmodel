from dataclasses import asdict
from decimal import Decimal
from types import SimpleNamespace
from unittest.mock import patch

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator,
    SNCurveParameters,
    calculate_combined_damage,
)


YEAR = 31_557_600  # 365.25 days in seconds
CURVE = SNCurveParameters("Synthetic", 12, 3)  # N = 10^12 / S^3 with S in MPa


@pytest.mark.parametrize("curve,cycles", [
    (SNCurveParameters("Synthetic", 12, np.uint8(3)), 100_000),
    (SNCurveParameters("Synthetic", np.int64(19), 5), 100_000_000),
    (SNCurveParameters("Synthetic", 12, 3, 16, np.uint8(5), 1e6), 100_000),
])
def test_scalar_curve_parameters_preserve_failure(curve, cycles):
    # At 100 MPa, N = 10^6 (both branches at the knee) or 10^9.
    calc = FatigueDamageCalculator(curve)
    result = calc.calculate_fatigue_life([100], [cycles], YEAR)
    assert result["annual_damage"] == pytest.approx(0.1)
    assert result["fatigue_life_years"] == pytest.approx(10)
    assert not result["passes_check"]  # 10 < 20 years


@pytest.mark.parametrize("log_a,m", [(400.0, 3), (-400.0, 3), (12, 1000)])
def test_unrepresentable_cycles_refused(log_a, m):
    with pytest.raises(ValueError, match="cycles"):
        FatigueDamageCalculator(SNCurveParameters("Synthetic", log_a, m)).cycles_to_failure(100)


def test_empty_bins_do_not_establish_life():
    calc = FatigueDamageCalculator(CURVE)
    with pytest.raises(ValueError, match="stress_ranges"):
        calc.calculate_fatigue_life([], [], YEAR)
    assert calc.calculate_fatigue_life([0], [1], YEAR)["annual_damage"] == 0


def test_decimal_duration():
    # 100,000 / 1,000,000 per year, fully exposed.
    calc = FatigueDamageCalculator(CURVE)
    result = calc.calculate_fatigue_life([100], [100_000], Decimal(YEAR))
    assert result["annual_damage"] == pytest.approx(0.1)


def test_annual_scaling_cannot_pass_nan():
    with pytest.raises(ValueError, match="time_duration"):
        FatigueDamageCalculator(CURVE).calculate_fatigue_life([0], [1], 1e-310)


@pytest.mark.parametrize("bins", [True, None, "1", [50, 150]])
def test_histogram_requires_integer_bin_count(bins):
    calc = FatigueDamageCalculator(CURVE)
    calc.calculate_damage([100, 200], [100_000, 100_000])
    with pytest.raises(ValueError, match="n_bins"):
        calc.get_damage_histogram(bins)
    # 100,000 * (100^3 + 200^3) / 10^12 = 0.9
    assert calc.get_damage_histogram(2).damage.sum() == pytest.approx(0.9)


@pytest.mark.parametrize("configs,weights", [
    (None, None), ({"a": None}, None), ({"a": {}}, None),
    ({"a": {"annual_damage": 0.1}}, True),
])
def test_combination_requires_damage_records(configs, weights):
    with pytest.raises(ValueError, match="configurations|annual_damage|weights"):
        calculate_combined_damage(configs, weights)


def test_decimal_annual_damage():
    result = calculate_combined_damage({"a": {"annual_damage": Decimal("0.1")}})
    assert result["combined_fatigue_life"] == pytest.approx(10)  # 1 / 0.1


@pytest.mark.parametrize("weights", [{"a": 100, "b": 0}, {"a": 0.75, "b": 0.75}])
def test_configuration_exposure_cannot_exceed_one_year(weights):
    configs = {key: {"annual_damage": 0.1} for key in weights}
    with pytest.raises(ValueError, match="weight"):
        calculate_combined_damage(configs, weights)
    result = calculate_combined_damage(configs, {"a": 0.75, "b": 0.25})
    assert result["combined_fatigue_life"] == pytest.approx(10)  # 1 / (0.075 + 0.025)


@pytest.mark.parametrize(
    ("stress_range", "expected_cycles"),
    [(25.0, 32_000_000), (50.0, 1_000_000), (100.0, 125_000)],
)
def test_bilinear_cycle_threshold(stress_range, expected_cycles):
    # At SCF 2 the effective stresses are 50, 100 and 200 MPa.
    curve = SNCurveParameters(
        name="Synthetic", log_a1=12.0, m1=3.0,
        log_a2=16.0, m2=5.0, threshold=1e6,
    )
    calculator = FatigueDamageCalculator(curve, scf=2.0)
    assert calculator.cycles_to_failure(stress_range) == pytest.approx(expected_cycles)


def test_bilinear_life_decreases_across_knee():
    curve = SNCurveParameters("Synthetic", 12.0, 3.0, 16.0, 5.0, 1e6)
    life = FatigueDamageCalculator(curve, scf=2.0).cycles_to_failure
    assert life(50.0) == pytest.approx(1_000_000)
    assert life(50.001) == pytest.approx(1e12 / 100.002**3)
    assert life(50.001) < life(50.0)


def test_inconsistent_bilinear_knee_rejected():
    with pytest.raises(ValueError, match="knee"):
        curve = SNCurveParameters("Synthetic", 12.0, 3.0, 15.0, 5.0, 1e6)
        FatigueDamageCalculator(curve, scf=2).cycles_to_failure(50)


def test_dnv_d_air_life_decreases_across_rounded_knee():
    curve = FatigueDamageCalculator.CURVES["DNV_D_AIR"]
    life = FatigueDamageCalculator(curve).cycles_to_failure
    assert life(52.64) > life(52.65)
    join = (curve.a2 / curve.a1) ** (1 / (curve.m2 - curve.m1))
    assert life(join * 0.99999) == pytest.approx(curve.a2 / (join * 0.99999)**5)
    assert life(join * 1.00001) == pytest.approx(curve.a1 / (join * 1.00001)**3)


@pytest.mark.parametrize("missing", ["log_a2", "m2"])
def test_plot_rejects_incomplete_bilinear_parameters(tmp_path, missing):
    from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer

    parameters = dict(log_a1=12, m1=3, log_a2=16, m2=5, threshold=1e6)
    del parameters[missing]
    with pytest.raises(ValueError, match=missing):
        FatigueVisualizer(tmp_path).plot_sn_curve(parameters, np.array([50.0]))


def assert_abs_knee(life, a, c, nq, sq):
    # Both printed intercepts and the nominal knee are independently rounded.
    nominal_stress = (a / nq) ** (1 / 3)
    intersection = (c / a) ** 0.5
    for stress, coefficient, slope in ((sq / 2, c, 5), (sq * 2, a, 3)):
        expected = coefficient / stress**slope
        assert life(stress) == pytest.approx(expected, rel=1e-6)
        assert life(stress) * (stress / sq)**slope == pytest.approx(nq, rel=0.01)
    for knee in (nominal_stress, intersection):
        below, at, above = (life(knee * factor) for factor in (1 - 1e-7, 1, 1 + 1e-7))
        assert below > at > above
        assert at == pytest.approx(nq, rel=0.01)
        assert below == pytest.approx(above, rel=2e-6)


@pytest.mark.parametrize(("key", "a", "c", "nq", "sq"), [
    ("ABS_E_AIR", 1.04e12, 2.30e15, 1.0e7, 47.0),
    ("ABS_F_AIR", 6.30e11, 9.97e14, 1.0e7, 39.8),
    ("ABS_E_CP", 4.16e11, 2.30e15, 1.01e6, 74.4),
    ("ABS_F_CP", 2.52e11, 9.97e14, 1.01e6, 62.9),
])
def test_abs_preset_in_mpa(key, a, c, nq, sq):
    curve = FatigueDamageCalculator.CURVES[key]
    assert curve.stress_units == "MPa"
    assert curve.threshold == nq
    assert_abs_knee(FatigueDamageCalculator(curve).cycles_to_failure, a, c, nq, sq)


@pytest.mark.parametrize("preset", ["legacy", "integrated", "integrated_with_naming"])
def test_abs_e_air_consumers(preset, tmp_path, monkeypatch):
    from digitalmodel.structural.fatigue_apps.fatigue_damage import SNCurve
    from digitalmodel.structural.fatigue_apps.integrated_processor import IntegratedFatigueProcessor
    from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
        IntegratedFatigueProcessorWithNaming,
    )

    monkeypatch.chdir(tmp_path)
    handler = SimpleNamespace(configurations={})
    if preset == "legacy":
        life = SNCurve().calculate_cycles_to_failure
    elif preset == "integrated":
        life = IntegratedFatigueProcessor(handler).fatigue_calculator.cycles_to_failure
    else:
        processor = IntegratedFatigueProcessorWithNaming(handler, str(tmp_path))
        life = processor.fatigue_calculator.cycles_to_failure
    assert_abs_knee(life, 1.04e12, 2.30e15, 1e7, 47.0)


def test_sn_plot_matches_calculator_on_both_branches(tmp_path):
    from matplotlib import pyplot as plt
    from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer

    calculator = FatigueDamageCalculator(scf=1.5)
    stresses = np.array([25, 200])
    parameters = {**asdict(calculator.sn_curve), "scf": calculator.scf}
    figure = FatigueVisualizer(tmp_path).plot_sn_curve(parameters, stresses)
    try:
        axes = figure.axes[0]
        line = axes.lines[0]
        expected = [calculator.cycles_to_failure(s) for s in line.get_ydata()]
        np.testing.assert_allclose(line.get_xdata(), expected)
        points = axes.collections[0].get_offsets()
        expected_points = [calculator.cycles_to_failure(float(s)) for s in stresses]
        np.testing.assert_allclose(points[:, 0], expected_points)
        np.testing.assert_array_equal(points[:, 1], stresses)
    finally:
        plt.close(figure)


def test_visualization_driver_requires_explicit_curve_for_legacy_run(tmp_path):
    from digitalmodel.structural.fatigue_apps import visualizer

    (tmp_path / "fatigue_analysis_results.csv").write_text("max_stress_range\n100\n")
    (tmp_path / "analysis_summary.json").write_text("{}")
    with patch.object(visualizer, "FatigueVisualizer", autospec=True) as visualizer_type:
        with pytest.raises(ValueError, match="explicit"):
            visualizer.generate_all_visualizations(str(tmp_path), str(tmp_path))
        visualizer_type.return_value.plot_sn_curve.assert_not_called()
        # The pre-PR run used this branch throughout the plotted stress range.
        legacy = {"name": "Legacy ABS E", "log_a1": 11.170, "m1": 5}
        visualizer.generate_all_visualizations(str(tmp_path), str(tmp_path), legacy)
    plot = visualizer_type.return_value.plot_sn_curve
    plot.assert_called_once()
    parameters, stresses = plot.call_args.args
    assert list(stresses) == [100]
    calculator = FatigueDamageCalculator(SNCurveParameters(**parameters))
    assert calculator.cycles_to_failure(100) == pytest.approx(14.79, abs=0.01)


def test_histogram_bins_keep_labels_sums_and_empty_bins():
    """Grouping by bin code: no Interval hashing warning, same labels and sums."""
    import warnings

    calc = FatigueDamageCalculator(CURVE)
    calc.calculate_damage([100, 200], [100_000, 100_000])
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        hist = calc.get_damage_histogram(np.int32(3))
    assert [str(b) for b in hist.stress_bin] == [
        "(99.9, 133.333]", "(133.333, 166.667]", "(166.667, 200.0]"]
    assert isinstance(hist.stress_bin.dtype, pd.CategoricalDtype)
    # 100,000 * 100^3 / 10^12 = 0.1; middle bin empty; 100,000 * 200^3 / 10^12 = 0.8
    assert hist.damage.tolist() == pytest.approx([0.1, 0.0, 0.8])
    assert hist.cycles.tolist() == [100_000.0, 0.0, 100_000.0]
    assert hist.damage_percent.tolist() == pytest.approx([10.0, 0.0, 80.0])


@pytest.mark.parametrize("bins", [np.timedelta64(2), np.datetime64("2026-01-01")])
def test_histogram_refuses_time_bin_counts(bins):
    calc = FatigueDamageCalculator(CURVE)
    calc.calculate_damage([100, 200], [100_000, 100_000])
    with pytest.raises((TypeError, ValueError), match="n_bins"):
        calc.get_damage_histogram(bins)
