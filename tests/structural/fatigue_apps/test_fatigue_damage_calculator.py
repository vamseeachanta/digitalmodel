from dataclasses import asdict
from types import SimpleNamespace
from unittest.mock import patch

import numpy as np
import pandas as pd
import pytest

from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.structural.fatigue_apps import fatigue_damage_calculator as calculator_module
from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator,
    SNCurveParameters,
)


@pytest.mark.parametrize(
    ("stress_range", "expected_cycles"),
    [(25.0, 3_200_000), (50.0, 100_000), (100.0, 125_000)],
)
def test_bilinear_cycle_threshold(stress_range, expected_cycles):
    # At SCF 2 the effective stresses are 50, 100 and 200 MPa.
    # Distinct branch values at equality expose a change from >= to >.
    curve = SNCurveParameters(
        name="Synthetic", log_a1=12.0, m1=3.0,
        log_a2=15.0, m2=5.0, threshold=1e6,
    )
    calculator = FatigueDamageCalculator(curve, scf=2.0)
    assert calculator.cycles_to_failure(stress_range) == pytest.approx(expected_cycles)


def test_zero_threshold_retains_single_slope():
    curve = SNCurveParameters("single", log_a1=12, m1=3, threshold=0)
    assert FatigueDamageCalculator(curve).cycles_to_failure(100) == pytest.approx(1e6)


def test_integer_spectrum_and_integer_scf():
    curve = SNCurveParameters("custom", 12, 3, 15, 5, 1e6)
    calculator = FatigueDamageCalculator(curve, scf=2)
    assert calculator.calculate_damage(np.array([100]), np.array([1])) == pytest.approx(1 / 125000)


@pytest.mark.parametrize("duration, occurrence", [(0, 100), (200, np.nan), (200, -1)])
def test_legacy_annualization_rejects_invalid_exposure(tmp_path, duration, occurrence):
    from digitalmodel.structural.fatigue_apps.fatigue_damage import (
        FatigueDamageCalculator as LegacyCalculator,
    )
    with pytest.raises(ValueError):
        LegacyCalculator(output_dir=tmp_path).calculate_annual_damage(0.01, duration, occurrence)


@pytest.mark.parametrize("field, value", [
    ("threshold", np.nan), ("threshold", -1), ("log_a2", np.nan),
    ("m2", 0), ("m2", -5), ("m1", np.inf), ("log_a1", np.nan),
])
def test_invalid_curve_cannot_silently_select_a_branch(field, value):
    curve = SNCurveParameters("custom", 12, 3, 15, 5, 1e6)
    setattr(curve, field, value)
    with pytest.raises(ValueError, match=field):
        FatigueDamageCalculator(curve).cycles_to_failure(25)


def test_zero_stress_has_infinite_life():
    assert FatigueDamageCalculator().cycles_to_failure(0.0) == np.inf


@pytest.mark.parametrize("ranges, counts", [
    ([25, 200], [1]), ([np.nan], [1]), ([-10], [1]), ([200], [np.nan]),
    ([200], [-1]), ([np.inf], [1]),
])
@pytest.mark.parametrize("legacy", [False, True])
def test_damage_rejects_invalid_spectrum(ranges, counts, legacy, tmp_path):
    from digitalmodel.structural.fatigue_apps.fatigue_damage import (
        FatigueDamageCalculator as LegacyCalculator,
    )
    calculator = LegacyCalculator(output_dir=tmp_path) if legacy else FatigueDamageCalculator()
    with pytest.raises(ValueError):
        calculator.calculate_damage(np.array(ranges), np.array(counts))


@pytest.mark.parametrize("scf, years, duration, weight", [
    (0, 20, 200, 1), (np.nan, 20, 200, 1), (1, 0, 200, 1),
    (1, 20, 0, 1), (1, 20, -1, 1), (1, 20, 200, np.nan), (1, 20, 200, 50),
])
def test_invalid_life_inputs_cannot_pass_check(scf, years, duration, weight):
    with pytest.raises(ValueError):
        calculator = FatigueDamageCalculator(scf=scf, design_life_years=years)
        calculator.calculate_fatigue_life(np.array([200.]), np.array([1.]), duration, weight)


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


def test_dnv_d_air_uses_intersection_of_rounded_branches():
    curve = FatigueDamageCalculator.CURVES["DNV_D_AIR"]
    life = FatigueDamageCalculator(curve).cycles_to_failure
    intersection = 10 ** ((curve.log_a2 - curve.log_a1) / (curve.m2 - curve.m1))
    below, above = intersection * 0.99999, intersection * 1.00001
    assert life(below) == pytest.approx(curve.a2 / below**curve.m2, rel=1e-10)
    assert life(above) == pytest.approx(curve.a1 / above**curve.m1, rel=1e-10)
    assert life(52.6421) > life(52.6422)


@pytest.mark.parametrize(("key", "cycles_at_200_mpa"), [
    ("ABS_E_AIR", 130_000), ("ABS_F_AIR", 78_750),
    ("ABS_E_CP", 52_000), ("ABS_F_CP", 31_500),
])
def test_abs_citation_resolves_to_june_2020(key, cycles_at_200_mpa):
    citation = FatigueDamageCalculator.CURVE_CITATIONS[key]
    assert citation.revision == "June 2020"
    calculator = FatigueDamageCalculator(FatigueDamageCalculator.CURVES[key])
    assert calculator.cycles_to_failure(200) == pytest.approx(cycles_at_200_mpa)


@pytest.mark.parametrize("key", ["ABS_E_AIR", "ABS_F_AIR", "ABS_E_CP", "ABS_F_CP"])
def test_abs_life_rejects_stale_revision(key, tmp_path, monkeypatch):
    citation = FatigueDamageCalculator.CURVE_CITATIONS[key]
    page = tmp_path / citation.wiki_path
    page.parent.mkdir(parents=True)
    page.write_text(
        f"---\ncode_id: {citation.code_id}\npublisher: {citation.publisher}\n"
        "revision: February 2014\n---\n", encoding="utf-8",
    )
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    calculator = FatigueDamageCalculator(FatigueDamageCalculator.CURVES[key])
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        calculator.cycles_to_failure(200)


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


@pytest.fixture
def named_processor(tmp_path, monkeypatch):
    from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
        IntegratedFatigueProcessorWithNaming,
    )
    monkeypatch.chdir(tmp_path)
    config = SimpleNamespace(weight=100, description="test")
    handler = SimpleNamespace(configurations={"test": config})
    return IntegratedFatigueProcessorWithNaming(handler, str(tmp_path))


@pytest.mark.parametrize("sea_states", [False, True])
def test_strut_life_uses_summed_condition_damage(named_processor, sea_states):
    processor = named_processor
    if sea_states:
        method, single = processor.process_configuration_with_sea_states, "process_single_sea_state"
    else:
        method, single = processor.process_configuration, "process_single_condition"
    def condition_result(config, condition, strut, save):
        damage = {1: [0.01, 0.01], 2: [0.015, 0], 3: [0, 0]}[strut][condition.id - 1]
        return dict(strut=strut, annual_damage=damage,
                    fatigue_life_years=1 / damage if damage else np.inf)

    conditions = [SimpleNamespace(id=i) for i in (1, 2)]
    with patch.object(processor, single, side_effect=condition_result):
        _, result = method("test", [1, 2, 3], conditions, False)
    assert result["min_fatigue_life"] == pytest.approx(50)
    assert result["critical_strut"] == "Strut1"
    assert result["strut_lives"]["Strut3"] == np.inf


def test_missing_occurrence_cannot_give_infinite_life(tmp_path, monkeypatch):
    from digitalmodel.structural.fatigue_apps.integrated_processor import IntegratedFatigueProcessor

    monkeypatch.chdir(tmp_path)
    tension = np.array([0, 400, 0])
    handler = SimpleNamespace(load_strut_data=lambda *args: (None, tension))
    processor = IntegratedFatigueProcessor(handler)
    condition = processor.fatigue_conditions[0]
    condition.occurrence = np.nan
    with patch.object(processor, "select_closest_reference", return_value="ref"):
        with pytest.raises(ValueError, match="occurrence"):
            processor.process_fatigue_condition("test", condition, 1)


def test_named_processor_rejects_missing_occurrence(named_processor):
    tension = np.array([0, 400, 0])
    condition = SimpleNamespace(id=1, occurrence=np.nan)
    with patch.object(named_processor.load_scaler, "process_fatigue_condition",
                      return_value=(tension, {})):
        with pytest.raises(ValueError, match="occurrence"):
            named_processor.process_single_condition("test", condition, 1, False)


def test_damage_export_per_cycle_by_stress(named_processor):
    processor = named_processor
    tension = np.array([0, 400, 0, 800, 0])
    metadata = dict(wind_scale_factor=1, wave_scale_factor=1)
    with patch.object(processor.load_scaler, "process_fatigue_condition",
                      return_value=(tension, metadata)):
        processor.process_single_condition("test", SimpleNamespace(id=1, occurrence=100), 1)
    rows = pd.read_csv(processor.namers["test"].get_damage_filename(1, 1))
    assert set(rows.Stress_Range_MPa) == {100, 200}
    np.testing.assert_allclose(rows.Damage_Per_Cycle, rows.Stress_Range_MPa**3 / 1.04e12)


def test_sn_plot_matches_calculator_on_both_branches(tmp_path):
    from matplotlib import pyplot as plt
    from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer

    calculator = FatigueDamageCalculator()
    stresses = np.array([25, 200])
    figure = FatigueVisualizer(tmp_path).plot_sn_curve(asdict(calculator.sn_curve), stresses)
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


@pytest.mark.parametrize("missing", ["log_a2", "m2"])
def test_sn_plot_requires_both_second_branch_parameters(missing, tmp_path):
    from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer

    params = dict(log_a1=12, m1=3, log_a2=15, m2=5, threshold=1e6)
    del params[missing]
    with pytest.raises(KeyError, match=missing):
        FatigueVisualizer(tmp_path).plot_sn_curve(params, np.array([25]))


def test_visualization_driver_uses_abs_e_air(tmp_path):
    from digitalmodel.structural.fatigue_apps import visualizer

    (tmp_path / "fatigue_analysis_results.csv").write_text("max_stress_range\n200\n")
    (tmp_path / "analysis_summary.json").write_text("{}")
    with patch.object(visualizer, "FatigueVisualizer", autospec=True) as visualizer_type:
        visualizer.generate_all_visualizations(str(tmp_path), str(tmp_path))
    plot = visualizer_type.return_value.plot_sn_curve
    plot.assert_called_once()
    parameters, stresses = plot.call_args.args
    assert list(stresses) == [200]
    calculator = FatigueDamageCalculator(SNCurveParameters(**parameters))
    assert_abs_knee(calculator.cycles_to_failure, 1.04e12, 2.30e15, 1e7, 47.0)


@pytest.mark.parametrize("missing", ["log_a2", "m2"])
@pytest.mark.parametrize("stress", [25, 200])
def test_calculator_requires_both_second_branch_parameters(missing, stress):
    params = dict(name="Synthetic", log_a1=12, m1=3, log_a2=15, m2=5, threshold=1e6)
    del params[missing]
    calculator = FatigueDamageCalculator(SNCurveParameters(**params))
    with pytest.raises(KeyError, match=missing):
        calculator.cycles_to_failure(stress)


def write_citation_page(root, citation, revision=None):
    page = root / citation.wiki_path
    page.parent.mkdir(parents=True, exist_ok=True)
    page.write_text(
        f"---\ncode_id: {citation.code_id}\npublisher: {citation.publisher}\n"
        f"revision: {revision or citation.revision}\n---\n", encoding="utf-8",
    )
    return page


@pytest.mark.parametrize("layout", ["standalone", "overlay"])
@pytest.mark.parametrize("key", ["ABS_E_AIR", "ABS_F_AIR", "ABS_E_CP", "ABS_F_CP"])
def test_preset_citation_is_validated_once_per_page_version(key, layout, tmp_path, monkeypatch):
    citation = FatigueDamageCalculator.CURVE_CITATIONS[key]
    root = tmp_path if layout == "standalone" else tmp_path / "knowledge"
    write_citation_page(root, citation)
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    with patch.object(calculator_module, "validate_citation", wraps=calculator_module.validate_citation) as validate:
        for stress in (25, 200, 50):
            calculator = FatigueDamageCalculator(FatigueDamageCalculator.CURVES[key])
            calculator.cycles_to_failure(stress)
        assert validate.call_count == 1


def test_cached_citation_rejects_changed_page(tmp_path, monkeypatch):
    citation = FatigueDamageCalculator.CURVE_CITATIONS["ABS_E_AIR"]
    write_citation_page(tmp_path, citation)
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    calculator = FatigueDamageCalculator()
    assert calculator.cycles_to_failure(200) == pytest.approx(130_000)
    write_citation_page(tmp_path, citation, "February 2014")
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        calculator.cycles_to_failure(200)
    write_citation_page(tmp_path, citation)
    assert calculator.cycles_to_failure(200) == pytest.approx(130_000)


def test_cached_citation_rejects_removed_page(tmp_path, monkeypatch):
    citation = FatigueDamageCalculator.CURVE_CITATIONS["ABS_E_AIR"]
    page = write_citation_page(tmp_path, citation)
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    calculator = FatigueDamageCalculator()
    calculator.cycles_to_failure(200)
    # Move the generated fixture aside; a successful cache entry cannot replace it.
    page.rename(page.with_suffix(".removed"))
    with pytest.raises(CitationResolutionError, match="page_missing"):
        calculator.cycles_to_failure(200)


def test_cached_citation_rejects_changed_wiki_selection(tmp_path, monkeypatch):
    citation = FatigueDamageCalculator.CURVE_CITATIONS["ABS_E_AIR"]
    write_citation_page(tmp_path / "valid", citation)
    write_citation_page(tmp_path / "stale", citation, "February 2014")
    calculator = FatigueDamageCalculator()
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path / "valid"))
    calculator.cycles_to_failure(200)
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path / "stale"))
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        calculator.cycles_to_failure(200)
