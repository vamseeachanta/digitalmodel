"""Regression checks for the dated BS Class C in-air design curve."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import FatigueDamageCalculator
from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves, get_bs_curve


def test_class_c_design_source():
    record = get_library_curve("BS7608:C:air")
    assert record.standard_edition == "2014+A1:2015"
    assert "clause 16.2, Table 18" in record.note


@pytest.mark.parametrize("selector", ["structural", "signal"])
def test_class_c_design_life_and_inverse(selector):
    curve = (
        get_bs_curve("C") if selector == "structural"
        else SNCurve("standard", standard="BS", **{"class": "C"})
    )
    # Table 18: N = 10^13.6262 / S^3.5. Clause 16.4: continue from the
    # 50 million cycle knee with N = 50e6 * (49.3735420411 / S)^5.5.
    stresses = [40.0, 49.3735420411, 60.0, 120.0]
    lives = [159169047.232, 50000000.0, 25273804.6094, 2233909.82821]
    np.testing.assert_allclose(curve.get_allowable_cycles(stresses), lives, rtol=1e-10)
    np.testing.assert_allclose(curve.get_stress_range(lives), stresses, rtol=1e-10)
    assert curve.get_allowable_cycles(60) == pytest.approx(lives[2], rel=1e-10)


def test_signal_damage_uses_design_curve_at_branch_switch():
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    cycles = pd.DataFrame({"range": [40.0, 60.0], "count": 1.0})
    damage = FatigueDamageCalculator().calculate_damage(cycles, curve.get_curve_parameters())
    # One cycle in each bin: 1/159169047.232 + 1/25273804.6094.
    assert damage["total_damage"] == pytest.approx(4.58492872066e-8, rel=1e-10, abs=0)


@pytest.mark.parametrize("missing", [np.nan, "NaN"])
def test_counted_cycle_with_missing_range_rejected(missing):
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    cycles = pd.DataFrame({"range": [missing], "count": [1.0]})
    with pytest.raises(ValueError, match="stress range"):
        FatigueDamageCalculator().calculate_damage(cycles, curve.get_curve_parameters())


@pytest.mark.parametrize("entry", [
    "{curve_id: missing}",
    "{curve_id: 'BS7608:D:air'}",
    "{curve_id: null, A: 1, m: 3, fatigue_limit: 63}",
    "{A: invalid, m: 3, fatigue_limit: 63}",
    "{}",
])
def test_invalid_yaml_class_c_entry_rejected(monkeypatch, tmp_path, entry):
    data = tmp_path / "sn_curves.yaml"
    data.write_text(f"standards:\n  BS:\n    curves:\n      C: {entry}\n")
    monkeypatch.setattr(StandardSNCurves, "_find_sn_data_file", lambda: data)
    monkeypatch.setattr(StandardSNCurves, "_loaded_from_yaml", False)
    monkeypatch.setattr(StandardSNCurves, "BS_CURVES", StandardSNCurves.BS_CURVES.copy())
    with pytest.raises(ValueError, match="BS.*C"):
        get_bs_curve("C")


def test_legacy_yaml_cannot_restore_undated_class_c(monkeypatch, tmp_path):
    data = tmp_path / "sn_curves.yaml"
    data.write_text("standards: {BS: {curves: {C: {A: 1.0e12, m: 3, fatigue_limit: 63}}}}")
    monkeypatch.setattr(StandardSNCurves, "_find_sn_data_file", lambda: data)
    monkeypatch.setattr(StandardSNCurves, "_loaded_from_yaml", False)
    monkeypatch.setattr(StandardSNCurves, "BS_CURVES", StandardSNCurves.BS_CURVES.copy())
    actual = get_bs_curve("C").get_allowable_cycles(40.0)
    assert actual == pytest.approx(159169047.232, rel=1e-10)


@pytest.mark.parametrize("method", ["failure_probability", "monte_carlo_fatigue", "sensitivity_analysis"])
@pytest.mark.parametrize("cov", [0.0, 0.1])
def test_single_slope_reliability_rejects_class_c(method, cov):
    from digitalmodel.structural.fatigue import fatigue_reliability

    curve = get_bs_curve("C")
    with pytest.raises(ValueError, match="single.slope"):
        getattr(fatigue_reliability, method)(
            curve, 40.0, 125e6, cov_stress=cov, cov_sn=cov,
        )


@pytest.mark.parametrize("selector", ["signal", "structural"])
@pytest.mark.parametrize("counts", [np.nan, [25273804.6094, np.nan, 159169047.232]])
def test_class_c_inverse_propagates_missing_counts(selector, counts):
    curve = (get_bs_curve("C") if selector == "structural" else
             SNCurve("standard", standard="BS", **{"class": "C"}))
    expected = np.nan if np.ndim(counts) == 0 else [60.0, np.nan, 40.0]
    np.testing.assert_allclose(curve.get_stress_range(counts), expected, rtol=1e-10)


@pytest.mark.parametrize("field", ["A", "A1", "A2", "m", "m1", "m2", "N_transition"])
def test_class_c_rejects_conflicting_exported_parameters(field):
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    params = curve.get_curve_parameters()
    params.pop("type")
    params[field] *= 0.5
    with pytest.raises(ValueError, match="Conflicting.*BS7608:C:air"):
        SNCurve("bilinear", **params)


def test_class_c_damage_rejects_conflicting_parameters():
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    params = curve.get_curve_parameters()
    params["A"] *= 0.5
    params["A1"] *= 0.5
    params["A2"] *= 0.5
    cycles = pd.DataFrame({"range": [120.0], "count": [1.0]})
    with pytest.raises(ValueError, match="Conflicting.*BS7608:C:air"):
        FatigueDamageCalculator().calculate_damage(cycles, params)


def test_class_c_id_only_resolves_both_directions():
    curve = SNCurve("bilinear", curve_id="BS7608:C:air")
    np.testing.assert_allclose(curve.get_allowable_cycles([40.0, 60.0]),
                               [159169047.232, 25273804.6094], rtol=1e-10)
    np.testing.assert_allclose(curve.get_stress_range([159169047.232, 25273804.6094]),
                               [40.0, 60.0], rtol=1e-10)


@pytest.mark.parametrize("method", ["miners", "modified_miners", "nonlinear"])
@pytest.mark.parametrize("value", ["NaN", "invalid", np.nan])
def test_all_damage_methods_reject_invalid_ranges(method, value):
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    cycles = pd.DataFrame({"range": [value], "count": [1.0]})
    original = cycles.copy(deep=True)
    with pytest.raises(ValueError, match="stress range"):
        FatigueDamageCalculator(method).calculate_damage(cycles, params)
    pd.testing.assert_frame_equal(cycles, original)


def test_numeric_string_ranges_do_not_mutate_input():
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    cycles = pd.DataFrame({"range": ["40", "60"], "count": [1.0, 1.0]})
    original = cycles.copy(deep=True)
    damage = FatigueDamageCalculator().calculate_damage(cycles, params)
    assert damage["total_damage"] == pytest.approx(4.58492872066e-8, rel=1e-10, abs=0)
    pd.testing.assert_frame_equal(cycles, original)


@pytest.mark.parametrize("consumer", ["forward", "inverse", "damage"])
def test_class_c_rejects_parameter_mutation(consumer):
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    curve.params["A1"] *= 0.5
    with pytest.raises(ValueError, match="Conflicting.*BS7608:C:air"):
        if consumer == "forward":
            curve.get_allowable_cycles(120.0)
        elif consumer == "inverse":
            curve.get_stress_range(2233909.82821)
        else:
            params = {"type": "bilinear", **curve.params}
            cycles = pd.DataFrame({"range": [120.0], "count": [1.0]})
            FatigueDamageCalculator().calculate_damage(cycles, params)


@pytest.mark.parametrize("selector", ["signal", "structural"])
def test_class_c_inverse_infinite_life_is_zero(selector):
    curve = (get_bs_curve("C") if selector == "structural" else
             SNCurve("standard", standard="BS", **{"class": "C"}))
    assert curve.get_stress_range(np.inf) == 0.0


def test_structural_class_c_carries_citation():
    from digitalmodel.citations.schema import Citation

    curve = get_bs_curve("C")
    assert len(curve.citations) == 1
    citation = curve.citations[0]
    assert isinstance(citation, Citation)
    assert citation.code_id == "BS-7608"
    assert citation.publisher == "BSI"
    assert citation.revision == "2014+A1:2015"
    assert citation.source_sibling == "generic"
    assert "16.2" in citation.section
    assert "Table 18" in citation.section
    assert "16.4" in citation.section


@pytest.mark.parametrize("metadata", [None, "wrong-edition"])
def test_class_c_citation_fails_closed(monkeypatch, tmp_path, metadata):
    from digitalmodel.citations.schema import CitationResolutionError
    from digitalmodel.structural.fatigue import sn_curves

    if metadata is not None:
        reference = tmp_path / "wikis" / "bs-7608.md"
        reference.parent.mkdir()
        reference.write_text(
            "---\ncode_id: BS-7608\npublisher: BSI\n"
            f"revision: {metadata}\n---\nSynthetic metadata for a rejection test.\n"
        )
    monkeypatch.setattr(sn_curves, "BS7608_BASIS_ROOT", tmp_path, raising=False)
    with pytest.raises(CitationResolutionError):
        get_bs_curve("C")


@pytest.mark.parametrize("method", ["failure_probability", "monte_carlo_fatigue", "sensitivity_analysis"])
@pytest.mark.parametrize("representation", ["dnv", "bilinear"])
def test_single_slope_reliability_rejects_other_bilinear_curves(method, representation):
    from digitalmodel.structural.fatigue import fatigue_reliability
    from digitalmodel.structural.fatigue.sn_curves import BilinearSNCurve, get_dnv_curve

    curve = (get_dnv_curve("D") if representation == "dnv" else
             BilinearSNCurve("custom", 1e12, 3.0, 1e15, 5.0, 1e7))
    with pytest.raises(ValueError, match="single.slope"):
        getattr(fatigue_reliability, method)(curve, 40.0, 125e6)


@pytest.mark.parametrize("method", ["get_allowable_cycles", "get_stress_range"])
def test_class_c_citation_revalidated_at_calculation(tmp_path, method):
    from digitalmodel.citations.schema import CitationResolutionError

    curve = get_bs_curve("C")
    curve.citation_root = tmp_path
    with pytest.raises(CitationResolutionError):
        getattr(curve, method)(40.0)


@pytest.mark.parametrize("field", ["A", "A1", "A2", "m", "m1", "m2", "N_transition"])
def test_class_c_numeric_string_parameters_round_trip(field):
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    params.pop("type")
    params[field] = str(params[field])
    curve = SNCurve("bilinear", **params)
    lives = curve.get_allowable_cycles([40.0, 120.0])
    np.testing.assert_allclose(curve.get_stress_range(lives), [40.0, 120.0], rtol=1e-10)


def test_class_c_damage_rejects_conflicting_type():
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    params["type"] = "power_law"
    cycles = pd.DataFrame({"range": [40.0], "count": [1.0]})
    with pytest.raises(ValueError, match="BS7608:C:air.*bilinear"):
        FatigueDamageCalculator().calculate_damage(cycles, params)


@pytest.mark.parametrize("ranges", [
    pd.Series([pd.NaT]),
    pd.Series([pd.Timestamp("2020-01-01")]),
    pd.Series([pd.Timedelta(40, unit="ns")]),
    pd.Series([40, True], dtype=object),
    pd.Series([40 + 3j]),
    pd.Series([-40.0]),
], ids=["missing-date", "timestamp", "timedelta", "boolean", "complex", "negative"])
def test_damage_rejects_nonphysical_ranges(ranges):
    cycles = pd.DataFrame({"range": ranges, "count": 1.0})
    calculator = FatigueDamageCalculator()
    with pytest.raises(ValueError, match="stress range"):
        calculator.calculate_damage(cycles, {"curve_id": "BS7608:C:air"})
    assert calculator.damage_history == []


@pytest.mark.parametrize("extra", [{}, {"fatigue_limit": "78.2"}])
def test_nonlinear_damage_resolves_class_c_parameters(extra):
    cycles = pd.DataFrame({"range": [40.0], "count": [1.0]})
    damage = FatigueDamageCalculator("nonlinear").calculate_damage(
        cycles, {"curve_id": "BS7608:C:air", **extra},
    )
    expected = (1.0 / 159169047.232) ** (0.4 * 40.0 / 78.2)
    assert damage["total_damage"] == pytest.approx(expected, rel=1e-10)


def test_nonlinear_damage_zero_stress_bin():
    cycles = pd.DataFrame({"range": [0.0], "count": [1.0]})
    damage = FatigueDamageCalculator("nonlinear").calculate_damage(
        cycles, {"curve_id": "BS7608:C:air"},
    )
    assert damage["total_damage"] == 0.0


def test_damage_checks_class_c_parameters_with_empty_histogram():
    cycles = pd.DataFrame({"range": [], "count": []})
    with pytest.raises(ValueError, match="BS7608:C:air"):
        FatigueDamageCalculator().calculate_damage(
            cycles, {"curve_id": "BS7608:C:air", "m": 3.0},
        )
