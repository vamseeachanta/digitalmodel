"""Regression checks for the dated BS Class C in-air design curve."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.citations import Citation, CitationResolutionError
from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve
from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import FatigueDamageCalculator
from digitalmodel.structural.fatigue.fatigue_reliability import (
    failure_probability, monte_carlo_fatigue, sensitivity_analysis,
)
from digitalmodel.structural.fatigue.sn_curves import (
    StandardSNCurves, ThicknessCorrection, get_bs_curve,
)


def test_class_c_design_source():
    record = get_library_curve("BS7608:C:air")
    assert record.standard_edition == "2014+A1:2015"
    assert "clause 16.2, Table 18" in record.note


def test_structural_class_c_carries_catalogue_citation():
    citation, = get_bs_curve("C").citations
    assert isinstance(citation, Citation)
    assert (citation.code_id, citation.publisher, citation.revision) == (
        "BS-7608", "BSI", "2014+A1:2015",
    )
    assert "Clause 16.2, Table 18" in citation.section
    assert "clause 16.2, Table 18, Class C" in citation.note
    assert "clause 16.4" in citation.section


def test_structural_class_c_rejects_wrong_citation_edition(tmp_path, monkeypatch):
    from digitalmodel.structural.fatigue import sn_curves

    page = tmp_path / "wikis" / "bs-7608.md"
    page.parent.mkdir()
    page.write_text("---\ncode_id: BS-7608\npublisher: BSI\nrevision: 2014\n---\n")
    monkeypatch.setattr(sn_curves, "BS7608_BASIS_ROOT", tmp_path)
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        get_bs_curve("C")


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


@pytest.mark.parametrize("missing", [np.nan, "NaN", pd.NaT], ids=["numeric", "text", "NaT"])
def test_counted_cycle_with_missing_range_rejected(missing):
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    cycles = pd.DataFrame({"range": [missing], "count": [1.0]})
    with pytest.raises(ValueError, match="stress range"):
        FatigueDamageCalculator().calculate_damage(cycles, curve.get_curve_parameters())


@pytest.mark.parametrize("ranges", [
    pd.Series([pd.Timestamp("1970-01-01")]),
    pd.Series([pd.Timedelta(40, unit="ns")]),
    pd.Series([pd.Timestamp("1970-01-01", tz="UTC")]),
    pd.Series([pd.Timestamp("1970-01-01")], dtype=object),
    pd.Series([pd.Timedelta(40, unit="ns")], dtype=object),
    pd.Series([40.0, pd.Timestamp("1970-01-01")], dtype=object),
    pd.Series([40.0, pd.Timedelta(40, unit="ns")], dtype=object),
], ids=["datetime", "timedelta", "timezone", "object-datetime",
        "object-timedelta", "mixed-datetime", "mixed-timedelta"])
@pytest.mark.parametrize("method", ["miners", "modified_miners", "nonlinear"])
def test_temporal_stress_ranges_rejected(ranges, method):
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    cycles = pd.DataFrame({"range": ranges, "count": 1.0})
    calculator = FatigueDamageCalculator(method)
    with pytest.raises(ValueError, match="stress range"):
        calculator.calculate_damage(cycles, params)
    assert calculator.damage_history == []


@pytest.mark.parametrize("curve_type", ["power_law", "basquin", None])
@pytest.mark.parametrize("empty", [False, True])
def test_class_c_damage_rejects_conflicting_curve_type(curve_type, empty):
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    params["type"] = curve_type
    cycles = pd.DataFrame({"range": [] if empty else [40.0], "count": 1.0})
    with pytest.raises(ValueError, match="BS7608:C:air.*bilinear"):
        FatigueDamageCalculator().calculate_damage(cycles, params)


def test_thickness_correction_preserves_class_c_citation():
    base = get_bs_curve("C")
    corrected = ThicknessCorrection.apply_thickness_effect(base, 30.0)
    assert corrected is not base
    assert corrected.A != base.A
    factor = (30.0 / 25.0) ** 0.25
    assert corrected.get_allowable_cycles(60.0) == pytest.approx(
        base.get_allowable_cycles(60.0 * factor),
    )
    assert corrected.knee_cycles == base.knee_cycles
    assert corrected.citations == base.citations
    assert corrected.citations


@pytest.mark.parametrize("method", [failure_probability, monte_carlo_fatigue, sensitivity_analysis])
def test_single_slope_reliability_rejects_bilinear_curve(method):
    with pytest.raises(ValueError, match="single.slope"):
        method(get_bs_curve("C"), 40.0, 125e6, cov_stress=0.0, cov_sn=0.0)


@pytest.mark.parametrize(("counts", "expected"), [
    (np.nan, np.nan),
    ([2233909.82821, np.nan, 159169047.232], [120.0, np.nan, 40.0]),
], ids=["scalar", "mixed"])
def test_signal_inverse_propagates_missing_counts(counts, expected):
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    np.testing.assert_allclose(curve.get_stress_range(counts), expected, rtol=1e-10)


@pytest.mark.parametrize("consumer", ["curve", "damage"])
@pytest.mark.parametrize("key", ["A", "A1", "A2"])
def test_conflicting_class_c_intercepts_rejected(consumer, key):
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    params[key] /= 2
    with pytest.raises(ValueError, match="BS7608:C:air"):
        if consumer == "curve":
            SNCurve("bilinear", **params)
        else:
            cycles = pd.DataFrame({"range": [120.0], "count": [1.0]})
            FatigueDamageCalculator().calculate_damage(cycles, params)


@pytest.mark.parametrize("entry", [
    "{curve_id: missing}",
    "{curve_id: 'BS7608:D:air'}",
    "{curve_id: null, A: 1, m: 3, fatigue_limit: 63}",
    "{A: invalid, m: 3, fatigue_limit: 63}",
    "{A: 5.0e11, m: 3, fatigue_limit: 63}",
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


@pytest.mark.parametrize("block", ["null", "{curves: null}"])
def test_empty_bs_block_keeps_builtins_available(monkeypatch, tmp_path, block):
    data = tmp_path / "sn_curves.yaml"
    data.write_text(f"standards: {{BS: {block}}}")
    monkeypatch.setattr(StandardSNCurves, "_find_sn_data_file", lambda: data)
    monkeypatch.setattr(StandardSNCurves, "_loaded_from_yaml", False)
    monkeypatch.setattr(StandardSNCurves, "BS_CURVES", StandardSNCurves.BS_CURVES.copy())
    assert StandardSNCurves.get_curve("DNV", "D").name == "DNV-D"
    assert get_bs_curve("C").get_allowable_cycles(40.0) == pytest.approx(159169047.232)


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


@pytest.mark.parametrize("counts", [[1.0, 1.0], ["1.0", "1.0"]])
def test_numeric_string_ranges_do_not_mutate_input(counts):
    params = SNCurve("standard", standard="BS", **{"class": "C"}).get_curve_parameters()
    cycles = pd.DataFrame({"range": ["40", "60"], "count": counts})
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


def test_class_c_missing_stress_is_not_infinite_life():
    curve_id = "BS7608:C:air"
    stress = [0.0, np.nan, 60.0]
    for lives in (
        get_library_curve(curve_id).cycles(stress),
        calculate_endurance(get_curve(curve_id), stress),
        get_bs_curve("C").get_allowable_cycles(stress),
        SNCurve("bilinear", curve_id=curve_id).get_allowable_cycles(stress),
    ):
        np.testing.assert_allclose(lives, [np.inf, np.nan, 25273804.6094], rtol=1e-10)


@pytest.mark.parametrize("override", [
    {"curve_id": "BS7608:C:free_corrosion"}, {"m": 3.0}, {"type": "power_law"},
    {"environment": "free_corrosion"},
])
def test_standard_selector_rejects_conflicts_before_loading(override):
    with pytest.raises(ValueError, match="BS7608:C:air"):
        SNCurve("standard", standard="BS", **{"class": "C"}, **override)


@pytest.mark.parametrize("column, value", [
    ("range", -40.0), ("range", True), ("range", 40+10j),
    ("count", -0.5), ("count", np.nan), ("count", np.inf),
    ("count", pd.Timedelta(1, unit="ns")), ("count", False),
    ("mean", np.nan), ("mean", pd.NA),
])
def test_invalid_damage_inputs_rejected_before_accumulation(column, value):
    params = SNCurve("bilinear", curve_id="BS7608:C:air").get_curve_parameters()
    cycles = pd.DataFrame({"range": [40.0], "count": [1.0], "mean": [0.0]})
    cycles[column] = [value]
    calculator = FatigueDamageCalculator()
    with pytest.raises(ValueError, match=column):
        calculator.calculate_damage(cycles, params, "goodman" if column == "mean" else None)
    assert not calculator.damage_history


@pytest.mark.parametrize("method", ["miners", "modified_miners", "nonlinear"])
def test_unloaded_bin_adds_no_damage(method):
    params = SNCurve("bilinear", curve_id="BS7608:C:air").get_curve_parameters()
    cycles = pd.DataFrame({"range": [0.0], "count": [1.0]})
    result = FatigueDamageCalculator(method).calculate_damage(cycles, params)
    assert result["total_damage"] == 0.0


@pytest.mark.parametrize("strength", [None, "bad", True, 0])
def test_invalid_correction_strength_rejected(strength):
    params = SNCurve("bilinear", curve_id="BS7608:C:air").get_curve_parameters()
    params["ultimate_strength"] = strength
    cycles = pd.DataFrame({"range": [40.0], "count": [0.5], "mean": [0.0]})
    with pytest.raises(ValueError, match="strength"):
        FatigueDamageCalculator().calculate_damage(cycles, params, "goodman")


@pytest.mark.parametrize("method, mean", [
    ("gerber", -1100.0), ("gerber", -1000.0), ("goodman", 1000.0), ("soderberg", 800.0),
])
def test_invalid_mean_correction_denominator_rejected(method, mean):
    params = SNCurve("bilinear", curve_id="BS7608:C:air").get_curve_parameters()
    cycles = pd.DataFrame({"range": [40.0], "count": [0.5], "mean": [mean]})
    with pytest.raises(ValueError, match="mean"):
        FatigueDamageCalculator().calculate_damage(cycles, params, method)


def test_goodman_correction_keeps_distinct_cycles_with_repeated_index():
    params = SNCurve("bilinear", curve_id="BS7608:C:air").get_curve_parameters()
    # Corrected ranges are 44 / 1.1 = 40 and 54 / 0.9 = 60 MPa.
    cycles = pd.DataFrame({"range": [44, 54], "count": [0.5, 1.0],
                           "mean": [-100, 100]}, index=[0, 0])
    result = FatigueDamageCalculator().calculate_damage(cycles, params, "goodman")
    assert result["total_damage"] == pytest.approx(
        0.5 / 159169047.232 + 1 / 25273804.6094, rel=1e-10, abs=0,
    )


@pytest.mark.parametrize("consumer", ["record", "api", "signal", "inverse", "damage"])
def test_missing_class_c_basis_blocks_calculation(tmp_path, monkeypatch, consumer):
    from digitalmodel.fatigue import sn_library

    curve_id = "BS7608:C:air"
    curve = SNCurve("bilinear", curve_id=curve_id)
    monkeypatch.setattr(sn_library, "BS7608_BASIS_ROOT", tmp_path)
    with pytest.raises(CitationResolutionError, match="page_missing"):
        if consumer == "record":
            get_library_curve(curve_id).cycles(40.0)
        elif consumer == "api":
            calculate_endurance(get_curve(curve_id), 40.0)
        elif consumer == "signal":
            curve.get_allowable_cycles(40.0)
        elif consumer == "inverse":
            curve.get_stress_range(5e7)
        else:
            cycles = pd.DataFrame({"range": [40.0], "count": [1.0]})
            FatigueDamageCalculator().calculate_damage(cycles, curve.get_curve_parameters())
