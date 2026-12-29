"""Hand checks for OrcaFlex channels, comparisons and time integration."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.results_analysis import comparative_analysis as ca
from digitalmodel.solvers.orcaflex.results_analysis.component_classifier import (
    ComponentClassifier, ComponentType, classify_quantity,
)
from digitalmodel.solvers.orcaflex.results_analysis.csv_parser import (
    CSVParser, PolarData, extract_time_series_stats,
)
from digitalmodel.solvers.orcaflex.results_analysis.data_validator import quick_validate


def test_benchmark_needs_evidence_of_equivalence():
    service = ca.ComparativeAnalysisService()
    for a, b in [([150], [100]), ([50, 150], [99, 101])]:
        out = service.benchmark_performance(
            pd.DataFrame({"x": a}), pd.DataFrame({"x": b}), ["x"], preference={"x": "lower"}
        )
        row = out["benchmark_results"]["x"]
        assert row["percent_difference"] == (50 if len(a) == 1 else 0)
        assert row["statistical_test"]["status"] == ("undefined" if len(a) == 1 else "ok")
        assert "inconclusive" in row["interpretation"].lower()
        assert out["overall_assessment"]["equivalent_metrics"] == 0
        assert out["overall_assessment"]["inconclusive_metrics"] == 1
    close = pd.DataFrame({"x": [99, 100, 101]})
    out = service.benchmark_performance(close, close, ["x"])
    assert out["overall_assessment"]["equivalent_metrics"] == 1


def test_acceleration_exponent_is_not_floater_number():
    assert ComponentClassifier().classify_column(
        "Floater 1 X acceleration (m/s2)"
    )[0] == ComponentType.FST1


def test_si_force_prefixes():
    # NIST SI prefixes, milli and mega.
    assert classify_quantity("FST1 Fx (mN)").to_base == 1e-3
    assert classify_quantity("FST1 Fx (MN)").to_base == 1e6


def test_both_tension_channels_survive():
    frame = pd.DataFrame({"FST1_Tension_kN": [300], "FST2_Tension_kN": [100]})
    classifier = ComponentClassifier()
    groups = classifier.classify_file({"dataframe": frame, "column_metadata": {}})
    assert {g.name: frame[g.columns[0]].item() for g in groups} == {"fst1": 300, "fst2": 100}
    assert not classifier.validate_classification([])["is_valid"]


def _compare(*samples, confidence=0.95):
    frames = {str(i): pd.DataFrame({"x": a}) for i, a in enumerate(samples)}
    return ca.ComparativeAnalysisService().compare_loading_conditions(
        frames, ["x"], confidence, "parametric"
    )["comparison_results"]["x"]


def test_anova_zero_residual_degrees():
    group = _compare([100], [110], [120])["group_comparison"]
    assert np.isnan(group.test_statistic) and np.isnan(group.p_value)
    assert not group.is_significant


def test_exact_zero_variance():
    assert ca.cohens_d([0.3] * 3, [0.1] * 3) is None
    assert _compare(*([[0.1, 0.1]] * 3))["group_comparison"].effect_size is None


@pytest.mark.parametrize("bad", [95, True, np.nan])
def test_comparison_confidence(bad):
    samples = ([100, 101, 102], [150, 151, 152])
    with pytest.raises((TypeError, ValueError)):
        _compare(*samples, confidence=bad)
    pair = _compare(*samples)["pairwise_comparisons"][0]
    assert pair.is_significant and pair.p_value == pytest.approx(4.2591e-7, rel=1e-4)


@pytest.mark.parametrize("bad", [False, np.inf])
def test_two_valid_environment_pairs(bad):
    env = {str(i): {"Hs": x} for i, x in enumerate([bad, 1, 2])}
    responses = {k: pd.DataFrame({"T": [10 * (int(k) + 1)]}) for k in env}
    result = ca.ComparativeAnalysisService().compare_environmental_conditions(env, responses, ["T"])
    row = result["sensitivity_analysis"]["T"]
    assert row["most_influential"] is None
    assert "2 given" in row["not_evaluated"]["Hs"]


def test_mixed_text_does_not_hide_overload():
    out = quick_validate(pd.DataFrame({"Tension (MN)": ["1", "120", "bad"]}))
    assert not out.is_valid()
    assert any(i.value_range == (1e6, 120e6) for i in out.issues)


def test_polar_units():
    frame = pd.DataFrame({"Tension 0 deg (kN)": [900], **{
        f"Tension {h} deg (MN)": [2] for h in range(15, 360, 15)
    }})
    curve = CSVParser().extract_polar_data(frame)["Tension"]
    assert curve.units == "kN" and max(curve.values) == 2000


def test_square_after_promotion():
    frame = pd.DataFrame({"time": [0, 1, 2], "T": np.full(3, 70000, dtype=np.int32)})
    row = extract_time_series_stats(frame)["T"]
    assert row["rms"] == row["time_rms"] == 70000


def test_paired_time_rms():
    frame = pd.DataFrame({"time": [0, 1, np.nan, 2], "T": [10, np.nan, 0, 0]})
    assert extract_time_series_stats(frame)["T"]["time_rms"] == pytest.approx(np.sqrt(50))


def test_text_level():
    frame = pd.DataFrame({"time": [0, 1], "Tension (MN)": [1, 120]})
    assert not quick_validate(frame, "strict").is_valid()
    with pytest.raises(ValueError):
        quick_validate(frame, "unknown")


def test_invalid_time():
    frame = pd.DataFrame({"time": ["0", "bad", "1"], "Tension (N)": [0, 2, 5]})
    assert not quick_validate(frame).is_valid()
    assert "error" in extract_time_series_stats(frame)


def test_polar_qualifiers():
    frame = pd.DataFrame({f"Tension {h} deg {kind} (kN)": [v]
                          for h in range(0, 360, 15) for kind, v in [("Max", 100), ("Min", 1)]})
    curves = CSVParser().extract_polar_data(frame)
    assert {k: (len(c.values), c.values.mean()) for k, c in curves.items()} == {
        "Tension Max": (24, 100), "Tension Min": (24, 1),
    }


def test_missing_polar_values():
    curve = PolarData(np.arange(0, 360, 15), np.array([100]))
    out = CSVParser().validate_polar_data(curve)
    assert not out["is_valid"] and out["completeness"] == pytest.approx(1 / 24)


# --- second-reader round 2 -------------------------------------------------


def test_time_rms_integrates_in_time_order():
    # Point 3: sorted pairs t=[0,1,2,3], y=[0,10,0,0]; trapezoids 50+50+0 over
    # 3 s give sqrt(100/3) = 5.77350.
    df = pd.DataFrame({"time": [0, 2, 1, 3, 4], "T": [0, 0, 10, 0, None]})
    assert extract_time_series_stats(df)["T"]["time_rms"] == pytest.approx(np.sqrt(100 / 3))


def test_time_rms_omitted_for_repeated_timestamp():
    df = pd.DataFrame({"time": [0, 1, 1, 2], "T": [1.0, 2.0, 3.0, 4.0]})
    assert "time_rms" not in extract_time_series_stats(df)["T"]


@pytest.mark.parametrize("template", ["Tension {h} deg ({u}) Max", "Tension {u} {h} deg Max"])
def test_polar_unit_before_qualifier(template):
    # Point 4: 23 headings at 900 kN and 345 deg at 2 MN = 2,000 kN.
    cols = {template.format(h=h, u="kN"): [900.0] for h in range(0, 345, 15)}
    cols[template.format(h=345, u="MN")] = [2.0]
    out = CSVParser().extract_polar_data(pd.DataFrame(cols))
    assert list(out) == ["Tension Max"]
    assert len(out["Tension Max"].values) == 24
    assert max(out["Tension Max"].values) == pytest.approx(2000.0)


# --- second-reader round 3 -------------------------------------------------


@pytest.mark.parametrize("time", [
    pd.to_timedelta([0, None, 2], unit="s"),
    pd.to_datetime([0, None, 2], unit="s"),
])
def test_missing_timestamp_is_not_integrated(time):
    # Point 2: pairs (0 s, 10) and (2 s, 10) remain; RMS = sqrt(200/2) = 10.
    df = pd.DataFrame({"time": time, "F": [10.0, 0.0, 10.0]})
    assert extract_time_series_stats(df)["F"]["time_rms"] == pytest.approx(10.0)


def test_all_missing_timestamps_refused():
    df = pd.DataFrame({"time": pd.to_timedelta([None, None, None]), "F": [1.0, 2.0, 3.0]})
    assert "error" in extract_time_series_stats(df)


def test_polar_bare_newton_before_qualifier():
    # Point 4: 23 headings at 900 kN; 345 deg at 2,000,000 N = 2,000 kN.
    cols = {f"Tension {h} deg kN Max": [900.0] for h in range(0, 345, 15)}
    cols["Tension 345 deg N Max"] = [2_000_000.0]
    out = CSVParser().extract_polar_data(pd.DataFrame(cols))
    assert list(out) == ["Tension Max"]
    assert len(out["Tension Max"].values) == 24
    assert max(out["Tension Max"].values) == pytest.approx(2000.0)


# --- second-reader round 4 -------------------------------------------------


@pytest.mark.parametrize("template", [
    "Tension {h} deg {u} Maximum",       # point 1
    "Tension {h} deg {u} Std Dev",
    "Tension {h} deg {u} Max.",
    "Tension ({h} deg) ({u}) Max",       # point 2: brackets around the heading
    "Tension [{h} deg] [{u}] Max",
])
def test_polar_unit_next_to_heading_9060_r4(template):
    # 23 headings at 900 kN; 345 deg at 2,000,000 N = 2,000 kN.
    cols = {template.format(h=h, u="kN"): [900.0] for h in range(0, 345, 15)}
    cols[template.format(h=345, u="N")] = [2_000_000.0]
    out = CSVParser().extract_polar_data(pd.DataFrame(cols))
    assert len(out) == 1
    (curve,) = out.values()
    assert curve.units == "kN"
    assert len(curve.values) == 24
    assert max(curve.values) == pytest.approx(2000.0)


def test_polar_unread_unit_is_refused_not_split_9060_r4():
    # "Tension N 345 deg Max": N stands next to the heading, so it is read.
    cols = {f"Tension kN {h} deg Max": [900.0] for h in range(0, 345, 15)}
    cols["Tension N 345 deg Max"] = [2_000_000.0]
    assert max(CSVParser().extract_polar_data(pd.DataFrame(cols))["Tension Max"].values) == 2000
    # An ambiguous unit word not read as a unit ("N" before "Peak") joins
    # the group and is refused as incompatible, not split off.
    cols = {f"Tension {h} deg Max kN Peak": [900.0] for h in range(0, 345, 15)}
    cols["Tension 345 deg Max N Peak"] = [2_000_000.0]
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


@pytest.mark.parametrize("cell", [True, np.bool_(True), np.inf, "bad", 1 + 2j])
def test_polar_refuses_invalid_value(cell):
    cols = {f"F {h} deg (kN)": [1.0] for h in range(0, 360, 15)}
    cols["F 15 deg (kN)"] = pd.Series([cell], dtype=object)
    with pytest.raises(ValueError):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


def test_polar_missing_column_and_int32():
    cols = {f"F {h} deg (kN)": np.array([5], dtype=np.int32) for h in range(0, 360, 15)}
    cols["F 15 deg (kN)"] = [np.nan]   # a fully missing heading is left out
    curve = CSVParser().extract_polar_data(pd.DataFrame(cols))["F"]
    assert len(curve.values) == 23 and 15 not in curve.headings
    assert set(curve.values) == {5.0}


# --- second-reader round 5 -------------------------------------------------


@pytest.mark.parametrize("first, second", [
    ("Line N Tension", "Line S Tension"),
    ("Tension (Line 1)", "Tension (Line 2)"),
    ("Tension [Line 1]", "Tension [Line 2]"),
    ("Line (N) Tension", "Line (S) Tension"),
])
def test_polar_channel_identifiers_survive(first, second):
    parser = CSVParser()
    frame = pd.DataFrame({
        f"{name} {h} deg (kN)": [np.int32(v)]
        for name, v in [(first, 100), (second, 900)] for h in range(0, 360, 15)
    })
    curves = parser.extract_polar_data(frame)
    assert set(curves) == {first, second}
    for name, value in [(first, 100), (second, 900)]:
        curve = curves[name]
        assert curve.units == "kN"
        np.testing.assert_array_equal(curve.headings, np.arange(0, 360, 15))
        np.testing.assert_array_equal(curve.values, np.full(24, value))
        assert parser.validate_polar_data(curve)["is_valid"]


@pytest.mark.parametrize("heading", ["-15 deg", "(-15.0°)", "[−15 deg]"])
def test_negative_polar_peak_does_not_fill_positive_heading(heading):
    parser = CSVParser()
    cols = {f"Tension {h} deg (kN)": [900] for h in range(0, 360, 15) if h != 15}
    cols[f"Tension {heading} (kN)"] = [2000]
    curve = parser.extract_polar_data(pd.DataFrame(cols))["Tension"]
    assert curve.values.max() == 2000
    assert curve.headings[curve.values.argmax()] == 345
    result = parser.validate_polar_data(curve)
    assert not result["is_valid"]
    assert result["completeness"] == pytest.approx(23 / 24)


@pytest.mark.parametrize("template", ["Tension {h} deg {u} Max", "Tension {u} {h} deg Max"])
@pytest.mark.parametrize("unit", ["kgf", "unknown"])
def test_unread_polar_unit_cannot_hide_peak(template, unit):
    cols = {template.format(h=h, u="kN"): [900] for h in range(0, 345, 15)}
    cols[template.format(h=345, u=unit)] = [200_000]
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


@pytest.mark.parametrize("bad", ["bad", "2026-12-27", "12:34", ""])
def test_nullable_timestamp_conversion_failure(bad):
    frame = pd.DataFrame({"time": pd.Series(["0", bad, "2"], dtype="string"),
                          "Tension (N)": [0, 100, 0]})
    assert extract_time_series_stats(frame) == {"error": "Invalid timestamps"}
    assert not quick_validate(frame).is_valid()


@pytest.mark.parametrize("bad", [True, np.bool_(False), np.ma.masked, 1 + 2j,
                                 np.timedelta64(1, "s"), np.datetime64("2026-12-27")])
def test_invalid_timestamp_cell_is_not_a_number(bad):
    frame = pd.DataFrame({"time": pd.Series([0, bad, 2], dtype=object),
                          "Tension (N)": [0, 100, 0]})
    assert extract_time_series_stats(frame) == {"error": "Invalid timestamps"}
    assert not quick_validate(frame).is_valid()


@pytest.mark.parametrize("label, expected", [
    ("Line (N) Tension {h} deg kN Max", "Line (N) Tension Max"),
    ("Tension (Line 1) {h} deg ( kN )", "Tension (Line 1)"),
    ("Tension_kN {h} deg", "Tension"),
])
def test_polar_removes_only_the_actual_unit(label, expected):
    cols = {label.format(h=h): [100] for h in range(0, 360, 15)}
    curves = CSVParser().extract_polar_data(pd.DataFrame(cols))
    assert list(curves) == [expected]
    assert curves[expected].units == "kN"


def test_numeric_strings_and_int32_timestamps_can_share_a_column():
    times = pd.Series([np.int32(0), "1", pd.NA, 2], dtype=object)
    frame = pd.DataFrame({"time": times, "T": [0, 100, 0, 0]})
    assert quick_validate(frame).is_valid()
    assert extract_time_series_stats(frame)["T"]["time_rms"] == pytest.approx(np.sqrt(5000))


def test_polar_channel_letter_after_heading_precedes_bracketed_unit():
    cols = {f"Tension {h} deg {line} (kN)": [100]
            for line in ("N", "S") for h in range(0, 360, 15)}
    curves = CSVParser().extract_polar_data(pd.DataFrame(cols))
    assert set(curves) == {"Tension N", "Tension S"}
    assert all(curve.units == "kN" for curve in curves.values())


def test_polar_extraction_needs_distinct_headings():
    cols = {f"Tension {h} deg (kN)": [100] for h in range(0, 165, 15)}
    cols["Tension -210 deg (kN)"] = [900]  # Also 150 degrees
    assert CSVParser().extract_polar_data(pd.DataFrame(cols)) == {}


@pytest.mark.parametrize("values", [[1j, 2j], [np.inf, 1], pd.to_timedelta([1, 2], unit="s")])
def test_numeric_response_must_be_real_and_finite(values):
    frame = pd.DataFrame({"time": [0, 1], "Tension (N)": values})
    assert "error" in extract_time_series_stats(frame)


def test_explicit_force_unit_precedes_channel_letter(tmp_path):
    path = tmp_path / "dm_summary.csv"
    pd.DataFrame({f"Tension (kN) {h} deg N": [900] for h in range(0, 360, 15)}).to_csv(
        path, index=False
    )
    parser = CSVParser()
    (curve,) = parser.parse_file(path)["polar_data"].values()
    assert curve.units == "kN"
    np.testing.assert_array_equal(curve.values, np.full(24, 900))
    assert parser.validate_polar_data(curve)["is_valid"]


def test_polar_identifiers_keep_internal_underscores():
    loads = {"Line_1 Tension": 100, "Line 1 Tension": 900}
    frame = pd.DataFrame({f"{name} {h} deg (kN)": [np.int32(load)]
                          for name, load in loads.items() for h in range(0, 360, 15)})
    curves = CSVParser().extract_polar_data(frame)
    assert curves.keys() == loads.keys()
    for name, load in loads.items():
        np.testing.assert_array_equal(curves[name].values, np.full(24, load))


@pytest.mark.parametrize("name, peak", [
    ("Tension", "Max (kgf)"),
    ("Tension", "Max kgf"),
    ("Line (N) Tension", "(kgf) Max"),
])
def test_polar_rejects_displaced_unknown_unit(name, peak):
    cols = {f"{name} {h} deg (kN) Max": [900] for h in range(0, 345, 15)}
    cols[f"{name} 345 deg {peak}"] = [200_000]
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


@pytest.mark.parametrize("peak", ["345 degrees (kN) Max", "345 deg_kN_Max", "345 deg. (kN) Max"])
def test_alternate_heading_keeps_peak(peak):
    cols = {f"Tension {h} deg (kN) Max": [900] for h in range(0, 345, 15)}
    cols[f"Tension {peak}"] = [2000]
    curve = CSVParser().extract_polar_data(pd.DataFrame(cols))["Tension Max"]
    np.testing.assert_array_equal(curve.headings, np.arange(0, 360, 15))
    assert curve.units == "kN"
    assert max(curve.values) == 2000


def test_polar_refuses_conflicting_labels():
    cols = {f"Line A Tension {h} deg (kN)": [100] for h in range(0, 360, 15)}
    cols["Line a Tension 345 deg (kN)"] = [900]
    with pytest.raises(ValueError, match="Conflicting polar"):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


@pytest.mark.parametrize("unit", ["(m)", "(N) (kN)"])
def test_polar_refuses_incompatible_or_ambiguous_force_unit(unit):
    cols = {f"Tension {h} deg {unit}": [100] for h in range(0, 360, 15)}
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


@pytest.mark.parametrize("bad", [np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-12-27")])
def test_polar_checks_present_cells_before_taking_last(bad):
    cols = {"Tension 0 deg (kN)": pd.Series([bad, np.int32(900)], dtype=object)}
    with pytest.raises(ValueError):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


def test_underscore_heading_rejects_unsupported_unit():
    cols = {f"Tension {h} deg_kN_Max": [900] for h in range(0, 345, 15)}
    cols["Tension 345 deg_kgf_Max"] = [200_000]
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().extract_polar_data(pd.DataFrame(cols))


def test_structure_recognizes_full_degree_spelling(tmp_path):
    path = tmp_path / "export.csv"
    cols = {f"Tension {h} degrees (kN)": [900] for h in range(0, 360, 15)}
    pd.DataFrame(cols).to_csv(path, index=False)
    curve = CSVParser().parse_file(path)["polar_data"]["Tension"]
    np.testing.assert_array_equal(curve.headings, np.arange(0, 360, 15))


@pytest.mark.parametrize("unit", ["(kgf)", "[kgf]"])
@pytest.mark.parametrize("mixed", [False, True])
def test_unsupported_bracketed_unit_cannot_turn_channel_into_newtons(tmp_path, unit, mixed):
    # N names the channel. The last observation is 200,000 kgf in both files.
    path = tmp_path / "dm_summary.csv"
    cols = {}
    for heading in range(0, 360, 15):
        known = mixed and heading != 345
        label = f"Tension {heading} deg N {'(kN)' if known else unit}"
        cols[label] = [np.int32(900 if known else 200_000)]
    pd.DataFrame(cols).to_csv(path, index=False)
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().parse_file(path)


@pytest.mark.parametrize("label", ["(kgf) [N]", "[N] (kgf)", "kgf [N]", "N kgf", "kgf N", "N_unknown"])
@pytest.mark.parametrize("mixed", [False, True])
def test_ambiguous_force_label_refused_before_grouping(tmp_path, label, mixed):
    # NIST SP 811 B.8 gives 200,000 kgf = 1,961,330 N. A channel
    # letter must neither change the unit nor split off this peak.
    path = tmp_path / "dm_summary.csv"
    if mixed:
        columns = {f"Tension {h} deg N (kN)": [900] for h in range(0, 345, 15)}
        columns[f"Tension 345 deg {label}"] = [np.int32(200_000)]
    else:
        columns = {f"Tension {h} deg {label}": [np.int32(200_000)] for h in range(0, 360, 15)}
    pd.DataFrame(columns).to_csv(path, index=False)
    with pytest.raises(ValueError, match="Incompatible polar units"):
        CSVParser().parse_file(path)
