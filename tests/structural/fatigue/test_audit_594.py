"""Audit 594, synthetic N = 10^12 / S^3, so N(100 MPa) = 10^6 cycles."""

import json

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.damage_accumulation import (
    CriticalPlaneAnalysis, LinearDamageAccumulation, NonlinearDamageAccumulation,
    compare_damage_methods,
)
from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport
from digitalmodel.structural.fatigue.fatigue_reliability import sensitivity_analysis
from digitalmodel.structural.fatigue.sn_curves import (
    BilinearSNCurve, PowerLawSNCurve, StandardSNCurves, ThicknessCorrection,
)


@pytest.fixture
def curve():
    return PowerLawSNCurve("synthetic", 1e12, 3)


@pytest.mark.parametrize("method, expected", [
    ("marco_starkey", .95 ** .9),  # alpha = .4 + .5 * 100/100
    ("corten_dolan", .95),  # one stress level, no interaction
])
def test_one_level_split_across_two_rows(curve, method, expected):
    model = NonlinearDamageAccumulation(method)
    rows = np.array([[100, 0, 475000], [100, 0, 475000]])
    result = model.calculate_damage(rows, curve)
    assert result["total_damage"] == pytest.approx(expected)
    assert result["cycles_processed"] == 950000


@pytest.mark.parametrize("method, expected", [
    ("marco_starkey", .95 ** .9),  # 0.9548853816
    ("corten_dolan", .95),
])
@pytest.mark.parametrize("dtype", [np.int64, np.int32, np.float64])
def test_level_split_in_a_histogram_indexed_by_range(curve, method, expected, dtype):
    # An index named like the range column made groupby('range') ambiguous.
    rows = pd.DataFrame({
        "range": np.array([100, 100], dtype=dtype),
        "count": np.array([475000, 475000], dtype=dtype),
    }).set_index("range", drop=False)
    result = NonlinearDamageAccumulation(method).calculate_damage(rows, curve)
    assert result["total_damage"] == pytest.approx(expected, rel=1e-9)
    assert result["cycles_processed"] == 950000
    if method == "marco_starkey":  # the only nonlinear model the comparison offers
        table = compare_damage_methods(rows, curve, [method])
        assert table["total_damage"].tolist() == pytest.approx([expected], rel=1e-9)


@pytest.mark.parametrize("alpha", [-1, 0])
def test_exponent_must_give_increasing_damage(curve, alpha):
    # At n/N = 2, 2^-1 = .5 and 2^0 = 1 both violate D(2N) > D(N).
    model = NonlinearDamageAccumulation(model_parameters={
        "alpha_base": alpha, "stress_dependency": 0,
    })
    with pytest.raises(ValueError, match="alpha"):
        model.calculate_damage(np.array([[100, 0, 2000000]]), curve)


@pytest.mark.parametrize("value", [True, "inf", None])
def test_invalid_curve_response_is_not_a_cycle_count(curve, value):
    curve.get_allowable_cycles = lambda stress: value
    with pytest.raises((ValueError, TypeError), match="allowable cycles"):
        LinearDamageAccumulation().calculate_damage(np.array([100]), curve)


@pytest.mark.parametrize("method", [True, False, "", np.nan, "goodman"])
def test_requested_mean_correction_cannot_be_skipped(curve, method):
    # Goodman at 400 MPa ultimate strength gives 100/(1-200/400) = 200 MPa.
    rows = np.array([[100, 200, 150000]])
    model = LinearDamageAccumulation(mean_stress_correction=method)
    if method == "goodman":
        assert model.calculate_damage(rows, curve)["total_damage"] == pytest.approx(1.2)
        curve.material = None
    with pytest.raises(ValueError, match="correction|material"):
        model.calculate_damage(rows, curve)


def test_swt_integer_history_does_not_overflow():
    history = np.zeros((2, 6), dtype=np.int16)
    history[:, 0] = [-200, 200]
    # Existing scalar SWT convention, sqrt(200 * 400 / 2) = 200 MPa.
    result = CriticalPlaneAnalysis("swt").calculate_equivalent_stress(history, {})
    assert result == pytest.approx(200)


@pytest.mark.parametrize("history", [
    None, np.empty((0, 6)), np.ones((2, 6), dtype=bool),
    np.full((2, 6), np.nan), np.array([[-200], [200]]),
])
def test_incomplete_or_invalid_tensor_is_refused(history):
    with pytest.raises(ValueError, match="stress_tensor_history"):
        CriticalPlaneAnalysis("brown_miller").calculate_equivalent_stress(history, {})


def test_report_cannot_discount_damage_below_unity():
    # The worked-example producer requires DFF >= 1, so 1.2 DFF >= 1.2.
    with pytest.raises(ValueError, match="dff"):
        DesignCodeReport("DNV", {"damage": 1.2, "dff": .5})


def test_unoccupied_bins_give_no_verdict(curve):
    payload = {"sn_curve": curve, "histogram": [{"range": 100, "count": 0}]}
    assert "NOT EVALUATED" in DesignCodeReport("DNV", payload).generate()
    # An occupied endurance bin does establish D = 1 / infinity = 0.
    curve.fatigue_limit = 100
    payload["histogram"][0]["count"] = 1
    assert "<strong>PASS</strong>" in DesignCodeReport("DNV", payload).generate()


@pytest.mark.parametrize("rows", [None, [{"stress_range": None}, {"stress_range": 100}]])
def test_missing_breakdown_data_are_displayed_as_unavailable(rows):
    report = DesignCodeReport("DNV", {"damage": .5, "damage_contributions": rows})
    html = report.generate()
    assert ("unavailable" if rows is None else "not evaluated") in html


@pytest.mark.parametrize("extra", [
    {"damage_contributions": None, "mean_stress_correction": "goodman"},
    {"mean_stress_correction": "goodman"},
    {"mean_stress_correction": "gerber"},
    {"mean_stress_correction": "soderberg"},
    {"damage_contributions": None},
    {"damage_contributions": []},
])
def test_report_does_not_infer_damage_from_unavailable_or_corrected_bins(curve, extra):
    # Goodman gives 100 / (1 - 200 / 400) = 200 MPa and 150000 / 125000 = 1.2.
    rows = [{"range": 100, "mean": 200, "count": np.int32(150000)}]
    report = DesignCodeReport("DNV", {"sn_curve": curve, "histogram": rows, **extra})
    html = report.generate()
    assert "<strong>NOT EVALUATED</strong>" in html
    assert "Damage contributions unavailable" in html
    assert np.isnan(report.payload["life_years"])
    chart = json.loads(report._sn_chart_json())
    if "mean_stress_correction" in extra:
        assert [trace["mode"] for trace in chart["data"]] == ["lines"]
    else:
        points = chart["data"][1]
        assert points["x"] == pytest.approx([1e6])
        assert points["y"] == [100]


def test_null_breakdown_preserves_explicit_total_without_inventing_bins(curve):
    report = DesignCodeReport("DNV", {
        "sn_curve": curve, "histogram": [{"range": 100, "mean": 200, "count": 150000}],
        "mean_stress_correction": "goodman", "damage_contributions": None,
        "total_damage": 1.2,
    })
    html = report.generate()
    assert "Damage contributions unavailable" in html
    assert "<strong>FAIL</strong>" in html
    assert report.payload["life_years"] == pytest.approx(20 / 1.2)
    # The raw point would claim 10^6 cycles instead of 10^12 / 200^3 = 125000.
    chart = json.loads(report._sn_chart_json())
    assert [trace["mode"] for trace in chart["data"]] == ["lines"]
    assert "Goodman" in chart["layout"]["title"]


def test_report_refuses_to_substitute_default_curve_for_bilinear_curve():
    # Above the 50 MPa knee, N(100) = 1.25e11 / 100**3 = 125000.
    curve = BilinearSNCurve("synthetic", 1.25e11, 3, 3.125e14, 5, 1e6)
    with pytest.raises(ValueError, match="sn_curve"):
        DesignCodeReport("DNV", {
            "sn_curve": curve, "histogram": [{"range": 100, "count": 150000}],
            "damage_contributions": None,
        })


def test_report_does_not_compute_bins_from_an_intercept_alone():
    report = DesignCodeReport("DNV", {
        "A": 1e12, "histogram": [{"range": 100, "count": 150000}],
    })
    assert "Damage contributions unavailable" in report.generate()


@pytest.mark.parametrize("method", [
    True, np.bool_(False), np.nan, np.ma.masked, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, "unknown",
])
def test_report_refuses_invalid_correction_selectors(curve, method):
    with pytest.raises(ValueError, match="mean_stress_correction"):
        DesignCodeReport("DNV", {
            "sn_curve": curve, "histogram": [{"range": 100, "count": 150000}],
            "mean_stress_correction": method,
        })


@pytest.mark.parametrize("rows", [False, [None], ["100"]])
def test_invalid_breakdown_rows_are_refused(rows):
    with pytest.raises(ValueError, match="damage_contributions"):
        DesignCodeReport("DNV", {"damage": .5, "damage_contributions": rows}).generate()


@pytest.mark.parametrize("key, value", [
    ("stress_range", -2), ("stress_range", "100"), ("damage_increment", True),
    ("cycles_allowable", 0), ("cycles_applied", -1), ("damage_increment", -1),
])
def test_bad_breakdown_numbers_are_refused(key, value):
    with pytest.raises((TypeError, ValueError), match=key):
        DesignCodeReport("DNV", {"damage": .5, "damage_contributions": [{key: value}]}).generate()


def test_jansen_uses_squared_differences(curve):
    # Equal CoVs cancel the common log standard deviation. For the 64 draws,
    # g = z_A - 3 z_S up to shift and scale. Var(g) = 11.230605140594626.
    # Sum of squared paired differences is 9 sum(delta z_S^2) for the A index.
    indices = sensitivity_analysis(curve, 100, 1e6, .1, .1, n_samples=32, seed=8)
    denominator = 2 * 32 * 11.230605140594626
    assert indices["first_order"] == pytest.approx({
        "sn": 1 - 611.0905737476936 / denominator,
        "stress": 1 - 61.38564638765469 / denominator,
    })


@pytest.mark.parametrize("method, expected", [
    # N(300) = 10^12 / 300^3 = 37,037.037; n/N = 40,000 / 37,037.037 = 1.08.
    ("marco_starkey", 1.08 ** .9),  # alpha = .4 + .5 * 300/300; 1.071720110
    ("corten_dolan", 1.08),  # one damaging level, no interaction
])
@pytest.mark.parametrize("dtype", [
    pd.SparseDtype("int16", 0), "int16", np.int32, "float16",
])
def test_grouped_counts_keep_full_width(curve, method, expected, dtype):
    # Summing two int16 counts of 20,000 wrapped to -25,536 and the level
    # dropped out, giving zero damage and a PASS. float16 failed to group.
    rows = pd.DataFrame({
        "range": pd.Series([300, 300, 100], dtype=dtype),
        "count": pd.Series([20000, 20000, 0], dtype=dtype),
    })
    result = NonlinearDamageAccumulation(method).calculate_damage(rows, curve)
    assert result["cycles_processed"] == 40000
    assert result["total_damage"] == pytest.approx(expected, rel=1e-9)
    report = DesignCodeReport("DNV", dict(result, sn_curve=curve)).generate()
    assert "<strong>FAIL</strong>" in report
    assert "<strong>PASS</strong>" not in report


@pytest.mark.parametrize("parameters", [{}, {"A": 1e12}, {"m": np.int32(3)}])
def test_missing_curve_has_no_parameters_or_chart(parameters):
    report = DesignCodeReport("DNV", {
        "curve_class": "F3", "environment": "Seawater + CP",
        "histogram": [{"range": 100, "count": np.int32(150000)}],
        "damage_contributions": None, **parameters,
    })
    html = report.generate()
    assert "<strong>NOT EVALUATED</strong>" in html
    assert "log(A)" not in html
    assert "sn-chart" not in html
    assert "Plotly.newPlot" not in html
    assert report.payload["sn_curve"] is None
    assert json.loads(report._sn_chart_json()) is None


@pytest.mark.parametrize("column", ["range", "count"])
def test_missing_histogram_column_does_not_establish_a_curve(column):
    report = DesignCodeReport("DNV", {
        "histogram": pd.DataFrame({column: [np.int32(100)]}), "total_damage": 1.2,
    })
    html = report.generate()
    assert "<strong>FAIL</strong>" in html
    assert "log(A)" not in html
    assert "Plotly.newPlot" not in html


def test_infinite_life_bins_have_no_operating_point():
    report = DesignCodeReport("DNV", {
        "sn_curve": PowerLawSNCurve("synthetic", 1e12, 3, fatigue_limit=100),
        "histogram": [{"range": s, "count": 1} for s in (99, 100)],
        "damage_contributions": None,
    })
    chart = json.loads(report._sn_chart_json())
    assert [trace["mode"] for trace in chart["data"]] == ["lines"]
    assert "Operating Point Cloud" not in chart["layout"]["title"]


def test_finite_life_markers_keep_their_ranges_and_counts():
    # Effective ranges are 100, 101, 99 and 200 MPa. Of these only 101
    # and 200 have finite N. Sizes are 8 + 16 * count / max(plotted counts).
    report = DesignCodeReport("DNV", {
        "A": 1e12, "m": np.int32(3), "fatigue_limit": 100, "scf": np.int32(2),
        "histogram": pd.DataFrame({
            "range": [50, 50.5, 49.5, 100],
            "count": np.array([100, 1, 50, 4], dtype=np.int32),
        }),
        "damage_contributions": None,
    })
    chart = json.loads(report._sn_chart_json())
    points = chart["data"][1]
    assert points["x"] == pytest.approx([1e12 / 101**3, 125000])
    assert points["y"] == [101, 200]
    assert points["marker"]["size"] == [12, 24]
    assert "log(A)" in report.generate()


@pytest.mark.parametrize("with_total", [True, False])
@pytest.mark.parametrize("environment, label, log_a", [
    ("air", "Air", 11.546),
    ("seawater_cp", "Seawater + CP", 11.146),
    ("free_corrosion", "Free corrosion", 11.068),
])
def test_null_breakdown_keeps_dnv_curve_identity(environment, label, log_a, with_total):
    # F3 intercepts from the repository's c203_sn_tables. At 100 MPa both
    # two-slope curves are above the knee stress, so all three use m = 3.
    curve = StandardSNCurves.get_dnv_c203_curve("F3", environment)
    rows = pd.DataFrame({"range": [100], "count": [150000]}, dtype=np.int32)
    payload = {"sn_curve": curve, "histogram": rows, "damage_contributions": None}
    allowable = 10**log_a / 100**3
    verdict = "NOT EVALUATED"
    if with_total:
        damage = LinearDamageAccumulation().calculate_damage(rows, curve)["total_damage"]
        assert damage == pytest.approx(150000 / allowable)
        payload["total_damage"] = damage
        verdict = "PASS" if 150000 <= allowable else "FAIL"
    report = DesignCodeReport("DNV", payload)
    html = report.generate()
    assert f"<strong>{verdict}</strong>" in html
    assert f"<td>F3</td><td>3.00</td><td>{log_a:.3f}</td>" in html
    assert f"<td>{label}</td>" in html
    line, points = json.loads(report._sn_chart_json())["data"]
    assert line["name"] == f"Class F3, environment {label}"
    assert points["x"] == pytest.approx([allowable])


def test_dnv_curve_identity_survives_renaming_and_conflicting_labels():
    curve = StandardSNCurves.get_curve("DNV", "F3")
    curve.name = "Joint A"
    report = DesignCodeReport("DNV", {
        "sn_curve": curve, "curve_class": "D", "environment": "Seawater + CP",
        "damage_contributions": None,
    })
    table = report._sn_curve_table_html()
    assert "<td>F3</td>" in table
    assert "<td>Air</td>" in table


@pytest.mark.parametrize("parameters", [
    {"sn_curve": PowerLawSNCurve("DNV-F3", 1e12, 3)},
    {"A": 1e12, "m": np.int32(3)},
])
def test_dnv_labels_are_not_inferred_from_a_name_or_coefficients(parameters):
    report = DesignCodeReport("DNV", {**parameters, "damage_contributions": None})
    assert report._sn_curve_table_html().count("<td>not established</td>") == 2
    assert "DNV-RP-C203-D" not in report._sn_chart_json()


def test_thickness_adjustment_keeps_dnv_environment():
    curve = StandardSNCurves.get_dnv_c203_curve("F3", "seawater_cp")
    adjusted = ThicknessCorrection.apply_thickness_effect(curve, np.int32(50))
    report = DesignCodeReport("DNV", {"sn_curve": adjusted, "damage_contributions": None})
    table = report._sn_curve_table_html()
    assert "<td>F3</td>" in table
    assert "<td>Seawater + CP</td>" in table


@pytest.mark.parametrize("field", ["curve_class", "environment"])
def test_dnv_report_refuses_invalid_labels(field):
    for value in (False, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "D"),
                  np.datetime64("2026-01-01"), 1j, "<invalid>"):
        with pytest.raises(ValueError, match=field):
            DesignCodeReport("DNV", {"A": 1e12, "m": 3, field: value})
