# ABOUTME: Tests for S-N curve comparison report generator (WRK-157 Phase 2)
# ABOUTME: Validates HTML generation, curve overlay, parameter tables, DFF bands

"""Tests for S-N curve comparison report — WRK-157."""

import tempfile

import pytest

from digitalmodel.structural.fatigue.sn_comparison_report import (
    generate_sn_comparison_report,
    _curve_points,
)
from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves


# ===================================================================
# Curve point generation
# ===================================================================

class TestCurvePoints:
    def test_curve_points_returns_arrays(self):
        curve = StandardSNCurves.get_curve("DNV", "D")
        N, S = _curve_points(curve)
        assert len(N) == 200
        assert len(S) == 200

    def test_curve_points_stress_decreases_with_cycles(self):
        curve = StandardSNCurves.get_curve("DNV", "D")
        N, S = _curve_points(curve)
        # Overall trend: stress decreases as cycles increase
        assert S[0] > S[-1]

    def test_curve_points_custom_range(self):
        curve = StandardSNCurves.get_curve("DNV", "D")
        N, S = _curve_points(curve, n_min=1e4, n_max=1e8, n_points=50)
        assert len(N) == 50
        assert N[0] >= 1e4
        assert N[-1] <= 1e8


# ===================================================================
# Report generation
# ===================================================================

class TestReportGeneration:
    def test_generates_html_string(self):
        html = generate_sn_comparison_report([("DNV", "D")])
        assert isinstance(html, str)
        assert "<html>" in html

    def test_contains_plotly_cdn(self):
        html = generate_sn_comparison_report([("DNV", "D")])
        assert "plotly" in html.lower()

    def test_contains_curve_name(self):
        html = generate_sn_comparison_report([("DNV", "D"), ("API", "X")])
        assert "DNV" in html
        assert "API" in html

    def test_contains_parameter_table(self):
        html = generate_sn_comparison_report([("DNV", "D")])
        assert "log" in html  # log10(A) column header
        assert "5.73" in html  # Part of DNV D curve A coefficient

    def test_contains_comparison_table(self):
        html = generate_sn_comparison_report([("DNV", "D"), ("BS", "D")])
        assert "Allowable Cycles" in html
        assert "100" in html  # Reference stress 100 MPa

    def test_multi_standard_comparison(self):
        curves = [
            ("DNV", "D"), ("DNV", "F"),
            ("API", "X"), ("BS", "D"),
            ("AWS", "D"),
        ]
        html = generate_sn_comparison_report(curves)
        assert "DNV D" in html
        assert "API X" in html
        assert "BS D" in html
        assert "AWS D" in html
        assert len(html) > 2000

    def test_custom_title(self):
        html = generate_sn_comparison_report(
            [("DNV", "D")],
            title="Pipeline Girth Weld S-N Comparison",
        )
        assert "Pipeline Girth Weld" in html

    def test_no_dff_bands(self):
        html = generate_sn_comparison_report(
            [("DNV", "D")],
            show_dff_bands=False,
        )
        assert "<html>" in html
        # Should NOT have DFF band labels
        assert "DFF = 2" not in html

    def test_with_dff_bands(self):
        html = generate_sn_comparison_report(
            [("DNV", "D")],
            show_dff_bands=True,
        )
        assert "DFF = 2" in html
        assert "DFF = 3" in html


# ===================================================================
# File output
# ===================================================================

class TestFileOutput:
    def test_writes_to_file(self):
        with tempfile.NamedTemporaryFile(suffix=".html", delete=False) as f:
            path = f.name

        generate_sn_comparison_report(
            [("DNV", "D"), ("API", "X")],
            output_path=path,
        )

        with open(path) as f:
            content = f.read()
        assert "<html>" in content
        assert len(content) > 1000

    def test_returns_html_even_when_writing(self):
        with tempfile.NamedTemporaryFile(suffix=".html", delete=False) as f:
            path = f.name

        html = generate_sn_comparison_report(
            [("DNV", "D")],
            output_path=path,
        )
        assert isinstance(html, str)
        assert "<html>" in html


# ===================================================================
# Edge cases
# ===================================================================

class TestEdgeCases:
    def test_invalid_curve_skipped(self):
        html = generate_sn_comparison_report([
            ("DNV", "D"),  # valid
            ("DNV", "NONEXISTENT"),  # invalid — should be skipped
        ])
        assert "DNV D" in html
        assert "NONEXISTENT" not in html

    def test_all_invalid_curves(self):
        html = generate_sn_comparison_report([
            ("FAKE", "Z"),
        ])
        assert "No valid curves" in html

    def test_single_curve(self):
        html = generate_sn_comparison_report([("BS", "D")])
        assert "BS D" in html

    def test_all_dnv_curves(self):
        """Test with all 14 DNV curves."""
        dnv_classes = list(StandardSNCurves.DNV_CURVES.keys())
        curves = [("DNV", c) for c in dnv_classes]
        html = generate_sn_comparison_report(curves, title="All DNV Curves")
        assert "All DNV Curves" in html
        assert len(html) > 5000


# ===================================================================
# Fatigue limit display
# ===================================================================

class TestFatigueLimits:
    def test_fatigue_limit_shown_in_table(self):
        html = generate_sn_comparison_report([("DNV", "D")])
        # DNV D has fatigue limit of 52.63 MPa
        assert "52.6" in html

    def test_zero_fatigue_limit_shown(self):
        html = generate_sn_comparison_report([("API", "S-N1")])
        # API S-N1 has fatigue limit of 0.0
        assert "0.0" in html


def test_dff_band_factors_life_across_knee():
    import json

    html = generate_sn_comparison_report([("DNV", "D")], n_min=1e6, n_max=1e7)
    traces, _ = json.JSONDecoder().raw_decode(html.split("Plotly.newPlot('sn-chart', ")[1])
    band = next(t for t in traces if t["name"] == "DFF = 2")
    # DNV-RP-C203 (2011) Table 2-1, D in air. DFF*N/N_allow = 1.
    assert band["y"][0] == pytest.approx((10**12.164 / 2e6)**(1/3))
    assert band["y"][-1] == pytest.approx((10**15.606 / 2e7)**(1/5))


@pytest.mark.parametrize("bounds", [{"n_min": None}, {"n_min": True}, {"n_max": float("nan")},
                                    {"n_min": 1e6, "n_max": 1e5}])
def test_refuse_invalid_comparison_bounds(bounds):
    with pytest.raises(ValueError):
        generate_sn_comparison_report([("DNV", "D")], **bounds)


@pytest.fixture
def plotter(tmp_path):
    from digitalmodel.structural.fatigue.sn_curve_plotter import SNCurvePlotter

    path = tmp_path / "synthetic.csv"
    # S=100 at N=1e6 on both branches. Explicit constant amplitude limit 20 MPa.
    path.write_text(
        "Lookup Index,Curve Type,# of Slopes,Log a1~,m1,Transfer Cycles 1,"
        "Log a2~,m2,Transfer Stress 1 (Mpa),CAFL (Mpa)\n"
        "1,synthetic,2,12,3,1000000,16,5,100,20\n"
    )
    return SNCurvePlotter(path)


def test_transfer_stress_is_not_fatigue_limit(plotter):
    _, stresses = plotter.calculate_sn_points(1, n_max=1e8, scf=2)
    assert stresses[-1] == pytest.approx((1e16 / 1e8)**0.2 / 2)
    _, stresses = plotter.calculate_sn_points(1, n_max=1e10, scf=2)
    assert stresses[-1] == pytest.approx(20 / 2)


def test_only_sample_active_branch(plotter):
    cycles, stresses = plotter.calculate_sn_points(
        1, n_min=1e8, n_max=1e9, num_points=5, include_fatigue_limit=False,
    )
    assert len(cycles) == 5
    assert cycles[0] == pytest.approx(1e8)
    assert cycles[-1] == pytest.approx(1e9)
    assert stresses == pytest.approx((1e16 / cycles)**0.2)


@pytest.mark.parametrize("kwargs", [
    {"scf": 0}, {"scf": -1}, {"scf": True}, {"n_min": -1}, {"num_points": 1},
])
def test_refuse_invalid_plot_settings(plotter, kwargs):
    with pytest.raises(ValueError):
        plotter.calculate_sn_points(1, **kwargs)


@pytest.mark.parametrize("column, value", [
    ("# of Slopes", 0), ("m2", -5), ("m2", 0), ("m2", float("nan")), ("Log a1~", float("nan")),
    ("Transfer Cycles 1", -1), ("Transfer Cycles 1", float("nan")),
])
def test_refuse_broken_csv_branch(plotter, column, value):
    plotter.df.loc[0, column] = value
    with pytest.raises(ValueError):
        plotter.calculate_sn_points(1)


def test_boolean_cannot_select_first_curve(plotter):
    with pytest.raises(ValueError):
        plotter.calculate_sn_points(True)


def test_signed_first_slope_uses_magnitude(plotter):
    # Same CSV convention as the fatigue solver. N = 1e12 S^-3.
    plotter.df.loc[0, "m1"] = -3
    _, stresses = plotter.calculate_sn_points(1, n_min=1e3, include_fatigue_limit=False)
    assert stresses[0] == pytest.approx(1000)
