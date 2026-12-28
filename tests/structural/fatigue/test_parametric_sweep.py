# ABOUTME: Tests for fatigue parametric sweep engine (WRK-157 Phase 3)
# ABOUTME: Validates damage matrix, monotonicity, sensitivity analysis, HTML report

"""Tests for parametric sweep — WRK-157 Phase 3."""

import json
import math
import tempfile
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.parametric_sweep import (
    RESULT_COLS,
    compute_sensitivity,
    generate_sweep_report,
    run_sweep,
)


# ---------------------------------------------------------------------------
# Shared fixtures
# ---------------------------------------------------------------------------

@pytest.fixture()
def simple_histogram():
    """Minimal stress histogram: two bins for quick tests."""
    return pd.DataFrame({"range": [100.0, 150.0], "count": [1e5, 1e4]})


@pytest.fixture()
def broad_histogram():
    """Multi-bin histogram spanning typical offshore design life."""
    return pd.DataFrame({
        "range": [30.0, 60.0, 90.0, 120.0, 150.0, 180.0],
        "count": [5e6, 5e5, 5e4, 5e3, 5e2, 50.0],
    })


@pytest.fixture()
def default_curves():
    return [("DNV", "D"), ("DNV", "F"), ("API", "X")]


@pytest.fixture()
def default_scf():
    return [1.0, 1.5, 2.0]


@pytest.fixture()
def default_thickness():
    return [25.0, 32.0, 40.0]


@pytest.fixture()
def default_dff():
    return [1.0, 2.0, 3.0]


# ---------------------------------------------------------------------------
# run_sweep: output shape and columns
# ---------------------------------------------------------------------------

class TestRunSweepShape:
    def test_returns_dataframe(self, simple_histogram, default_curves,
                               default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        assert isinstance(df, pd.DataFrame)

    def test_expected_row_count(self, simple_histogram, default_curves,
                                default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        expected = len(default_scf) * len(default_curves) * len(default_thickness) * len(default_dff)
        assert len(df) == expected

    def test_has_required_columns(self, simple_histogram, default_curves,
                                  default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        for col in RESULT_COLS:
            assert col in df.columns, f"Missing column: {col}"

    def test_sorted_by_dff_adjusted_damage(self, simple_histogram, default_curves,
                                           default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        assert df["dff_adjusted_damage"].is_monotonic_increasing

    def test_empty_result_for_all_invalid_curves(self, simple_histogram,
                                                  default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, [("FAKE", "Z")],
                       default_thickness, default_dff)
        assert df.empty

    def test_single_combination(self, simple_histogram):
        df = run_sweep(simple_histogram, [1.0], [("DNV", "D")], [25.0], [1.0])
        assert len(df) == 1

    def test_invalid_curve_skipped(self, simple_histogram, default_scf,
                                   default_thickness, default_dff):
        curves = [("DNV", "D"), ("FAKE", "NOPE"), ("API", "X")]
        df = run_sweep(simple_histogram, default_scf, curves,
                       default_thickness, default_dff)
        n_valid = len(default_scf) * 2 * len(default_thickness) * len(default_dff)
        assert len(df) == n_valid


# ---------------------------------------------------------------------------
# run_sweep: damage values
# ---------------------------------------------------------------------------

class TestRunSweepDamageValues:
    def test_damage_positive(self, simple_histogram, default_curves,
                             default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        assert (df["damage"] > 0).all()

    def test_damage_finite(self, simple_histogram, default_curves,
                           default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        assert df["damage"].apply(np.isfinite).all()

    def test_life_factor_is_inverse_damage(self, simple_histogram):
        df = run_sweep(simple_histogram, [1.0], [("DNV", "D")], [25.0], [1.0])
        row = df.iloc[0]
        assert abs(row["life_factor"] - 1.0 / row["damage"]) < 1e-9

    def test_dff_adjusted_damage_equals_damage_times_dff(self, simple_histogram):
        df = run_sweep(simple_histogram, [1.0], [("DNV", "D")], [25.0], [2.0])
        row = df.iloc[0]
        assert abs(row["dff_adjusted_damage"] - row["damage"] * 2.0) < 1e-9

    def test_passes_dff_flag_consistent(self, simple_histogram, default_curves,
                                        default_scf, default_thickness, default_dff):
        df = run_sweep(simple_histogram, default_scf, default_curves,
                       default_thickness, default_dff)
        for _, row in df.iterrows():
            expected = row["dff_adjusted_damage"] <= 1.0
            assert row["passes_dff"] == expected


# ---------------------------------------------------------------------------
# run_sweep: monotonicity
# ---------------------------------------------------------------------------

class TestRunSweepMonotonicity:
    def test_damage_increases_with_scf(self, broad_histogram):
        """Higher SCF → higher damage (for fixed curve/thickness/DFF)."""
        scf_values = [1.0, 1.5, 2.0, 2.5]
        df = run_sweep(broad_histogram, scf_values, [("DNV", "D")], [25.0], [1.0])
        by_scf = df.sort_values("scf")["damage"].tolist()
        assert all(b >= a for a, b in zip(by_scf, by_scf[1:]))

    def test_damage_increases_with_thickness(self, broad_histogram):
        """Greater thickness → curve degraded → higher damage."""
        thicknesses = [25.0, 32.0, 40.0, 50.0]
        df = run_sweep(broad_histogram, [1.5], [("DNV", "D")], thicknesses, [1.0])
        by_t = df.sort_values("thickness_mm")["damage"].tolist()
        assert all(b >= a for a, b in zip(by_t, by_t[1:]))

    def test_damage_increases_with_dff(self, broad_histogram):
        """Higher DFF → higher DFF-adjusted damage (linear)."""
        dff_values = [1.0, 2.0, 3.0]
        df = run_sweep(broad_histogram, [1.0], [("DNV", "D")], [25.0], dff_values)
        by_dff = df.sort_values("dff")["dff_adjusted_damage"].tolist()
        assert all(b >= a for a, b in zip(by_dff, by_dff[1:]))

    def test_stronger_curve_gives_lower_damage(self, broad_histogram):
        """DNV B (higher A) → lower damage than DNV W (lower A)."""
        df = run_sweep(broad_histogram, [1.0], [("BS", "B"), ("BS", "W")], [25.0], [1.0])
        damage_B = df[df["curve_class"] == "B"]["damage"].iloc[0]
        damage_W = df[df["curve_class"] == "W"]["damage"].iloc[0]
        assert damage_B < damage_W

    def test_scf_one_gives_less_damage_than_scf_two(self, simple_histogram):
        df = run_sweep(simple_histogram, [1.0, 2.0], [("DNV", "D")], [25.0], [1.0])
        d1 = df[df["scf"] == 1.0]["damage"].iloc[0]
        d2 = df[df["scf"] == 2.0]["damage"].iloc[0]
        assert d1 < d2


# ---------------------------------------------------------------------------
# run_sweep: histogram validation
# ---------------------------------------------------------------------------

class TestRunSweepValidation:
    @pytest.mark.parametrize("calculate", [run_sweep, compute_sensitivity])
    @pytest.mark.parametrize("reference", [
        np.float64(-1.0), np.float64(0.0), np.nan, np.inf, -np.inf, None,
    ])
    def test_invalid_reference_with_valid_wall(self, calculate, reference):
        histogram = pd.DataFrame({"range": [200.0], "count": [150_000]})
        with pytest.raises(ValueError, match="(?i)thickness"):
            calculate(histogram, [1.0], [("DNV", "D")], [50.0], [1.0], reference)

    @pytest.mark.parametrize("calculate", [run_sweep, compute_sensitivity])
    @pytest.mark.parametrize("thicknesses, reference", [
        ([None, 50.0], 25.0), ([0.0], 0.0), ([-1.0], -1.0),
    ])
    def test_each_case_requires_positive_wall_thickness(self, calculate, thicknesses, reference):
        histogram = pd.DataFrame({"range": [200.0], "count": [150_000]})
        with pytest.raises(ValueError, match="(?i)thickness"):
            calculate(histogram, [1.0], [("DNV", "D")], thicknesses, [1.0], reference)

    @pytest.mark.parametrize("actual, reference", [
        (np.nan, 25.0), (np.inf, 25.0), (-np.inf, 25.0),
        (25.0, np.nan), (25.0, np.inf), (np.inf, np.inf),
    ])
    def test_nonfinite_thickness_rejected_before_damage(self, actual, reference):
        histogram = pd.DataFrame({"range": [200.0], "count": [1_000_000]})
        with pytest.raises(ValueError, match="finite"):
            run_sweep(histogram, [1.0], [("DNV", "D")], [actual], [1.0], reference)

    def test_missing_range_raises(self):
        bad = pd.DataFrame({"count": [100.0]})
        with pytest.raises(ValueError, match="range"):
            run_sweep(bad, [1.0], [("DNV", "D")], [25.0], [1.0])

    def test_missing_count_raises(self):
        bad = pd.DataFrame({"range": [100.0]})
        with pytest.raises(ValueError, match="count"):
            run_sweep(bad, [1.0], [("DNV", "D")], [25.0], [1.0])


# ---------------------------------------------------------------------------
# run_sweep: reference thickness (no correction)
# ---------------------------------------------------------------------------

class TestThicknessCorrection:
    def test_api_thin_section_gets_no_thin_plate_credit(self):
        histogram = pd.DataFrame({"range": [200.0], "count": [10000.0]})
        # A 10 mm wall below the 25 mm reference uses t_ref: the stress stays
        # 200 MPa for every curve family (#5433). The thin-plate credit this
        # test used to pin, (10/25)^0.25, gave 1.988x the life at m = 3.
        stress = 200.0
        # API X worked example in tests/fixtures/test_vectors/fatigue/sn_curves.yaml.
        expected_damage = 10000.0 * stress**3.0 / 1.01e12  # 0.0792079
        sweep = run_sweep(histogram, [1.0], [("API", "X")], [10.0], [1.0])
        assert sweep.iloc[0]["damage"] == pytest.approx(expected_damage)

    @pytest.mark.parametrize(("cls", "log_a", "m", "k"), [
        ("B1", 15.117, 4.0, 0.0),
        ("D", 12.164, 3.0, 0.20),
    ])
    def test_welded_detail_damage_and_sensitivity(self, cls, log_a, m, k):
        reference = 25.0
        histogram = pd.DataFrame({"range": [200.0], "count": [10000.0]})
        thicknesses = [10.0, reference, 50.0]
        args = (histogram, [1.0], [("DNV", cls)], thicknesses, [1.0])
        base_damage = 10000.0 * 200.0**m / 10**log_a
        thick_damage = base_damage * (50.0 / reference)**(k * m)

        sweep = run_sweep(*args, reference_thickness_mm=reference).sort_values("thickness_mm")
        sensitivity = compute_sensitivity(*args, reference_thickness_mm=reference).set_index("parameter")
        assert sweep["damage"].tolist() == pytest.approx([base_damage, base_damage, thick_damage])
        row = sensitivity.loc["Thickness (mm)"]
        assert [row["min_damage"], row["max_damage"]] == pytest.approx([base_damage, thick_damage])

    def test_reference_thickness_matches_no_correction(self, simple_histogram):
        """t=25mm should give identical damage to an uncorrected curve."""
        df_ref = run_sweep(simple_histogram, [1.0], [("DNV", "D")], [25.0], [1.0])
        df_other = run_sweep(simple_histogram, [1.0], [("DNV", "D")], [26.0], [1.0])
        # Different thickness → different damage
        assert df_ref.iloc[0]["damage"] != pytest.approx(df_other.iloc[0]["damage"])

    def test_class_d_plate_requires_25_mm_reference(self):
        histogram = pd.DataFrame({"range": [200.0], "count": [170_000]})
        args = (histogram, [1.0], [("DNV", "D")], [32.0], [1.0])
        row = run_sweep(*args).iloc[0]
        assert row["damage"] == pytest.approx(1.0811, abs=0.00005)
        assert not row["passes_dff"]
        for calculate in (run_sweep, compute_sensitivity):
            with pytest.raises(ValueError, match="25 mm"):
                calculate(*args, reference_thickness_mm=32.0)

    def test_same_thickness_same_damage(self, simple_histogram):
        df1 = run_sweep(simple_histogram, [1.5], [("DNV", "D")], [25.0], [2.0])
        df2 = run_sweep(simple_histogram, [1.5], [("DNV", "D")], [25.0], [2.0])
        assert df1.iloc[0]["damage"] == pytest.approx(df2.iloc[0]["damage"])


# ---------------------------------------------------------------------------
# compute_sensitivity
# ---------------------------------------------------------------------------

class TestComputeSensitivity:
    def test_returns_dataframe(self, broad_histogram, default_curves,
                               default_scf, default_thickness, default_dff):
        df = compute_sensitivity(broad_histogram, default_scf, default_curves,
                                 default_thickness, default_dff)
        assert isinstance(df, pd.DataFrame)

    def test_four_parameters(self, broad_histogram, default_curves,
                             default_scf, default_thickness, default_dff):
        df = compute_sensitivity(broad_histogram, default_scf, default_curves,
                                 default_thickness, default_dff)
        assert len(df) == 4

    def test_parameter_names(self, broad_histogram, default_curves,
                             default_scf, default_thickness, default_dff):
        df = compute_sensitivity(broad_histogram, default_scf, default_curves,
                                 default_thickness, default_dff)
        params = set(df["parameter"].tolist())
        assert "SCF" in params
        assert "S-N Curve" in params
        assert "Thickness (mm)" in params
        assert "DFF" in params

    def test_sensitivity_non_negative(self, broad_histogram, default_curves,
                                      default_scf, default_thickness, default_dff):
        df = compute_sensitivity(broad_histogram, default_scf, default_curves,
                                 default_thickness, default_dff)
        assert (df["sensitivity"] >= 0).all()

    def test_sorted_by_sensitivity_descending(self, broad_histogram, default_curves,
                                               default_scf, default_thickness, default_dff):
        df = compute_sensitivity(broad_histogram, default_scf, default_curves,
                                 default_thickness, default_dff)
        assert df["sensitivity"].is_monotonic_decreasing

    def test_max_damage_gte_min_damage(self, broad_histogram, default_curves,
                                       default_scf, default_thickness, default_dff):
        df = compute_sensitivity(broad_histogram, default_scf, default_curves,
                                 default_thickness, default_dff)
        assert (df["max_damage"] >= df["min_damage"]).all()

    def test_single_value_per_param_gives_zero_sensitivity(self, simple_histogram):
        df = compute_sensitivity(
            simple_histogram, [1.0], [("DNV", "D")], [25.0], [1.0]
        )
        assert (df["sensitivity"] == 0.0).all()

    def test_scf_sensitivity_nonzero_for_varied_scf(self, broad_histogram):
        df = compute_sensitivity(
            broad_histogram, [1.0, 2.0], [("DNV", "D")], [25.0], [1.0]
        )
        scf_row = df[df["parameter"] == "SCF"].iloc[0]
        assert scf_row["sensitivity"] > 0


# ---------------------------------------------------------------------------
# generate_sweep_report
# ---------------------------------------------------------------------------

class TestGenerateSweepReport:
    def test_thickness_bar_matches_sweep_with_nondefault_reference(self):
        histogram = pd.DataFrame({"range": [200.0], "count": [170_000]})
        results = run_sweep(histogram, [1.0, 1.5], [("API", "X")], [25.0, 32.0],
                            [1.0, 2.0], reference_thickness_mm=32.0)
        html = generate_sweep_report(histogram, results, reference_thickness_mm=32.0)
        chart, _ = json.JSONDecoder().raw_decode(html.split("Plotly.newPlot('tornado', ", 1)[1])
        trace = chart["data"][0]
        damage = results.loc[(results.scf == 1.5) & (results.dff == 2.0), "dff_adjusted_damage"]
        assert trace["x"][trace["y"].index("Thickness (mm)")] == pytest.approx(damage.max() - damage.min())

    def _run(self, histogram, scf, curves, thickness, dff):
        results = run_sweep(histogram, scf, curves, thickness, dff)
        return generate_sweep_report(histogram, results)

    def test_returns_string(self, broad_histogram, default_curves,
                            default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert isinstance(html, str)

    def test_contains_html_tag(self, broad_histogram, default_curves,
                               default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert "<html" in html

    def test_contains_plotly_cdn(self, broad_histogram, default_curves,
                                 default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert "plotly" in html.lower()

    def test_custom_title_in_html(self, broad_histogram, default_curves,
                                  default_scf, default_thickness, default_dff):
        results = run_sweep(broad_histogram, default_scf, default_curves,
                            default_thickness, default_dff)
        html = generate_sweep_report(broad_histogram, results,
                                     title="Pipeline Sensitivity Study")
        assert "Pipeline Sensitivity Study" in html

    def test_contains_tornado_div(self, broad_histogram, default_curves,
                                  default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert 'id="tornado"' in html

    def test_contains_scatter_div(self, broad_histogram, default_curves,
                                  default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert 'id="scatter"' in html

    def test_contains_pass_fail_labels(self, broad_histogram, default_curves,
                                       default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        # At least one of PASS/FAIL should be in the results table
        assert "PASS" in html or "FAIL" in html

    def test_contains_summary_counts(self, broad_histogram, default_curves,
                                     default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert "Total combinations:" in html

    def test_writes_to_file(self, broad_histogram, default_curves,
                            default_scf, default_thickness, default_dff):
        results = run_sweep(broad_histogram, default_scf, default_curves,
                            default_thickness, default_dff)
        with tempfile.NamedTemporaryFile(suffix=".html", delete=False) as f:
            path = f.name
        generate_sweep_report(broad_histogram, results, output_path=path)
        content = Path(path).read_text()
        assert "<html" in content
        assert len(content) > 1000

    def test_empty_results_returns_fallback(self, simple_histogram):
        empty_df = pd.DataFrame(columns=RESULT_COLS)
        html = generate_sweep_report(simple_histogram, empty_df)
        assert "No valid sweep results" in html

    def test_html_substantial_length(self, broad_histogram, default_curves,
                                     default_scf, default_thickness, default_dff):
        html = self._run(broad_histogram, default_scf, default_curves,
                         default_thickness, default_dff)
        assert len(html) > 3000


# ---------------------------------------------------------------------------
# Integration: full pipeline
# ---------------------------------------------------------------------------

class TestIntegration:
    def test_pipeline_girth_weld_dnv_d(self):
        """Pipeline girth weld: DNV D-curve, air, SCF sweep — smoke test."""
        histogram = pd.DataFrame({
            "range": [40.0, 80.0, 120.0, 160.0],
            "count": [2e6, 1e5, 5e3, 2e2],
        })
        results = run_sweep(
            histogram,
            scf_values=[1.0, 1.2, 1.5],
            curves=[("DNV", "D")],
            thickness_values=[25.0],
            dff_values=[1.0, 3.0],
        )
        assert len(results) == 6  # 3 SCF × 1 curve × 1 thickness × 2 DFF
        # SCF=1, DFF=1 should give lowest DFF-adjusted damage
        best = results.iloc[0]
        assert best["scf"] == pytest.approx(1.0)
        assert best["dff"] == pytest.approx(1.0)

    def test_all_dnv_curves_sweep(self, broad_histogram):
        """Sweep across all DNV curves — no crashes, correct count."""
        from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves
        dnv_classes = list(StandardSNCurves.DNV_CURVES.keys())
        curves = [("DNV", c) for c in dnv_classes]
        results = run_sweep(broad_histogram, [1.0], curves, [25.0], [1.0])
        assert len(results) == len(dnv_classes)

    def test_full_report_pipeline(self, broad_histogram, default_curves,
                                  default_scf, default_thickness, default_dff):
        """run_sweep → generate_sweep_report produces valid HTML."""
        results = run_sweep(broad_histogram, default_scf, default_curves,
                            default_thickness, default_dff)
        html = generate_sweep_report(
            broad_histogram, results,
            title="Full Pipeline Test",
        )
        assert "<html" in html
        assert "Full Pipeline Test" in html
        # Tornado chart JSON must be present
        assert '"data"' in html

    def test_sensitivity_dominated_by_scf_for_wide_scf_range(self, broad_histogram):
        """Wide SCF range (1→5) should dominate narrow DFF range (1→2)."""
        df = compute_sensitivity(
            broad_histogram,
            scf_values=[1.0, 2.0, 3.0, 4.0, 5.0],
            curves=[("DNV", "D")],
            thickness_values=[25.0],
            dff_values=[1.0, 2.0],
        )
        top_param = df.iloc[0]["parameter"]
        assert top_param == "SCF"

    def test_dff_sensitivity_equals_miner_damage(self, simple_histogram):
        """DFF sensitivity should equal (max_dff - min_dff) * base_damage."""
        dff_values = [1.0, 3.0]
        df_sweep = run_sweep(simple_histogram, [1.0], [("DNV", "D")], [25.0], [1.0])
        base_damage = df_sweep.iloc[0]["damage"]

        df_sens = compute_sensitivity(
            simple_histogram, [1.0], [("DNV", "D")], [25.0], dff_values
        )
        dff_row = df_sens[df_sens["parameter"] == "DFF"].iloc[0]
        expected_sensitivity = base_damage * (dff_values[-1] - dff_values[0])
        assert dff_row["sensitivity"] == pytest.approx(expected_sensitivity, rel=1e-6)


# Audit 035
D = ("DNV", "D")
HIST = pd.DataFrame({"range": [100.], "count": [3e6]})


@pytest.mark.parametrize("calculate", [run_sweep, compute_sensitivity])
def test_integer_stress_does_not_wrap(calculate):
    # DNV-RP-C203 (2011), Table 2-1, in-air D upper branch, 25 mm.
    histogram = HIST.assign(range=np.array([128], dtype=np.uint8))
    result = calculate(histogram, [2], [D], [25], [1])
    expected = 3e6 * 256**3 / 10**12.164
    if calculate is run_sweep:
        assert result.damage.iloc[0] == pytest.approx(expected)
        assert not result.passes_dff.iloc[0]
    else:
        np.testing.assert_allclose(result.max_damage, expected)


@pytest.mark.parametrize("calculate", [run_sweep, compute_sensitivity])
@pytest.mark.parametrize("histogram", [None, HIST.iloc[:0], HIST.assign(range=False)])
def test_absent_or_boolean_histogram(calculate, histogram):
    with pytest.raises(ValueError, match="histogram|range"):
        calculate(histogram, [1], [D], [25], [1])


@pytest.mark.parametrize("calculate", [run_sweep, compute_sensitivity])
@pytest.mark.parametrize("axis,bad", [
    ("scf_values", [0]), ("scf_values", [True]), ("scf_values", [None]),
    ("dff_values", [-1]), ("dff_values", [0]), ("dff_values", [True]),
    ("dff_values", [np.nan]), ("dff_values", [np.inf]), ("dff_values", ["2"]),
    ("thickness_values", [True]), ("thickness_values", ["2"]),
    ("reference_thickness_mm", True), ("curves", [None]),
    ("curves", []), ("scf_values", []), ("thickness_values", []), ("dff_values", []),
    ("curves", None), ("scf_values", None), ("thickness_values", None), ("dff_values", None),
])
def test_invalid_sweep_axes(calculate, axis, bad):
    args = dict(scf_values=[1], curves=[("API", "X")], thickness_values=[25], dff_values=[1])
    args[axis] = bad
    with pytest.raises(ValueError, match=axis):
        calculate(HIST, **args)


def test_unknown_curve_does_not_shift_sensitivity_labels():
    result = compute_sensitivity(HIST, [1], [("DNV", "BAD"), D, ("DNV", "F")], [25], [1])
    row = result.set_index("parameter").loc["S-N Curve"]
    # DNV-RP-C203 (2011), Table 2-1, in-air D and F upper branches.
    assert row.min_damage == pytest.approx(3e6 * 100**3 / 10**12.164)
    assert row.max_damage == pytest.approx(3e6 * 100**3 / 10**11.855)
    assert (row.min_label, row.max_label) == ("DNV-D", "DNV-F")


@pytest.mark.parametrize("flag", [True, np.nan, "False"])
def test_report_uses_adjusted_damage_for_verdict(flag):
    rows = run_sweep(HIST, [1], [D], [25], [1]).assign(passes_dff=flag)
    html = generate_sweep_report(HIST, rows)
    assert "✓ PASS" not in html and "✗ FAIL" in html
    assert "Fail:</b> 1" in html


@pytest.mark.parametrize("bad", [-1, False, np.inf, "0.2"])
def test_report_rejects_invalid_adjusted_damage(bad):
    rows = run_sweep(HIST, [1], [D], [25], [1]).assign(dff_adjusted_damage=bad, passes_dff=True)
    with pytest.raises(ValueError, match="dff_adjusted_damage"):
        generate_sweep_report(HIST, rows)


def test_report_missing_damage_is_unevaluated():
    rows = run_sweep(HIST, [1], [D], [25], [1]).assign(dff_adjusted_damage=None, passes_dff=None)
    html = generate_sweep_report(HIST, rows)
    assert "Not evaluated:</b> 1" in html and "✓ PASS" not in html


@pytest.mark.parametrize("changes", [
    {"dff_adjusted_damage": 0.1}, {"dff": 0, "dff_adjusted_damage": 0.},
    {"damage": False, "dff_adjusted_damage": 0.},
])
def test_report_cannot_pass_inconsistent_rows(changes):
    rows = run_sweep(HIST, [1], [D], [25], [1]).assign(passes_dff=True, **changes)
    with pytest.raises(ValueError, match="damage|dff"):
        generate_sweep_report(HIST, rows)


# Review round 2: saved damage is recalculated from the histogram.
OVERFLOW = HIST.assign(range=np.array([128], dtype=np.uint8))


@pytest.mark.parametrize("flag", [np.nan, False, True])
def test_report_refuses_saved_overflow_damage(flag):
    # Main wrapped uint8 128 x 2 to 0 MPa and saved damage 0. The histogram
    # gives 3e6 x 256**3 / 10**12.164 = 34.50175212 (DNV-D, 25 mm).
    saved = run_sweep(OVERFLOW, [2], [D], [25], [1]).assign(
        damage=0.0, life_factor=np.inf, dff_adjusted_damage=0.0, passes_dff=flag)
    with pytest.raises(ValueError, match="does not match 34.50175"):
        generate_sweep_report(OVERFLOW, saved)


def test_report_accepts_recalculated_overflow_row_as_fail():
    rows = run_sweep(OVERFLOW, [2], [D], [25], [1]).assign(passes_dff=np.nan)
    assert rows.damage.iloc[0] == pytest.approx(3e6 * 256**3 / 10**12.164)
    html = generate_sweep_report(OVERFLOW, rows)
    assert "✓ PASS" not in html and "Fail:</b> 1" in html


def test_report_refuses_rows_from_another_reference_thickness():
    histogram = pd.DataFrame({"range": [200.0], "count": [170_000]})
    rows = run_sweep(histogram, [1.0], [("API", "X")], [32.0], [1.0],
                     reference_thickness_mm=16.0)
    with pytest.raises(ValueError, match="does not match"):
        generate_sweep_report(histogram, rows)
    assert "<html" in generate_sweep_report(histogram, rows, reference_thickness_mm=16.0)


@pytest.mark.parametrize("copy_on_write", [False, True])
@pytest.mark.parametrize("include_known", [False, True])
def test_report_unknown_saved_curve_is_unevaluated(copy_on_write, include_known):
    known = run_sweep(HIST, [1], [D], [25], [1])
    unknown = known.assign(curve_class="BAD", curve_label="DNV-BAD", passes_dff=True)
    # Independently saved sweeps can both start at row label 0.
    saved = pd.concat([known, unknown]) if include_known else unknown
    original = saved.copy()
    with pd.option_context("mode.copy_on_write", copy_on_write):
        html = generate_sweep_report(HIST, saved, max_table_rows=np.int32(2))
    # DNV-D gives 3e6 * 100**3 / 10**12.164 > 1. BAD has no verdict.
    assert "Not evaluated:</b> 1" in html
    assert f"Fail:</b> {int(include_known)}" in html
    assert "Pass:</b> 0" in html and "✓ PASS" not in html
    scatter, _ = json.JSONDecoder().raw_decode(html.split("Plotly.newPlot('scatter', ", 1)[1])
    assert all("DNV-BAD" not in trace["name"] for trace in scatter["data"])
    pd.testing.assert_frame_equal(saved, original)


def test_report_checks_counts_even_for_unknown_curves():
    saved = run_sweep(HIST, [1], [D], [25], [1]).assign(curve_class="BAD", curve_label="DNV-BAD")
    with pytest.raises(ValueError, match="count"):
        generate_sweep_report(HIST.assign(count=np.nan), saved)


def test_report_requires_results_frame():
    with pytest.raises(ValueError, match="results"):
        generate_sweep_report(HIST, None)


@pytest.mark.parametrize("field,bad", [
    ("reference_thickness_mm", np.timedelta64(1, "s")),
    ("max_table_rows", True), ("max_table_rows", np.bool_(True)),
    ("max_table_rows", np.ma.masked), ("max_table_rows", np.nan),
    ("max_table_rows", None), ("max_table_rows", np.timedelta64(2, "D")),
    ("max_table_rows", np.datetime64("2026-01-01")), ("max_table_rows", 1j),
    ("max_table_rows", "two"), ("max_table_rows", -1), ("max_table_rows", 1.5),
    ("title", None), ("output_path", False),
])
def test_report_checks_options_before_empty_result(field, bad):
    with pytest.raises(ValueError, match=field):
        generate_sweep_report(HIST, pd.DataFrame(columns=RESULT_COLS), **{field: bad})


@pytest.mark.parametrize("changes", [
    {"scf": np.nan}, {"scf": 0}, {"scf": True}, {"thickness_mm": None},
    {"thickness_mm": np.timedelta64(1, "s")}, {"standard": None}, {"curve_class": 3},
])
def test_report_refuses_unverifiable_case_inputs(changes):
    rows = run_sweep(HIST, [1], [D], [25], [1]).assign(**changes)
    with pytest.raises(ValueError, match="scf|thickness|standard"):
        generate_sweep_report(HIST, rows)


@pytest.mark.parametrize("reference", [True, np.nan, 0, None, np.int32(0)])
def test_report_refuses_invalid_reference_thickness(reference):
    rows = run_sweep(HIST, [1], [D], [25], [1])
    with pytest.raises(ValueError, match="reference_thickness_mm"):
        generate_sweep_report(HIST, rows, reference_thickness_mm=reference)


def test_report_accepts_int32_case_inputs():
    rows = run_sweep(HIST, [np.int32(1)], [D], [np.int32(25)], [np.int32(1)])
    rows = rows.astype({"scf": np.int32, "thickness_mm": np.int32, "dff": np.int32})
    assert "✗ FAIL" in generate_sweep_report(HIST, rows)
