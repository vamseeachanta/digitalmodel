"""Tests for Woehler curve fitting from fatigue test data."""

import numpy as np
import pandas as pd
import pytest
from pylife.materiallaws.woehlercurve import WoehlerCurve
from scipy.stats import norm

from digitalmodel.fatigue.woehler_fitting import (
    design_curve,
    fit_woehler_curve,
    generate_test_data,
)


class TestGenerateTestData:
    """Verify synthetic test data generation."""

    def test_returns_correct_columns(self):
        df = generate_test_data(k_1=3.0, log_a=11.855)
        assert set(df.columns) == {"stress_range", "cycles", "runout"}

    def test_returns_requested_sample_count(self):
        df = generate_test_data(k_1=3.0, log_a=11.855, n_samples=15)
        assert len(df) == 15

    def test_includes_runouts(self):
        df = generate_test_data(k_1=3.0, log_a=11.855, n_samples=20)
        assert df["runout"].any(), "Should include at least one runout"

    def test_includes_fractures(self):
        df = generate_test_data(k_1=3.0, log_a=11.855, n_samples=20)
        assert (~df["runout"]).any(), "Should include at least one fracture"

    def test_reproducible_with_seed(self):
        df1 = generate_test_data(k_1=3.0, log_a=11.855, seed=123)
        df2 = generate_test_data(k_1=3.0, log_a=11.855, seed=123)
        pd.testing.assert_frame_equal(df1, df2)

    def test_endurance_stress_controls_runouts(self):
        df = generate_test_data(k_1=3.0, log_a=11.855, endurance_stress=100)
        runout_stresses = df.loc[df["runout"], "stress_range"]
        assert (runout_stresses <= 100).all()


class TestFitWoehlerCurve:
    """Test curve fitting with synthetic data."""

    @pytest.fixture()
    def synthetic_data(self):
        """Generate data with known DNV Cat F parameters."""
        return generate_test_data(
            k_1=3.0, log_a=11.855, n_samples=30, scatter_log=0.10, seed=42
        )

    def test_elementary_returns_required_keys(self, synthetic_data):
        result = fit_woehler_curve(synthetic_data, method="elementary")
        for key in ("k_1", "SD", "ND", "TN"):
            assert key in result.index, f"Missing key: {key}"

    def test_elementary_slope_reasonable(self, synthetic_data):
        result = fit_woehler_curve(synthetic_data, method="elementary")
        # Slope should be in the ballpark of 3.0 (true value)
        assert 1.5 < result["k_1"] < 6.0, f"Slope {result['k_1']} out of range"

    def test_elementary_sd_positive(self, synthetic_data):
        result = fit_woehler_curve(synthetic_data, method="elementary")
        assert result["SD"] > 0, "SD must be positive"

    def test_maxlike_returns_required_keys(self, synthetic_data):
        result = fit_woehler_curve(synthetic_data, method="maxlike")
        for key in ("k_1", "SD", "ND", "TN"):
            assert key in result.index, f"Missing key: {key}"

    def test_maxlike_with_fixed_slope(self, synthetic_data):
        result = fit_woehler_curve(
            synthetic_data, method="maxlike", fixed_params={"k_1": 3.0}
        )
        assert abs(result["k_1"] - 3.0) < 0.01, "Fixed k_1 should be 3.0"

    def test_invalid_method_raises(self, synthetic_data):
        with pytest.raises(ValueError, match="method must be"):
            fit_woehler_curve(synthetic_data, method="bogus")

    def test_load_column_accepted(self):
        """Verify 'load' is accepted as alternative to 'stress_range'."""
        df = pd.DataFrame({
            "load": [200, 200, 150, 150, 100, 100, 80, 80],
            "cycles": [1e4, 1.2e4, 5e4, 6e4, 3e5, 4e5, 2e6, 3e6],
            "fracture": [True, True, True, True, True, True, False, False],
        })
        result = fit_woehler_curve(df, method="elementary")
        assert "k_1" in result.index


class TestInputValidation:
    """Test data validation and error handling."""

    def test_empty_dataframe_raises(self):
        with pytest.raises(ValueError, match="non-empty"):
            fit_woehler_curve(pd.DataFrame())

    def test_missing_stress_column_raises(self):
        df = pd.DataFrame({"cycles": [1e5], "runout": [False]})
        with pytest.raises(ValueError, match="stress_range.*load"):
            fit_woehler_curve(df)

    def test_missing_cycles_column_raises(self):
        df = pd.DataFrame({"stress_range": [100], "runout": [False]})
        with pytest.raises(ValueError, match="cycles"):
            fit_woehler_curve(df)

    def test_too_few_fractures_raises(self):
        df = pd.DataFrame({
            "stress_range": [100],
            "cycles": [1e5],
            "runout": [False],
        })
        with pytest.raises(ValueError, match="at least 2"):
            fit_woehler_curve(df)


class TestDesignCurve:
    """Test design curve probability shift."""

    @pytest.fixture()
    def mean_curve(self):
        return pd.Series({
            "k_1": 3.0,
            "k_2": 5.0,
            "SD": 52.63,
            "ND": 1e7,
            "TN": 3.0,
            "TS": 1.44,
            "failure_probability": 0.5,
        })

    def test_design_preserves_knee_stress(self, mean_curve):
        dc = design_curve(mean_curve, failure_probability=0.023)
        assert dc["SD"] == mean_curve["SD"]

    @pytest.mark.parametrize("stress", [25.0, 100.0])
    def test_log_life_shift_at_fixed_stress(self, mean_curve, stress):
        probability = 0.023
        dc = design_curve(mean_curve, failure_probability=probability)
        median_life = WoehlerCurve(mean_curve).cycles(stress)
        design_life = WoehlerCurve(dc).cycles(stress)
        std_log_n = np.log10(mean_curve["TN"]) / (2 * norm.ppf(0.9))
        assert np.log10(design_life / median_life) == pytest.approx(
            norm.ppf(probability) * std_log_n, abs=1e-12
        )

    def test_design_nd_lower_than_mean(self, mean_curve):
        dc = design_curve(mean_curve, failure_probability=0.023)
        assert dc["ND"] < mean_curve["ND"], "Design ND must be lower than mean"

    def test_failure_probability_stored(self, mean_curve):
        dc = design_curve(mean_curve, failure_probability=0.05)
        assert dc["failure_probability"] == 0.05

    def test_lower_probability_gives_lower_knee_life(self, mean_curve):
        dc_5pct = design_curve(mean_curve, failure_probability=0.05)
        dc_2pct = design_curve(mean_curve, failure_probability=0.023)
        assert dc_2pct["ND"] < dc_5pct["ND"]

    def test_invalid_probability_raises(self, mean_curve):
        with pytest.raises(ValueError, match="between 0 and 1"):
            design_curve(mean_curve, failure_probability=np.nan)
        with pytest.raises(ValueError, match="between 0 and 1"):
            design_curve(mean_curve, failure_probability=0.0)
        with pytest.raises(ValueError, match="between 0 and 1"):
            design_curve(mean_curve, failure_probability=1.0)

    @pytest.mark.parametrize("field, value", [
        ("failure_probability", np.nan), ("TN", np.nan), ("TN", np.inf), ("TS", np.inf),
    ])
    def test_invalid_fit_cannot_be_labelled_as_design(self, mean_curve, field, value):
        median = mean_curve.drop("k_2")
        median[field] = value
        with pytest.raises(ValueError, match=field):
            design_curve(median)

    def test_50pct_returns_near_original(self, mean_curve):
        dc = design_curve(mean_curve, failure_probability=0.5)
        pd.testing.assert_series_equal(dc, mean_curve)

    @pytest.mark.parametrize("k2", [5.0, np.inf])
    def test_reselecting_probability_does_not_shift_twice(self, mean_curve, k2):
        mean_curve["k_2"] = k2
        design = design_curve(mean_curve, 0.023)
        pd.testing.assert_series_equal(design_curve(design, 0.023), design)
        restored = design_curve(design, 0.5)
        assert restored["SD"] == pytest.approx(mean_curve["SD"])
        assert restored["ND"] == pytest.approx(mean_curve["ND"])

    def test_pylife_restores_both_branches_of_fixed_knee_design(self, mean_curve):
        design = design_curve(mean_curve, 0.023)
        stresses = np.array([25., 60., 100.])
        np.testing.assert_allclose(
            WoehlerCurve(design).cycles(stresses, failure_probability=0.5),
            WoehlerCurve(mean_curve).cycles(stresses),
        )
        assert mean_curve["TS"] == 1.44

    @pytest.mark.parametrize("tn, ts", [(3.0, 1.0), (1.0, 1.44)])
    def test_zero_scatter_in_one_direction(self, mean_curve, tn, ts):
        median = mean_curve.drop("k_2")
        median["TN"], median["TS"] = tn, ts
        expected = WoehlerCurve(median.copy()).transform_to_failure_probability(0.023)
        design = design_curve(median)
        assert design["SD"] == pytest.approx(float(expected.SD))
        assert design["ND"] == pytest.approx(float(expected.ND))

    @pytest.mark.parametrize("ts", [1.44, np.nan])
    def test_endurance_limit_lowered_without_k_2(self, mean_curve, ts):
        # Fitted curves carry no k_2: SD is an endurance limit with scatter TS.
        median = mean_curve.drop("k_2")
        median["TS"] = ts
        dc = design_curve(median, failure_probability=0.023)
        reference = median.copy()
        reference["TS"] = ts if np.isfinite(ts) else median["TN"] ** (1 / 3)
        expected = WoehlerCurve(reference).transform_to_failure_probability(0.023)
        assert dc["SD"] == pytest.approx(float(expected.SD), rel=1e-12)
        assert dc["ND"] == pytest.approx(float(expected.ND), rel=1e-12)
        assert WoehlerCurve(dc).cycles(100., failure_probability=0.5) == pytest.approx(
            WoehlerCurve(reference).cycles(100.)
        )
        # 45 MPa lies between the 2.3 % and median endurance limits.
        assert np.isfinite(WoehlerCurve(dc).cycles(45.0))
        assert np.isinf(WoehlerCurve(median).cycles(45.0))
        std_log_n = np.log10(median["TN"]) / (2 * norm.ppf(0.9))
        shift = np.log10(WoehlerCurve(dc).cycles(100.0) / WoehlerCurve(median).cycles(100.0))
        assert shift == pytest.approx(norm.ppf(0.023) * std_log_n, abs=1e-12)
