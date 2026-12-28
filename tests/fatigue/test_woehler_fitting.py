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
            design_curve(mean_curve, failure_probability=0.0)
        with pytest.raises(ValueError, match="between 0 and 1"):
            design_curve(mean_curve, failure_probability=1.0)

    def test_50pct_returns_near_original(self, mean_curve):
        dc = design_curve(mean_curve, failure_probability=0.5)
        pd.testing.assert_series_equal(dc, mean_curve)

    def test_endurance_limit_with_independent_stress_scatter(self, mean_curve):
        median = mean_curve.drop("k_2")
        median["TS"] = 2.0
        dc = design_curve(median, failure_probability=0.023)
        assert dc["SD"] == pytest.approx(30.68, abs=0.005)
        assert WoehlerCurve(dc).cycles(37.0) == pytest.approx(12_236_375, abs=1)

    @pytest.mark.parametrize("k_2", [None, np.inf])
    def test_endurance_limit_lowered_without_finite_k2(self, k_2):
        # Hand check: std = log10(3) / 2.5631 = 0.18615, z(0.023) = -1.9954,
        # delta = -0.37144; SD = 52.63 * 10^(delta / 3) = 39.575 MPa and
        # N(45 MPa) = 1e7 * (39.575 / 45)^3 = 6.802e6 cycles (finite).
        median = pd.Series({
            "k_1": 3.0, "SD": 52.63, "ND": 1e7, "TN": 3.0,
            "TS": 3.0 ** (1.0 / 3.0), "failure_probability": 0.5,
        })
        if k_2 is not None:
            median["k_2"] = k_2
        dc = design_curve(median, failure_probability=0.023)
        assert dc["SD"] == pytest.approx(39.575, rel=1e-4)
        assert dc["ND"] == median["ND"]
        life = WoehlerCurve(dc).cycles(45.0)
        assert life == pytest.approx(6.802e6, rel=1e-3)
        reference = WoehlerCurve(median).transform_to_failure_probability(0.023)
        assert life == pytest.approx(reference.cycles(45.0), rel=1e-9)

    def test_unit_load_scatter_preserves_endurance_limit(self, mean_curve):
        median = mean_curve.drop("k_2")
        median["TS"] = 1.0
        dc = design_curve(median, failure_probability=0.023)
        assert dc["SD"] == median["SD"]
        expected = WoehlerCurve(median).transform_to_failure_probability(0.023)
        assert dc["ND"] == pytest.approx(float(expected.ND), rel=1e-12)
        assert np.isinf(WoehlerCurve(dc).cycles(45.0))
        std_log_n = np.log10(median["TN"]) / (2 * norm.ppf(0.9))
        shift = np.log10(WoehlerCurve(dc).cycles(100.0) / WoehlerCurve(median).cycles(100.0))
        assert shift == pytest.approx(norm.ppf(0.023) * std_log_n, abs=1e-12)

    @pytest.mark.parametrize("ts", [0.0, 0.9])
    def test_load_scatter_below_one_is_invalid(self, mean_curve, ts):
        median = mean_curve.drop("k_2")
        median["TS"] = ts
        with pytest.raises(ValueError, match="TS"):
            design_curve(median)

    @pytest.mark.parametrize("nan", [False, True])
    def test_missing_load_scatter_uses_life_scatter(self, mean_curve, nan):
        median = mean_curve.drop(["k_2", "TS"])
        if nan:
            median["TS"] = np.nan
        dc = design_curve(median)
        reference = median.copy()
        reference["TS"] = median["TN"] ** (1 / median["k_1"])
        expected = WoehlerCurve(reference).transform_to_failure_probability(0.023)
        assert dc["SD"] == pytest.approx(float(expected.SD), rel=1e-12)
        assert dc["ND"] == pytest.approx(float(expected.ND), rel=1e-12)


def test_independent_stress_scatter_with_unit_life_scatter():
    median = pd.Series(dict(k_1=3., k_2=np.inf, SD=100., ND=1e6, TN=1., TS=1.44,
                            failure_probability=.5))
    design = design_curve(median, .1)
    assert design.SD == pytest.approx(100 / np.sqrt(1.44))
    assert WoehlerCurve(design).cycles(90.) == pytest.approx(1e6 * (100 / 90)**3)


def test_fractures_only_finite_life():
    data = pd.DataFrame(dict(load=[200, 125, 100], cycles=[125000, 500000, 1000000]))
    # Least squares in log10 coordinates, log N = 11.979944 - 2.992206 log S.
    assert WoehlerCurve(fit_woehler_curve(data)).cycles(100.) == pytest.approx(989767, rel=1e-5)


def test_failed_fixed_fit_is_not_relaxed():
    data = pd.DataFrame(dict(load=[200, 100], cycles=[125000, 1000000]))
    with pytest.raises(ValueError, match="fixed"):
        fit_woehler_curve(data, method="maxlike", fixed_params={"k_1": 4})


@pytest.mark.parametrize("column,bad", [("fracture", "False"), ("runout", np.nan)])
def test_flag_type(column, bad):
    data = pd.DataFrame(dict(load=[200, 125, 100, 50], cycles=[125000, 512000, 1000000, 80000000]))
    data[column] = [column == "fracture"] * 3 + [bad]
    with pytest.raises(ValueError, match=column):
        fit_woehler_curve(data)


@pytest.mark.parametrize("method", ["elementary", "maxlike"])
def test_fracture_only_extrapolation(method):
    data = pd.DataFrame(dict(load=[200, 125, 100], cycles=[125000, 500000, 1000000]),
                        dtype=np.int32)
    fit = fit_woehler_curve(data, method=method)
    # Least squares on the three log10 pairs, evaluated below the reference stress.
    expected = 10**11.979944252 / 75**2.992205728
    assert WoehlerCurve(fit).cycles(75.) == pytest.approx(expected, rel=1e-8)
    assert fit.k_2 == fit.k_1


@pytest.mark.parametrize("column", ["load", "stress_range", "cycles"])
def test_fit_requires_positive_measurements(column):
    data = pd.DataFrame(dict(load=[200, 125, 100], cycles=[125000, 500000, 1000000]))
    if column == "stress_range":
        data = data.rename(columns={"load": column})
    for bad in (True, np.bool_(False), None, np.nan, np.inf, np.ma.masked, 0, -1,
                np.timedelta64(1, "s"), np.datetime64("2021-01-01"), 1+0j, "100", "bad"):
        changed = data.copy()
        changed[column] = pd.Series([bad, *data[column][1:]], dtype=object)
        with pytest.raises((TypeError, ValueError), match=column):
            fit_woehler_curve(changed)
    data[column] = np.nan
    with pytest.raises(ValueError, match=column):
        fit_woehler_curve(data)


def test_invalid_fixed_parameters_refused_before_fit():
    data = generate_test_data(k_1=3, log_a=11.855, n_samples=30, seed=42)
    for bad in (True, np.bool_(True), np.nan, None, 0, np.timedelta64(1, "D"), "3", 3j):
        with pytest.raises((TypeError, ValueError), match="k_1"):
            fit_woehler_curve(data, "maxlike", {"k_1": bad})
