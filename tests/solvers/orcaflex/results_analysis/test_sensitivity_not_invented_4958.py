"""Regression tests for #4958: sensitivity statistics come from the data given.

Comparators are hand calculations (closed-form two-predictor least squares)
and ``scipy.stats``. No licensed solver is used.
"""
import json
import math
from dataclasses import asdict

import numpy as np
import pandas as pd
import pytest
from scipy import stats

from digitalmodel.solvers.orcaflex.results_analysis.sensitivity_analysis import (
    ParameterRange,
    SensitivityAnalysisService,
)


@pytest.fixture
def service():
    return SensitivityAnalysisService()


def _strict_json(value):
    return json.loads(json.dumps(value, allow_nan=False, default=str))


# ---------------------------------------------------------------------------
# Item 1: load-case sensitivities from the response data, not a fixed table
# ---------------------------------------------------------------------------

class TestLoadCaseFromData:
    def test_constant_response_is_not_half(self, service):
        # A response that never changes: the old fixed table gave 0.5.
        df = pd.DataFrame({"wave_height": [1.0, 2.0, 3.0, 4.0, 5.0],
                           "tension": [200.0] * 5})
        res = service.perform_environmental_load_case_analysis(
            {"wave_height": 3.0}, df, {"wave_height": [1.0, 2.0, 3.0, 4.0, 5.0]},
            ["tension"],
        )
        item = res["load_case_analysis"]["tension"]["parameter_effects"]["wave_height"]
        assert item["sensitivity_coefficient"] is None
        assert item["status"] == "undefined"
        assert item["undefined_reason"] == "constant_response"

    def test_no_parameter_column_is_not_evaluated(self, service):
        # Responses that cannot be related to parameter values give no sensitivity.
        df = pd.DataFrame({"tension": [200.0, 210.0, 190.0, 205.0, 195.0]})
        res = service.perform_environmental_load_case_analysis(
            {"wave_height": 3.0}, df, {"wave_height": [1.0, 2.0, 3.0, 4.0, 5.0]},
            ["tension"],
        )
        lc = res["load_case_analysis"]["tension"]
        item = lc["parameter_effects"]["wave_height"]
        assert item["status"] == "not_evaluated"
        assert "wave_height" in item["undefined_reason"]
        for key in ("sensitivity_coefficient", "correlation", "p_value", "std_error"):
            assert item[key] is None
        assert lc["most_sensitive_parameter"] is None
        assert lc["sensitivity_ranking"] == []
        _strict_json(res)

    def test_sensitivity_matches_linregress_on_rows(self, service):
        hs = np.array([1.0, 2.0, 3.0, 4.0, 5.0])
        te = np.array([110.0, 148.0, 205.0, 251.0, 296.0])
        df = pd.DataFrame({"wave_height": hs, "tension": te})
        res = service.perform_environmental_load_case_analysis(
            {"wave_height": 3.0}, df, {"wave_height": hs.tolist()}, ["tension"],
        )
        item = res["load_case_analysis"]["tension"]["parameter_effects"]["wave_height"]
        ref = stats.linregress(hs, te)
        assert item["status"] == "ok"
        # Elasticity at the base point, base response = mean of the metric
        assert item["sensitivity_coefficient"] == pytest.approx(ref.slope * 3.0 / te.mean())
        assert item["correlation"] == pytest.approx(ref.rvalue)
        assert item["p_value"] == pytest.approx(ref.pvalue)
        assert [e["response_value"] for e in item["effects"]] == pytest.approx(te.tolist())

    def test_fixed_coefficient_table_removed(self, service):
        assert not hasattr(service, "_estimate_response_change")


# ---------------------------------------------------------------------------
# Item 2: no fixed p-values, fixed bands or pseudo-Sobol index
# ---------------------------------------------------------------------------

def _df(n=30, seed=42):
    rng = np.random.default_rng(seed)
    wh = rng.uniform(1, 5, n)
    wp = rng.uniform(6, 14, n)
    y = 50 * wh + 10 * wp + rng.normal(0, 5, n)
    return pd.DataFrame({"wave_height": wh, "wave_period": wp, "tension": y})


class TestNoFixedStatistics:
    def test_random_forest_has_no_fixed_p_or_band(self, service):
        results = service._random_forest_sensitivity(_df(), ["wave_height", "wave_period"], "tension")
        assert results
        for r in results:
            assert r.p_value is None
            assert r.confidence_interval is None
            reasons = r.additional_metrics["not_evaluated"]
            assert "p_value" in reasons and "confidence_interval" in reasons

    def test_one_at_a_time_has_no_fixed_p_or_band(self, service):
        df = pd.DataFrame({"wave_height": [1, 2, 3, 4, 5],
                           "tension": [100, 150, 200, 250, 300]})
        ranges = {"wave_height": ParameterRange("wave_height", 1.0, 5.0, 3.0)}
        (r,) = service._one_at_a_time_sensitivity(df, ["wave_height"], "tension", ranges)
        assert r.p_value is None
        assert r.confidence_interval is None
        assert "p_value" in r.additional_metrics["not_evaluated"]
        # (response range / median) / (parameter range / nominal) = (200/200) / (4/3)
        assert r.sensitivity_index == pytest.approx((200 / 200) / (4 / 3))

    def test_monte_carlo_reports_no_sobol_index(self, service, monkeypatch):
        x = np.array([1.0, 2.0, 3.0, 4.0, 5.0, 6.0])
        monkeypatch.setattr(service, "_generate_parameter_samples", lambda *a: [
            {"p": float(v), "i": i} for i, v in enumerate(x)])
        res = service.perform_monte_carlo_sensitivity(
            {"p": ParameterRange("p", 1.0, 6.0, 3.5)},
            lambda params: {"r": 2.0 * x[params["i"]] + 1.0}, ["r"], n_samples=len(x))
        item = res["monte_carlo_results"]["r"]["parameter_sensitivities"]["p"]
        assert item["sobol_index"] is None
        assert item["sobol_index_status"] == "not_evaluated"
        assert "Saltelli" in item["sobol_index_reason"]
        assert not hasattr(service, "_calculate_sobol_index")


# ---------------------------------------------------------------------------
# Item 3: regression p-values account for correlated inputs
# ---------------------------------------------------------------------------

X1 = np.array([1.0, 2.0, 3.0, 4.0, 5.0, 6.0])
X2 = np.array([1.0, 3.0, 2.0, 5.0, 4.0, 6.0])  # correlated with X1 (r = 0.829)
Y = np.array([3.1, 6.9, 7.2, 12.8, 12.1, 17.0])


def _hand_two_predictor():
    """Closed-form least squares for two predictors on centred sums."""
    n = len(Y)
    d1, d2, dy = X1 - X1.mean(), X2 - X2.mean(), Y - Y.mean()
    s11, s22, s12 = d1 @ d1, d2 @ d2, d1 @ d2
    s1y, s2y, syy = d1 @ dy, d2 @ dy, dy @ dy
    det = s11 * s22 - s12 ** 2
    b1 = (s22 * s1y - s12 * s2y) / det
    b2 = (s11 * s2y - s12 * s1y) / det
    sse = syy - b1 * s1y - b2 * s2y
    dof = n - 3
    s2 = sse / dof
    se1 = math.sqrt(s2 * s22 / det)  # = s / sqrt(S11 (1 - r12^2))
    se2 = math.sqrt(s2 * s11 / det)
    p1 = 2 * stats.t.sf(abs(b1 / se1), dof)
    p2 = 2 * stats.t.sf(abs(b2 / se2), dof)
    r12 = s12 / math.sqrt(s11 * s22)
    vif = 1 / (1 - r12 ** 2)
    return dict(b=(b1, b2), se=(se1, se2), p=(p1, p2), vif=vif, dof=dof,
                std=(X1.std(), X2.std()))


class TestRegressionWithCorrelatedInputs:
    def test_p_values_match_multiple_regression_hand_calc(self, service):
        hand = _hand_two_predictor()
        df = pd.DataFrame({"hs": X1, "tp": X2, "y": Y})
        res = {r.parameter: r for r in service._regression_sensitivity(df, ["hs", "tp"], "y")}
        for j, name in enumerate(["hs", "tp"]):
            r = res[name]
            assert r.status == "ok"
            # Standardised coefficient = raw slope * population std of the input
            assert r.additional_metrics["coefficient"] == pytest.approx(hand["b"][j] * hand["std"][j])
            assert r.p_value == pytest.approx(hand["p"][j], rel=1e-9)
            assert r.additional_metrics["variance_inflation_factor"] == pytest.approx(hand["vif"])
            lo, hi = r.confidence_interval
            tcrit = stats.t.ppf(0.975, hand["dof"])
            half = tcrit * hand["se"][j] * hand["std"][j]
            assert (lo, hi) == pytest.approx((r.additional_metrics["coefficient"] - half,
                                              r.additional_metrics["coefficient"] + half))

    def test_single_predictor_matches_linregress(self, service):
        df = pd.DataFrame({"hs": X1, "y": Y})
        (r,) = service._regression_sensitivity(df, ["hs"], "y")
        assert r.p_value == pytest.approx(stats.linregress(X1, Y).pvalue, rel=1e-9)

    def test_collinear_inputs_not_evaluated(self, service):
        df = pd.DataFrame({"hs": X1, "tp": 2.0 * X1, "y": Y})
        results = service._regression_sensitivity(df, ["hs", "tp"], "y")
        assert len(results) == 2
        for r in results:
            assert r.status == "undefined"
            assert r.undefined_reason == "rank_deficient_design"
            assert r.p_value is None and r.confidence_interval is None
            assert r.sensitivity_index is None and r.ranking is None
            _strict_json(asdict(r))
