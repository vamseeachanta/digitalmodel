"""Regression tests for #4958: comparative analysis and anomaly detection.

Comparators are hand calculations or scipy.
"""
import subprocess
import sys
import textwrap
import warnings

import numpy as np
import pandas as pd
import pytest
from scipy import stats

from digitalmodel.solvers.orcaflex.results_analysis.anomaly_detection import (
    AnomalyDetectionService,
)
from digitalmodel.solvers.orcaflex.results_analysis.comparative_analysis import (
    ComparativeAnalysisService,
)


@pytest.fixture
def comp():
    return ComparativeAnalysisService()


@pytest.fixture
def anom():
    return AnomalyDetectionService()


# ---------------------------------------------------------------------------
# A. Missing environmental parameter is not filled with zero
# ---------------------------------------------------------------------------

class TestMissingEnvironmentalParameter:
    def _data(self):
        # 'current' is given for only four of five cases.
        hs = [1.0, 2.0, 3.0, 4.0, 5.0]
        cur = [0.2, 0.4, 0.5, 0.9, None]
        resp = [10.0, 21.0, 29.0, 41.0, 50.0]
        env = {}
        rsp = {}
        for i in range(5):
            env[f"c{i}"] = {"hs": hs[i]}
            if cur[i] is not None:
                env[f"c{i}"]["current"] = cur[i]
            rsp[f"c{i}"] = pd.DataFrame({"m": [resp[i]]})
        return env, rsp, cur, resp

    def test_correlation_uses_only_cases_where_parameter_given(self, comp):
        env, rsp, cur, resp = self._data()
        out = comp.compare_environmental_conditions(env, rsp, ["m"])
        got = out["sensitivity_analysis"]["m"]["correlations"]["current"]
        r, p = stats.pearsonr(cur[:4], resp[:4])
        assert got["correlation"] == pytest.approx(r)
        assert got["p_value"] == pytest.approx(p)
        assert got["n_pairs"] == 4

    def test_fewer_than_three_pairs_not_evaluated(self, comp):
        env, rsp, _, _ = self._data()
        for case in ["c1", "c2"]:
            env[case].pop("current")
        out = comp.compare_environmental_conditions(env, rsp, ["m"])
        res = out["sensitivity_analysis"]["m"]
        assert "current" not in res["correlations"]
        assert "fewer than 3" in res["not_evaluated"]["current"]


# ---------------------------------------------------------------------------
# B. One Cohen's d, Holm-adjusted pairwise p, direction of preference
# ---------------------------------------------------------------------------

A = np.array([10.0, 12.0, 11.0, 13.0, 14.0])
B = np.array([8.0, 9.0, 7.0, 10.0])


def _hand_cohens_d(a, b):
    n1, n2 = len(a), len(b)
    s1 = sum((x - a.mean()) ** 2 for x in a) / (n1 - 1)
    s2 = sum((x - b.mean()) ** 2 for x in b) / (n2 - 1)
    sp = np.sqrt(((n1 - 1) * s1 + (n2 - 1) * s2) / (n1 + n2 - 2))
    return (a.mean() - b.mean()) / sp


class TestCohensD:
    def test_pairwise_uses_pooled_sample_sd(self, comp):
        res = comp._perform_pairwise_comparisons({"a": A, "b": B}, "m", 0.95, "parametric")
        assert res[0].effect_size == pytest.approx(abs(_hand_cohens_d(A, B)))

    def test_benchmark_uses_same_definition(self, comp):
        out = comp.benchmark_performance(pd.DataFrame({"m": A}), pd.DataFrame({"m": B}), ["m"])
        assert out["benchmark_results"]["m"]["effect_size"] == pytest.approx(_hand_cohens_d(A, B))

    def test_zero_pooled_sd_not_evaluated(self, comp):
        c = np.array([5.0, 5.0, 5.0])
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", RuntimeWarning)
            res = comp._perform_pairwise_comparisons({"a": c, "b": c.copy()}, "m", 0.95, "parametric")
        assert res[0].effect_size is None


class TestHolm:
    def test_holm_adjusted_p_values(self, comp):
        rng = np.random.RandomState(1)
        data = {
            "a": rng.normal(0, 1, 30),
            "b": rng.normal(0.8, 1, 30),
            "c": rng.normal(0.3, 1, 30),
        }
        res = comp._perform_pairwise_comparisons(data, "m", 0.95, "parametric")
        raw = [r.p_value for r in res]
        # Hand Holm step-down: sort ascending, multiply by (m - rank), running max, cap 1
        m = len(raw)
        order = sorted(range(m), key=lambda i: raw[i])
        adj = [0.0] * m
        running = 0.0
        for rank, i in enumerate(order):
            running = max(running, min(1.0, (m - rank) * raw[i]))
            adj[i] = running
        assert [r.p_value_adjusted for r in res] == pytest.approx(adj)
        for r in res:
            assert r.is_significant == (r.p_value_adjusted < 0.05)


class TestDirection:
    def _dfs(self):
        return {"low": pd.DataFrame({"stress": [100.0, 101, 99, 100, 102, 98]}),
                "high": pd.DataFrame({"stress": [200.0, 201, 199, 200, 202, 198]})}

    def test_no_direction_no_best_case(self, comp):
        out = comp.compare_loading_conditions(self._dfs(), ["stress"], test_type="parametric")
        recs = " ".join(out["comparison_results"]["stress"]["recommendations"])
        assert "Best performing" not in recs
        assert "direction of preference not given" in recs

    def test_lower_is_better_for_stress(self, comp):
        out = comp.compare_loading_conditions(
            self._dfs(), ["stress"], test_type="parametric", preference={"stress": "lower"})
        recs = out["comparison_results"]["stress"]["recommendations"]
        assert "Best performing condition: low" in recs
        assert "Worst performing condition: high" in recs

    def test_benchmark_lower_is_better(self, comp):
        cur = pd.DataFrame({"stress": [100.0, 101, 99, 100]})
        ref = pd.DataFrame({"stress": [200.0, 201, 199, 200]})
        out = comp.benchmark_performance(cur, ref, ["stress"], preference={"stress": "lower"})
        assert out["benchmark_results"]["stress"]["performance_category"] == "significantly_better"
        assert out["overall_assessment"]["overall_assessment"] == "improved"

    def test_benchmark_without_direction_not_better(self, comp):
        cur = pd.DataFrame({"stress": [100.0, 101, 99, 100]})
        ref = pd.DataFrame({"stress": [200.0, 201, 199, 200]})
        out = comp.benchmark_performance(cur, ref, ["stress"])
        br = out["benchmark_results"]["stress"]
        assert "better" not in br["performance_category"]
        assert "worse" not in br["performance_category"]
        assert "better than" not in br["interpretation"]
        assert "worse than" not in br["interpretation"]
        assert "lower than benchmark" in br["interpretation"]
        assert out["overall_assessment"]["overall_assessment"] == "not evaluated"

    def test_invalid_direction_rejected(self, comp):
        with pytest.raises(ValueError):
            comp.benchmark_performance(pd.DataFrame({"m": A}), pd.DataFrame({"m": B}), ["m"],
                                       preference={"m": "up"})


# ---------------------------------------------------------------------------
# C. Method-specific default thresholds
# ---------------------------------------------------------------------------

class TestDefaultThresholds:
    def test_z_score_default_flags_tail_of_normal(self, anom):
        x = np.random.RandomState(0).standard_normal(200_000)
        out = anom.detect_statistical_outliers(x, method="z_score", return_scores=False)
        expected = 2 * stats.norm.sf(3.0) * 100  # 0.27 %
        assert out["threshold_info"]["threshold"] == 3.0
        assert out["outlier_percentage"] == pytest.approx(expected, abs=0.05)

    def test_iqr_default_is_tukey_1_5(self, anom):
        out = anom.detect_statistical_outliers(np.arange(20.0), method="iqr")
        assert out["threshold_info"]["threshold"] == 1.5

    def test_modified_z_default_3_5(self, anom):
        out = anom.detect_statistical_outliers(np.arange(20.0), method="modified_z_score")
        assert out["threshold_info"]["threshold"] == 3.5

    def test_caller_threshold_kept(self, anom):
        out = anom.detect_statistical_outliers(np.arange(20.0), method="z_score",
                                               threshold_factor=2.0)
        assert out["threshold_info"]["threshold"] == 2.0


# ---------------------------------------------------------------------------
# D. A short column does not stop the scan
# ---------------------------------------------------------------------------

def test_short_column_skipped_with_reason(anom):
    df = pd.DataFrame({
        "good": [1.0, 2.0, 3.0, 4.0, 5.0, 100.0],
        "short": [1.0, 2.0, np.nan, np.nan, np.nan, np.nan],
    })
    out = anom.comprehensive_anomaly_scan(df, methods=["iqr", "z_score"])
    stat = out["results"]["statistical_outliers"]
    assert "good" in stat
    assert "short" not in stat
    assert "fewer than 3" in out["skipped_columns"]["short"]


# ---------------------------------------------------------------------------
# E. Import does not switch off warnings globally
# ---------------------------------------------------------------------------

def test_import_keeps_warning_filters():
    code = textwrap.dedent("""
        import warnings
        before = list(warnings.filters)
        import digitalmodel.solvers.orcaflex.results_analysis.anomaly_detection  # noqa
        after = list(warnings.filters)
        added = [f for f in after if f not in before]
        assert not any(f[0] == 'ignore' and f[2] is Warning and f[1] is None
                       for f in added), added
    """)
    subprocess.run([sys.executable, "-c", code], check=True)
