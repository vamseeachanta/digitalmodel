"""
Comparative Analysis Service for OrcaFlex Results Dashboard

Provides comprehensive comparative analysis capabilities including:
- Multi-case comparison
- Loading condition analysis
- Environmental condition comparison
- Statistical significance testing
- Performance benchmarking
"""

import numpy as np
import pandas as pd
from scipy import stats
from scipy.stats import ttest_ind, mannwhitneyu, kruskal
from typing import Dict, List, Tuple, Optional, Any, Union
import logging
from dataclasses import dataclass
from enum import Enum
import itertools
import math
from datetime import datetime
from decimal import Decimal

from digitalmodel.common.validate import finite
from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity

logger = logging.getLogger(__name__)


class ComparisonType(Enum):
    PAIRWISE = "pairwise"
    GROUP = "group"
    TREND = "trend"
    BENCHMARK = "benchmark"


class TestType(Enum):
    PARAMETRIC = "parametric"
    NON_PARAMETRIC = "non_parametric"
    AUTO = "auto"


PREFERENCES = ("higher", "lower")
NO_DIRECTION = "not evaluated: direction of preference not given"
NO_PERCENTAGE = (
    "percentage not evaluated: the reference mean is zero or a mean is not finite"
)
MIN_CORRELATION_PAIRS = 3

# Equivalence band of the benchmark comparison. percent_difference is already a
# relative error in percent, (current - reference) / |reference| x 100, so the
# band is its residual from zero: |percent - 0| < 5 %. The comparator stays
# strict as before (#8425); a value within rel_tol 1e-9 of 5 % is on the edge.
EQUIVALENCE_PERCENT = 5.0
EQUIVALENCE_CRITERION = Criterion(
    "absolute_residual", "<", "%",
    Quantity("5", "%"),
    "comparative analysis equivalence band (module constant; not from a standard)",
)
_ZERO_PERCENT = Quantity("0", "%")


@dataclass
class ComparisonResult:
    """Container for comparison analysis results.

    ``effect_size`` is the magnitude of Cohen's d (pooled sample standard
    deviation), or None when it is undefined. ``p_value`` is the raw test
    p-value; ``p_value_adjusted`` is Holm-adjusted over the family of pairwise
    tests for the metric, and ``is_significant`` uses the adjusted value.
    """
    case_1: str
    case_2: str
    metric: str
    test_statistic: float
    p_value: float
    effect_size: Optional[float]
    is_significant: bool
    confidence_level: float
    mean_difference: float
    percent_difference: Optional[float]  # None when the reference mean is zero
    recommendation: str
    p_value_adjusted: Optional[float] = None


def cohens_d(sample_1: np.ndarray, sample_2: np.ndarray) -> Optional[float]:
    """Signed Cohen's d, ``(mean_1 - mean_2) / s_p``.

    ``s_p = sqrt(((n1-1)*s1**2 + (n2-1)*s2**2) / (n1+n2-2))`` with sample
    variances (ddof=1). Returns None when it is undefined: fewer than one
    degree of freedom, or zero pooled standard deviation.
    """
    a = np.asarray(sample_1, dtype=float)
    b = np.asarray(sample_2, dtype=float)
    n1, n2 = a.size, b.size
    if n1 + n2 - 2 < 1 or n1 == 0 or n2 == 0:
        return None
    if np.all(a == a[0]) and np.all(b == b[0]):
        return None
    ss1 = np.sum((a - a.mean()) ** 2)
    ss2 = np.sum((b - b.mean()) ** 2)
    pooled = np.sqrt((ss1 + ss2) / (n1 + n2 - 2))
    if pooled == 0:
        return None
    return float((a.mean() - b.mean()) / pooled)


def percent_difference(mean_difference: float, reference_mean: float) -> Optional[float]:
    """Difference as a percentage of ``|reference_mean|``, so its sign is the
    sign of the difference. None when the reference mean is zero (#4958) or
    the result is not finite, such as a mean of data holding inf (#8425).
    """
    if reference_mean == 0:
        return None
    percent = float(mean_difference / abs(reference_mean) * 100)
    return percent if math.isfinite(percent) else None


def equivalence_band(percent_diff: float) -> str:
    """Position of a percentage against EQUIVALENCE_CRITERION.

    Accepts a finite real percentage (``validate.finite``); NaN, inf, booleans,
    None, complex, text and dates are refused. Returns 'inside' for
    |percent| < 5 %, 'edge' when |percent| is within rel_tol 1e-9 of 5 %, and
    'outside' above it.
    """
    percent = finite("percent_diff", percent_diff)
    result = EQUIVALENCE_CRITERION.evaluate(
        Quantity(Decimal(repr(percent)), "%"), _ZERO_PERCENT)
    if math.isclose(float(result.metric), EQUIVALENCE_PERCENT, rel_tol=1e-9):
        return "edge"
    return "inside" if result.status == "PASS" else "outside"


def holm_adjust(p_values: List[float]) -> List[float]:
    """Holm step-down adjusted p-values; NaN stays NaN and is not counted."""
    p = [float(v) for v in p_values]
    # #5364: NaN marks a missing test; any other p-value must lie in [0, 1].
    for v in p:
        if not np.isnan(v) and not 0.0 <= v <= 1.0:
            raise ValueError(f"p-values must be in [0, 1] or NaN, got {v}")
    finite = [i for i, v in enumerate(p) if not np.isnan(v)]
    m = len(finite)
    adjusted = [float('nan')] * len(p)
    running = 0.0
    for rank, i in enumerate(sorted(finite, key=lambda j: p[j])):
        running = max(running, min(1.0, (m - rank) * p[i]))
        adjusted[i] = running
    return adjusted


def _check_preference(preference: Optional[Dict[str, str]]) -> Dict[str, str]:
    preference = dict(preference or {})
    for metric, direction in preference.items():
        if direction not in PREFERENCES:
            raise ValueError(
                f"Preference for {metric} must be 'higher' or 'lower', got {direction!r}")
    return preference


@dataclass
class GroupComparisonResult:
    """Container for multi-group comparison results"""
    groups: List[str]
    metric: str
    test_statistic: float
    p_value: float
    is_significant: bool
    post_hoc_results: List[ComparisonResult]
    effect_size: Optional[float]  # eta squared; None when nothing varies
    confidence_level: float


class ComparativeAnalysisService:
    """Service for comparative analysis of OrcaFlex results"""
    
    def __init__(self):
        self.logger = logging.getLogger(__name__)
    
    def compare_loading_conditions(
        self,
        results_data: Dict[str, pd.DataFrame],
        metrics: List[str],
        confidence_level: float = 0.95,
        test_type: str = "auto",
        preference: Optional[Dict[str, str]] = None,
    ) -> Dict[str, Any]:
        """
        Compare multiple loading conditions across specified metrics
        
        Args:
            results_data: Dict mapping condition names to result DataFrames
            metrics: List of metric column names to compare
            confidence_level: Statistical significance level
            test_type: Type of statistical test ('parametric', 'non_parametric', 'auto')
            preference: Optional mapping metric -> 'higher' or 'lower' (which
                value is better). Without it no best or worst condition is named.
            
        Returns:
            Comprehensive comparison analysis results
        """
        try:
            confidence_level = finite("confidence_level", confidence_level)
            if not 0 < confidence_level < 1:
                raise ValueError("confidence_level must be between 0 and 1")
            preference = _check_preference(preference)
            if len(results_data) < 2:
                raise ValueError("Need at least 2 loading conditions for comparison")
            
            condition_names = list(results_data.keys())
            comparison_results = {}
            
            for metric in metrics:
                self.logger.info(f"Comparing metric: {metric}")
                
                # Extract metric data for all conditions
                metric_data = {}
                for condition, df in results_data.items():
                    if metric in df.columns:
                        # Remove NaN values
                        clean_data = df[metric].dropna().values
                        if len(clean_data) > 0:
                            metric_data[condition] = clean_data
                
                if len(metric_data) < 2:
                    self.logger.warning(f"Insufficient data for metric {metric}")
                    continue
                
                # Perform pairwise comparisons
                pairwise_results = self._perform_pairwise_comparisons(
                    metric_data, metric, confidence_level, test_type
                )
                
                # Perform group comparison if more than 2 conditions
                group_result = None
                if len(metric_data) > 2:
                    group_result = self._perform_group_comparison(
                        metric_data, metric, confidence_level, test_type
                    )
                
                # Calculate descriptive statistics
                descriptive_stats = self._calculate_descriptive_statistics(metric_data)
                
                # Generate recommendations
                recommendations = self._generate_comparison_recommendations(
                    pairwise_results, group_result, descriptive_stats,
                    preference.get(metric)
                )
                
                comparison_results[metric] = {
                    'pairwise_comparisons': pairwise_results,
                    'group_comparison': group_result,
                    'descriptive_statistics': descriptive_stats,
                    'recommendations': recommendations
                }
            
            return {
                'comparison_results': comparison_results,
                'summary': self._generate_comparison_summary(comparison_results),
                'metadata': {
                    'conditions': condition_names,
                    'metrics': metrics,
                    'confidence_level': confidence_level,
                    'test_type': test_type,
                    'preference': preference,
                    'timestamp': datetime.now().isoformat()
                }
            }
            
        except Exception as e:
            self.logger.error(f"Error in loading condition comparison: {str(e)}")
            raise
    
    def compare_environmental_conditions(
        self,
        environmental_data: Dict[str, Dict[str, float]],
        response_data: Dict[str, pd.DataFrame],
        response_metrics: List[str]
    ) -> Dict[str, Any]:
        """
        Compare responses under different environmental conditions
        
        Args:
            environmental_data: Dict mapping case names to environmental parameters
            response_data: Dict mapping case names to response DataFrames
            response_metrics: List of response metrics to analyze
            
        Returns:
            Environmental sensitivity analysis results
        """
        try:
            if len(environmental_data) != len(response_data):
                raise ValueError("Environmental and response data must have matching cases")
            
            case_names = list(environmental_data.keys())
            sensitivity_results = {}
            
            # Extract environmental parameters
            env_params = set()
            for case_env in environmental_data.values():
                env_params.update(case_env.keys())
            env_params = list(env_params)
            
            # Build environmental matrix; a parameter not given for a case is
            # missing (NaN), never zero (#4958).
            env_matrix = []
            for case in case_names:
                case_env = []
                for param in env_params:
                    value = environmental_data[case].get(param)
                    try:
                        case_env.append(finite(param, value))
                    except (TypeError, ValueError):
                        case_env.append(np.nan)
                env_matrix.append(case_env)
            env_matrix = np.array(env_matrix, dtype=float)
            
            # Analyze each response metric
            for metric in response_metrics:
                # Extract response data
                response_values = []
                valid_cases = []
                
                for case in case_names:
                    if case in response_data and metric in response_data[case].columns:
                        metric_data = response_data[case][metric].dropna()
                        if len(metric_data) > 0:
                            # Use mean response for correlation analysis
                            if any(isinstance(v, (bool, np.bool_)) for v in metric_data):
                                response_values.append(np.nan)
                            else:
                                response_values.append(metric_data.mean())
                            valid_cases.append(case)
                
                if len(response_values) < 3:
                    self.logger.warning(f"Insufficient data for environmental analysis of {metric}")
                    continue
                
                # Filter environmental matrix for valid cases
                valid_indices = [case_names.index(case) for case in valid_cases]
                valid_env_matrix = env_matrix[valid_indices, :]
                response_array = np.array(response_values)
                
                # Calculate correlations between environmental parameters and responses
                correlations = {}
                not_evaluated = {}
                for i, param in enumerate(env_params):
                    column = valid_env_matrix[:, i]
                    present = np.isfinite(column) & np.isfinite(response_array)
                    env_values = column[present]
                    resp_values = response_array[present]

                    if env_values.size < MIN_CORRELATION_PAIRS:
                        not_evaluated[param] = (
                            f"fewer than {MIN_CORRELATION_PAIRS} cases give both "
                            f"{param} and {metric} ({env_values.size} given)")
                        continue
                    if self._is_constant(env_values):
                        not_evaluated[param] = f"{param} is constant over the cases given"
                        continue
                    # A constant response has no defined correlation either.
                    if self._is_constant(resp_values):
                        not_evaluated[param] = f"{metric} is constant over the cases given"
                        continue

                    corr_coef, p_value = stats.pearsonr(env_values, resp_values)
                    correlations[param] = {
                        'correlation': corr_coef,
                        'p_value': p_value,
                        'n_pairs': int(env_values.size),
                        'is_significant': p_value < 0.05,
                        'strength': self._interpret_correlation_strength(abs(corr_coef))
                    }
                
                # Identify most influential parameters
                significant_params = [
                    param for param, result in correlations.items()
                    if result['is_significant']
                ]
                
                # Rank by correlation strength
                ranked_params = sorted(
                    correlations.items(),
                    key=lambda x: abs(x[1]['correlation']),
                    reverse=True
                )
                
                sensitivity_results[metric] = {
                    'correlations': correlations,
                    'not_evaluated': not_evaluated,
                    'significant_parameters': significant_params,
                    'ranked_parameters': [(param, data['correlation']) for param, data in ranked_params],
                    'most_influential': ranked_params[0][0] if ranked_params else None
                }
            
            return {
                'sensitivity_analysis': sensitivity_results,
                'environmental_parameters': env_params,
                'summary': self._generate_environmental_summary(sensitivity_results),
                'recommendations': self._generate_environmental_recommendations(sensitivity_results)
            }
            
        except Exception as e:
            self.logger.error(f"Error in environmental condition comparison: {str(e)}")
            raise
    
    def benchmark_performance(
        self,
        current_data: pd.DataFrame,
        benchmark_data: pd.DataFrame,
        metrics: List[str],
        benchmark_name: str = "Baseline",
        preference: Optional[Dict[str, str]] = None,
    ) -> Dict[str, Any]:
        """
        Benchmark current performance against baseline/reference data
        
        Args:
            current_data: Current analysis results
            benchmark_data: Benchmark/baseline results
            metrics: List of metrics to compare
            benchmark_name: Name of the benchmark case
            preference: Optional mapping metric -> 'higher' or 'lower'. Without
                it a difference is reported as higher or lower, not better or worse.
            
        Returns:
            Performance benchmarking results
        """
        try:
            preference = _check_preference(preference)
            benchmark_results = {}
            
            for metric in metrics:
                if metric not in current_data.columns or metric not in benchmark_data.columns:
                    self.logger.warning(f"Metric {metric} not found in both datasets")
                    continue
                
                current_values = current_data[metric].dropna().values
                benchmark_values = benchmark_data[metric].dropna().values
                
                if len(current_values) == 0 or len(benchmark_values) == 0:
                    continue
                
                # Calculate basic statistics
                current_stats = {
                    'mean': np.mean(current_values),
                    'std': np.std(current_values),
                    'median': np.median(current_values),
                    'max': np.max(current_values),
                    'min': np.min(current_values)
                }
                
                benchmark_stats = {
                    'mean': np.mean(benchmark_values),
                    'std': np.std(benchmark_values),
                    'median': np.median(benchmark_values),
                    'max': np.max(benchmark_values),
                    'min': np.min(benchmark_values)
                }
                
                # Calculate differences
                mean_diff = current_stats['mean'] - benchmark_stats['mean']
                percent_diff = percent_difference(mean_diff, benchmark_stats['mean'])
                
                # Statistical significance test
                stat, p_value = self._two_sample_t_test(current_values, benchmark_values, metric)
                is_significant = p_value < 0.05
                
                # Effect size (Cohen's d, pooled sample SD); None if undefined
                effect_size = cohens_d(current_values, benchmark_values)
                direction = preference.get(metric)
                
                # Performance assessment
                performance_category = self._assess_performance(
                    percent_diff, effect_size, direction)
                
                # Two one-sided pooled t tests at 5%: the entire 90% CI
                # must lie inside the module's band around the observed baseline.
                equivalent = False
                if np.isfinite(p_value) and percent_diff is not None and effect_size is not None:
                    n, m = len(current_values), len(benchmark_values)
                    ss = sum(np.sum((x - x.mean()) ** 2) for x in (current_values, benchmark_values))
                    se = np.sqrt(ss / (n + m - 2) * (1 / n + 1 / m))
                    bound = abs(mean_diff) + stats.t.ppf(0.95, n + m - 2) * se
                    equivalent = equivalence_band(100 * bound / abs(benchmark_stats['mean'])) == "inside"
                if performance_category == "equivalent" and not equivalent:
                    performance_category = "inconclusive"

                benchmark_results[metric] = {
                    'equivalent': equivalent,
                    'current_statistics': current_stats,
                    'benchmark_statistics': benchmark_stats,
                    'mean_difference': mean_diff,
                    'percent_difference': percent_diff,
                    'statistical_test': {
                        'status': 'ok' if np.isfinite(p_value) else 'undefined',
                        'test_statistic': stat,
                        'p_value': p_value,
                        'is_significant': is_significant
                    },
                    'effect_size': effect_size,
                    'preference': direction,
                    'performance_category': performance_category,
                    'interpretation': self._interpret_benchmark_result(
                        percent_diff, effect_size, is_significant, direction, equivalent
                    )
                }
            
            return {
                'benchmark_results': benchmark_results,
                'overall_assessment': self._generate_overall_benchmark_assessment(benchmark_results),
                'benchmark_name': benchmark_name,
                'timestamp': datetime.now().isoformat()
            }
            
        except Exception as e:
            self.logger.error(f"Error in performance benchmarking: {str(e)}")
            raise
    
    def _perform_pairwise_comparisons(
        self,
        data: Dict[str, np.ndarray],
        metric: str,
        confidence_level: float,
        test_type: str
    ) -> List[ComparisonResult]:
        """Perform pairwise statistical comparisons"""
        results = []
        condition_pairs = list(itertools.combinations(data.keys(), 2))
        
        for case1, case2 in condition_pairs:
            data1 = data[case1]
            data2 = data[case2]
            
            # Choose appropriate test
            if test_type == "auto":
                # Use normality tests to decide
                # (constant data has no spread to test; scipy also reports p=1 for it)
                use_parametric = all(
                    self._is_constant(d) or stats.shapiro(d[:5000])[1] > 0.05
                    for d in (data1, data2)
                )
            else:
                use_parametric = test_type == "parametric"
            
            if use_parametric:
                # t-test
                stat, p_value = self._two_sample_t_test(data1, data2, metric)
                test_name = "t-test"
            else:
                # Mann-Whitney U test
                stat, p_value = mannwhitneyu(data1, data2, alternative='two-sided')
                test_name = "Mann-Whitney U"
            
            # Effect size: magnitude of Cohen's d (pooled sample SD)
            mean1, mean2 = np.mean(data1), np.mean(data2)
            d = cohens_d(data1, data2)
            effect_size = abs(d) if d is not None else None
            
            # Calculate differences
            mean_diff = mean1 - mean2
            percent_diff = percent_difference(mean_diff, mean2)
            
            results.append(ComparisonResult(
                case_1=case1,
                case_2=case2,
                metric=metric,
                test_statistic=stat,
                p_value=p_value,
                effect_size=effect_size,
                is_significant=False,
                confidence_level=confidence_level,
                mean_difference=mean_diff,
                percent_difference=percent_diff,
                recommendation=""
            ))

        # Holm correction over the family of pairwise tests (#4958)
        alpha = 1 - confidence_level
        for result, p_adj in zip(results, holm_adjust([r.p_value for r in results])):
            result.p_value_adjusted = p_adj
            result.is_significant = bool(p_adj < alpha)
            result.recommendation = self._generate_pairwise_recommendation(
                result.case_1, result.case_2, result.mean_difference,
                result.percent_difference, result.effect_size, result.is_significant
            )
        
        return results
    
    def _perform_group_comparison(
        self,
        data: Dict[str, np.ndarray],
        metric: str,
        confidence_level: float,
        test_type: str
    ) -> GroupComparisonResult:
        """Perform multi-group comparison"""
        groups = list(data.keys())
        values = [np.asarray(group_data) for group_data in data.values()]

        # Choose appropriate test
        if test_type == "auto":
            # Simple heuristic: use Kruskal-Wallis for robustness
            use_parametric = False
        else:
            use_parametric = test_type == "parametric"

        # Constant input makes the usual test statistics undefined; resolve
        # those cases analytically instead of letting scipy warn or raise.
        if use_parametric and sum(map(len, values)) <= len(values):
            degenerate = (np.nan, np.nan)
        else:
            degenerate = self._constant_input_statistic(values, use_parametric, metric)

        if degenerate is not None:
            stat, p_value = degenerate
        elif use_parametric:
            # One-way ANOVA
            stat, p_value = stats.f_oneway(*values)
        else:
            # Kruskal-Wallis test
            stat, p_value = kruskal(*values)

        is_significant = p_value < (1 - confidence_level)
        
        # Eta squared, 1 - SS_within / SS_total; undefined when nothing varies
        pooled = np.concatenate(values)
        ss_total = 0 if self._is_constant(pooled) else np.sum((pooled - np.mean(pooled)) ** 2)
        ss_within = sum(np.sum((g - np.mean(g)) ** 2) for g in values)
        effect_size = float(1 - ss_within / ss_total) if ss_total > 0 else None
        
        # Post-hoc analysis if significant
        post_hoc_results = []
        if is_significant:
            post_hoc_results = self._perform_pairwise_comparisons(
                data, metric, confidence_level, test_type
            )
        
        return GroupComparisonResult(
            groups=groups,
            metric=metric,
            test_statistic=stat,
            p_value=p_value,
            is_significant=is_significant,
            post_hoc_results=post_hoc_results,
            effect_size=effect_size,
            confidence_level=confidence_level
        )

    def _constant_input_statistic(
        self,
        values: List[np.ndarray],
        use_parametric: bool,
        metric: str
    ) -> Optional[Tuple[float, float]]:
        """
        Resolve group-comparison statistics for constant (zero-variance) input.

        The one-way ANOVA F ratio is MS_between / MS_within. When every group is
        constant the within-group mean square is exactly zero, so the ratio is
        either 0/0 or x/0 and ``scipy.stats.f_oneway`` cannot compute it: it
        emits a ``ConstantInputWarning`` and substitutes nan/inf after the fact.
        ``scipy.stats.kruskal`` is worse - it raises
        ``ValueError("All numbers are identical in kruskal")`` when the pooled
        sample has no variance, which is the default ("auto") code path here.

        Rather than relying on those side effects, the degenerate cases are
        decided here:

        * Pooled variance is zero (every observation in every group is the same
          value): there is no between-group and no within-group variation, the
          statistic is genuinely undefined, and there is zero evidence of any
          difference. Reported as ``(nan, nan)`` -> not significant.
        * Every group is constant but the constants differ, parametric test:
          within-group variance is zero while between-group variance is not, so
          the F ratio diverges. Reported as ``(inf, 0.0)``, which is the same
          convention ``f_oneway`` itself documents for this case.
        * Every group is constant but the constants differ, non-parametric test:
          Kruskal-Wallis is rank based and handles this perfectly well, so no
          substitution is made.

        Returns:
            ``(test_statistic, p_value)`` for a degenerate case, or None when
            the data is not degenerate and the normal test should be run.
        """
        if not values or any(group_data.size == 0 for group_data in values):
            return None

        all_groups_constant = all(
            self._is_constant(group_data) for group_data in values
        )
        if not all_groups_constant:
            return None

        pooled = np.concatenate(values)
        if bool(np.all(pooled == pooled.flat[0])):
            self.logger.warning(
                f"All groups for metric '{metric}' contain the identical constant "
                f"value {pooled.flat[0]}; the group comparison statistic is "
                "undefined (no between-group or within-group variance)"
            )
            return float('nan'), float('nan')

        if use_parametric:
            self.logger.warning(
                f"Every group for metric '{metric}' is constant with differing "
                "values; within-group variance is zero so the test statistic is "
                "infinite"
            )
            return float('inf'), 0.0

        return None

    @staticmethod
    def _is_constant(values: np.ndarray) -> bool:
        """Whether every observation in a non-empty sample is the same value."""
        values = np.asarray(values)
        return values.size > 0 and bool(np.all(values == values.flat[0]))

    def _two_sample_t_test(
        self, data1: np.ndarray, data2: np.ndarray, metric: str
    ) -> Tuple[float, float]:
        """Pooled two-sample t-test that resolves constant samples analytically.

        Two constant samples follow ``_constant_input_statistic``, with the sign
        of the mean difference on an infinite statistic. One constant sample has
        exactly zero variance, so the usual formula still applies. Two single
        observations leave no degrees of freedom and are undefined.
        """
        samples = [np.asarray(data1), np.asarray(data2)]
        constant = [self._is_constant(sample) for sample in samples]
        if not any(constant):
            return stats.ttest_ind(*samples)
        if sum(sample.size for sample in samples) < 3:
            return float('nan'), float('nan')
        means = [np.mean(sample) for sample in samples]
        if all(constant):
            stat, p_value = self._constant_input_statistic(samples, True, metric)
            return (-stat if means[0] < means[1] else stat), p_value
        stds = [0.0 if c else np.std(s, ddof=1) for s, c in zip(samples, constant)]
        return stats.ttest_ind_from_stats(
            means[0], stds[0], samples[0].size, means[1], stds[1], samples[1].size
        )

    def _calculate_descriptive_statistics(
        self,
        data: Dict[str, np.ndarray]
    ) -> Dict[str, Dict[str, float]]:
        """Calculate descriptive statistics for each group"""
        stats_dict = {}
        
        for group_name, group_data in data.items():
            constant = self._is_constant(group_data)
            stats_dict[group_name] = {
                'count': len(group_data),
                'mean': np.mean(group_data),
                'median': np.median(group_data),
                'std': np.std(group_data, ddof=1) if len(group_data) > 1 else np.nan,
                'variance': np.var(group_data, ddof=1) if len(group_data) > 1 else np.nan,
                'min': np.min(group_data),
                'max': np.max(group_data),
                'q25': np.percentile(group_data, 25),
                'q75': np.percentile(group_data, 75),
                # Undefined for constant data: both divide by the variance.
                'skewness': float('nan') if constant else stats.skew(group_data),
                'kurtosis': float('nan') if constant else stats.kurtosis(group_data)
            }
        
        return stats_dict
    
    def _interpret_correlation_strength(self, correlation: float) -> str:
        """Interpret correlation coefficient strength"""
        abs_corr = abs(correlation)
        if abs_corr >= 0.7:
            return "strong"
        elif abs_corr >= 0.5:
            return "moderate"
        elif abs_corr >= 0.3:
            return "weak"
        else:
            return "very_weak"
    
    def _assess_performance(
        self, percent_diff: Optional[float], effect_size: Optional[float],
        preference: Optional[str] = None,
    ) -> str:
        """Assess performance category based on differences.

        ``preference`` ('higher' or 'lower') says which direction is better.
        Without it the category names the direction only ('higher', 'lower',
        'significantly_higher', 'significantly_lower'). An undefined effect
        size counts as no effect. Without a percentage (zero reference mean)
        the category is 'not_evaluated'.
        """
        if percent_diff is None:
            return "not_evaluated"
        es = abs(effect_size) if effect_size is not None else 0.0
        if preference is None:
            up, down = "higher", "lower"
        elif preference == "higher":
            up, down = "better", "worse"
        else:
            up, down = "worse", "better"
        band = equivalence_band(percent_diff)
        if band == "inside" and es < 0.2:
            return "equivalent"
        elif percent_diff > 10 and es > 0.5:
            return f"significantly_{up}"
        elif percent_diff < -10 and es > 0.5:
            return f"significantly_{down}"
        elif band == "outside":
            return up if percent_diff > 0 else down
        else:
            return "similar"
    
    def _generate_pairwise_recommendation(
        self,
        case1: str,
        case2: str,
        mean_diff: float,
        percent_diff: float,
        effect_size: float,
        is_significant: bool
    ) -> str:
        """Generate recommendation based on pairwise comparison"""
        if not is_significant:
            return f"No statistically significant difference between {case1} and {case2}"
        
        direction = "higher" if mean_diff > 0 else "lower"
        if effect_size is None:
            magnitude = "undetermined-size"
        else:
            magnitude = "large" if abs(effect_size) > 0.8 else "moderate" if abs(effect_size) > 0.5 else "small"
        
        size = NO_PERCENTAGE if percent_diff is None else f"{percent_diff:.1f}% difference"
        return f"{case1} shows {magnitude} {direction} values than {case2} ({size})"
    
    def _generate_comparison_recommendations(
        self,
        pairwise_results: List[ComparisonResult],
        group_result: Optional[GroupComparisonResult],
        descriptive_stats: Dict[str, Dict[str, float]],
        preference: Optional[str] = None,
    ) -> List[str]:
        """Generate overall comparison recommendations"""
        recommendations = []
        
        # Count significant comparisons
        significant_pairs = [r for r in pairwise_results if r.is_significant]
        
        if len(significant_pairs) == 0:
            recommendations.append("No significant differences found between loading conditions")
        else:
            recommendations.append(f"Found {len(significant_pairs)} significant pairwise differences")
            
            # Best and worst only when the caller says which direction is better
            means = {name: stats['mean'] for name, stats in descriptive_stats.items()}
            if preference is None:
                recommendations.append(f"Best and worst condition {NO_DIRECTION}")
            else:
                highest = max(means, key=means.get)
                lowest = min(means, key=means.get)
                best, worst = (highest, lowest) if preference == "higher" else (lowest, highest)
                recommendations.append(f"Best performing condition: {best}")
                recommendations.append(f"Worst performing condition: {worst}")
        
        if group_result and group_result.is_significant:
            recommendations.append("Overall group differences are statistically significant")
        
        return recommendations
    
    def _generate_comparison_summary(self, comparison_results: Dict[str, Any]) -> Dict[str, Any]:
        """Generate summary of all comparisons"""
        summary = {
            'total_metrics': len(comparison_results),
            'metrics_with_significant_differences': 0,
            'most_variable_metric': None,
            'least_variable_metric': None
        }
        
        metric_variabilities = {}
        
        for metric, results in comparison_results.items():
            # Count significant differences
            pairwise = results.get('pairwise_comparisons', [])
            significant_count = sum(1 for r in pairwise if r.is_significant)
            
            if significant_count > 0:
                summary['metrics_with_significant_differences'] += 1
            
            # Calculate variability (average effect size)
            sizes = [r.effect_size for r in pairwise if r.effect_size is not None]
            if sizes:
                metric_variabilities[metric] = np.mean(sizes)
        
        if metric_variabilities:
            summary['most_variable_metric'] = max(metric_variabilities, key=metric_variabilities.get)
            summary['least_variable_metric'] = min(metric_variabilities, key=metric_variabilities.get)
        
        return summary
    
    def _generate_environmental_summary(self, sensitivity_results: Dict[str, Any]) -> Dict[str, Any]:
        """Generate summary of environmental sensitivity analysis"""
        summary = {
            'total_metrics': len(sensitivity_results),
            'metrics_with_significant_correlations': 0,
            'most_sensitive_metric': None,
            'least_sensitive_metric': None
        }
        
        metric_sensitivities = {}
        
        for metric, results in sensitivity_results.items():
            correlations = results.get('correlations', {})
            significant_params = results.get('significant_parameters', [])
            
            if significant_params:
                summary['metrics_with_significant_correlations'] += 1
            
            # Calculate overall sensitivity (max absolute correlation)
            if correlations:
                max_correlation = max(abs(data['correlation']) for data in correlations.values())
                metric_sensitivities[metric] = max_correlation
        
        if metric_sensitivities:
            summary['most_sensitive_metric'] = max(metric_sensitivities, key=metric_sensitivities.get)
            summary['least_sensitive_metric'] = min(metric_sensitivities, key=metric_sensitivities.get)
        
        return summary
    
    def _generate_environmental_recommendations(self, sensitivity_results: Dict[str, Any]) -> List[str]:
        """Generate environmental analysis recommendations"""
        recommendations = []
        
        # Find most influential parameters across all metrics
        all_correlations = {}
        for metric, results in sensitivity_results.items():
            correlations = results.get('correlations', {})
            for param, data in correlations.items():
                if param not in all_correlations:
                    all_correlations[param] = []
                all_correlations[param].append(abs(data['correlation']))
        
        # Calculate average influence
        param_influences = {
            param: np.mean(correlations) 
            for param, correlations in all_correlations.items()
        }
        
        if param_influences:
            most_influential = max(param_influences, key=param_influences.get)
            recommendations.append(f"Most influential environmental parameter: {most_influential}")
            
            # Recommend focusing on top parameters
            top_params = sorted(param_influences.items(), key=lambda x: x[1], reverse=True)[:3]
            top_param_names = [param for param, _ in top_params]
            recommendations.append(f"Focus monitoring on: {', '.join(top_param_names)}")
        
        return recommendations
    
    def _interpret_benchmark_result(
        self,
        percent_diff: float,
        effect_size: Optional[float],
        is_significant: bool,
        preference: Optional[str] = None,
        equivalent: bool = False,
    ) -> str:
        """Interpret benchmark comparison result.

        Better/worse is stated only with a ``preference`` ('higher'/'lower');
        otherwise the result says higher or lower than the benchmark.
        """
        if equivalent:
            return "The 90% confidence interval lies within the 5% benchmark band"
        if not is_significant:
            return "Inconclusive comparison. Equivalence is not established."
        
        if percent_diff is None:
            return f"Statistically different from benchmark; {NO_PERCENTAGE}"
        
        if equivalence_band(percent_diff) == "inside":
            return "Minor difference from benchmark (within 5%)"
        
        higher = percent_diff > 0
        if preference is None:
            direction = "higher than" if higher else "lower than"
        else:
            direction = "better than" if higher == (preference == "higher") else "worse than"
        if effect_size is None:
            magnitude = "measurably"
        else:
            magnitude = "substantially" if abs(effect_size) > 0.8 else "moderately" if abs(effect_size) > 0.5 else "slightly"
        
        text = f"Performance is {magnitude} {direction} benchmark ({percent_diff:.1f}% difference)"
        if preference is None:
            text += f"; better or worse {NO_DIRECTION}"
        return text
    
    def _generate_overall_benchmark_assessment(self, benchmark_results: Dict[str, Any]) -> Dict[str, Any]:
        """Generate overall benchmark assessment"""
        total_metrics = len(benchmark_results)
        better_count = 0
        worse_count = 0
        equivalent_count = 0
        inconclusive_count = 0
        
        significant_improvements = []
        significant_degradations = []
        no_direction = []
        no_percentage = []
        
        for metric, results in benchmark_results.items():
            percent_diff = results['percent_difference']
            is_significant = results['statistical_test']['is_significant']
            preference = results.get('preference')
            
            if results.get('equivalent'):
                equivalent_count += 1
            elif is_significant and percent_diff is None:
                no_percentage.append(metric)
            elif is_significant and equivalence_band(percent_diff) == "outside":
                if preference is None:
                    no_direction.append(metric)
                elif (percent_diff > 0) == (preference == "higher"):
                    better_count += 1
                    significant_improvements.append(metric)
                else:
                    worse_count += 1
                    significant_degradations.append(metric)
            else:
                inconclusive_count += 1
        
        # Overall assessment: a metric that differs without a stated direction
        # cannot be counted as better or worse.
        if no_direction or no_percentage or inconclusive_count:
            overall = "not evaluated"
        elif better_count > worse_count:
            overall = "improved"
        elif worse_count > better_count:
            overall = "degraded"
        else:
            overall = "mixed"
        
        return {
            'overall_assessment': overall,
            'total_metrics': total_metrics,
            'better_metrics': better_count,
            'worse_metrics': worse_count,
            'equivalent_metrics': equivalent_count,
            'inconclusive_metrics': inconclusive_count,
            'significant_improvements': significant_improvements,
            'significant_degradations': significant_degradations,
            'differing_metrics_without_direction': no_direction,
            'differing_metrics_without_percentage': no_percentage
        }