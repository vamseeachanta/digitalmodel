"""
Statistical Analysis Service for OrcaFlex Results Dashboard

Provides comprehensive statistical analysis capabilities including:
- Correlation analysis
- Regression analysis
- Confidence intervals
- Trend analysis
- Distribution analysis
"""

from functools import lru_cache

import numpy as np
import pandas as pd
from scipy import stats
from scipy.stats import pearsonr, spearmanr

from digitalmodel.common.validate import finite_values
from sklearn.linear_model import LinearRegression
from sklearn.preprocessing import StandardScaler
from sklearn.metrics import r2_score
from typing import Dict, List, Tuple, Optional, Any
import logging
from dataclasses import dataclass
from enum import Enum

logger = logging.getLogger(__name__)


def _confidence(confidence_level):
    try:
        confidence_level = float(confidence_level)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(
            "confidence_level must be finite and between 0 and 1"
        ) from exc
    if not np.isfinite(confidence_level) or not 0 < confidence_level < 1:
        raise ValueError("confidence_level must be finite and between 0 and 1")
    return confidence_level


def _direction(slope, positive="increasing", negative="decreasing"):
    if slope == 0:
        return "flat"
    return positive if slope > 0 else negative


@lru_cache(maxsize=8)
def _normal_null(n, test):
    """Simulate the location-scale invariant null, refitting each normal sample.

    Batch the draws to bound memory. A local seed makes the Monte Carlo
    tail reproducible without changing the caller's random sequence.
    """
    rng = np.random.default_rng(42)
    draws = min(99999, max(999, 2_000_000 // n))
    batch = max(1, 200_000 // n)
    null = np.empty(draws)
    for start in range(0, draws, batch):
        part = null[start:start + batch]
        x = rng.standard_normal((len(part), n))
        if test == "kstest":
            x -= x.mean(axis=1, keepdims=True)
            x /= x.std(axis=1, ddof=1, keepdims=True)
            # Two-sided KS distance at both sides of each empirical jump.
            cdf = stats.norm.cdf(np.sort(x, axis=1))
            gap = cdf - np.arange(n) / n
            part[:] = np.maximum(gap.max(axis=1), 1 / n - gap.min(axis=1))
        else:
            part[:] = stats.jarque_bera(x, axis=1).statistic
    return null


def _normal_tail(n, test, observed):
    null = _normal_null(n, test)
    return (1 + np.count_nonzero(null >= observed)) / (len(null) + 1)


class AnalysisType(Enum):
    CORRELATION = "correlation"
    REGRESSION = "regression"
    TREND = "trend"
    DISTRIBUTION = "distribution"
    CONFIDENCE_INTERVAL = "confidence_interval"


@dataclass
class StatisticalResult:
    """Container for statistical analysis results"""
    analysis_type: str
    value: float
    p_value: Optional[float] = None
    confidence_interval: Optional[Tuple[float, float]] = None
    r_squared: Optional[float] = None
    std_error: Optional[float] = None
    metadata: Optional[Dict[str, Any]] = None


@dataclass
class RegressionResult:
    """Regression coefficients and inference on the retained observation pairs.

    ``std_error`` is the residual standard deviation, sqrt(SSE/(n-2)),
    rather than the standard error of the slope. Coefficient intervals use
    their respective standard errors and Student's t with n-2 degrees of
    freedom (NIST/SEMATECH e-Handbook, 2012, section 4.4.3.1).
    """
    slope: float
    intercept: float
    r_squared: float
    p_value: float
    std_error: float
    confidence_intervals: Dict[str, Tuple[float, float]]
    predicted_values: np.ndarray
    residuals: np.ndarray


class StatisticalAnalysisService:
    """Service for performing statistical analysis on OrcaFlex results"""
    
    def __init__(self):
        self.logger = logging.getLogger(__name__)
    
    def calculate_correlation_matrix(
        self,
        data: pd.DataFrame,
        method: str = 'pearson',
        confidence_level: float = 0.95
    ) -> Dict[str, Any]:
        """
        Calculate correlation matrix with statistical significance
        
        Args:
            data: DataFrame with numerical columns
            method: 'pearson' or 'spearman'
            confidence_level: Confidence level for significance testing
            
        Returns:
            Dict containing correlation matrix, p-values, significance flags,
            reason_matrix and n_matrix. Each cell uses the rows where both
            columns are present (NaN is missing), counted in n_matrix;
            n_samples is the number of rows supplied. Fewer than three such
            rows make the cell undefined (insufficient_observations), so an
            all-NaN column has no defined cell, its diagonal included.
            Otherwise, a column constant on those rows gives constant_left,
            constant_right or both_constant. Undefined cells have None
            coefficients/p-values and False significance; defined cells have
            None reasons. Infinite, complex and masked values are refused.
        """
        try:
            # Validate input
            confidence_level = _confidence(confidence_level)
            if not isinstance(method, str) or method.lower() not in ("pearson", "spearman"):
                raise ValueError("method must be pearson or spearman")
            method = method.lower()
            if data.empty:
                raise ValueError("Input data is empty")
            
            # Accepted: real numeric columns, NumPy integers and floats
            # included; a NaN marks a missing observation. Each column's
            # present values go through finite_values, which refuses complex,
            # infinite and masked entries before any float cast (#9060 r4).
            numeric_data = data.select_dtypes(include=[np.number])
            if numeric_data.empty:
                raise ValueError("No numeric columns found in data")
            n_samples = len(numeric_data)
            columns = numeric_data.columns.tolist()
            checked, present = {}, []
            for col in columns:
                series = numeric_data[col]
                mask = series.notna().to_numpy()
                values = np.full(n_samples, np.nan)
                values[mask] = finite_values(str(col), series[mask].to_numpy())
                checked[col] = pd.Series(values, index=series.index, name=col)
                present.append(mask)

            shape = (len(columns), len(columns))
            correlation_matrix = np.full(shape, None, dtype=object)
            p_value_matrix = np.full(shape, None, dtype=object)
            significance_matrix = np.zeros(shape, dtype=bool)
            reason_matrix = np.full(shape, None, dtype=object)
            n_matrix = np.zeros(shape, dtype=int)

            # Each cell uses the rows where both columns are present
            # (pairwise deletion); exact constants on those rows are
            # detected without a scale-dependent tolerance.
            for i in range(len(columns)):
                for j in range(len(columns)):
                    pair = present[i] & present[j]
                    a, b = checked[columns[i]][pair], checked[columns[j]][pair]
                    n = int(pair.sum())
                    n_matrix[i, j] = n
                    reason = None
                    if n < 3:
                        reason = 'insufficient_observations'
                    else:
                        const_a, const_b = bool(np.all(a == a.iloc[0])), bool(np.all(b == b.iloc[0]))
                        if const_a and const_b:
                            reason = 'both_constant'
                        elif const_a:
                            reason = 'constant_left'
                        elif const_b:
                            reason = 'constant_right'
                    if reason is not None:
                        reason_matrix[i, j] = reason
                        continue
                    if i == j:
                        correlation_matrix[i, j] = 1.0
                        p_value_matrix[i, j] = 0.0
                        significance_matrix[i, j] = True
                    else:
                        if method == 'pearson':
                            corr, p_val = pearsonr(a, b)
                        else:
                            corr, p_val = spearmanr(a, b)
                            if n <= 8 and np.isfinite(corr):
                                # With fixed ranks the denominator is invariant.
                                # Count both tails, including tied permutations.
                                x = stats.rankdata(a)
                                y = stats.rankdata(b)
                                y -= y.mean()
                                p_val = stats.permutation_test(
                                    (x,), lambda v, axis: np.abs(np.sum(v * y, axis=axis)),
                                    permutation_type="pairings", n_resamples=np.inf,
                                    alternative="greater",
                                ).pvalue

                        correlation_matrix[i, j] = float(corr)
                        p_value_matrix[i, j] = float(p_val)
                        significance_matrix[i, j] = p_val < (1 - confidence_level)

            return {
                'correlation_matrix': correlation_matrix.tolist(),
                'p_value_matrix': p_value_matrix.tolist(),
                'significance_matrix': significance_matrix.tolist(),
                'reason_matrix': reason_matrix.tolist(),
                'n_matrix': n_matrix.tolist(),
                'column_names': columns,
                'method': method,
                'n_samples': n_samples,
                'confidence_level': confidence_level
            }
            
        except Exception as e:
            self.logger.error(f"Error calculating correlation matrix: {str(e)}")
            raise
    
    def perform_linear_regression(
        self,
        x_data: np.ndarray,
        y_data: np.ndarray,
        confidence_level: float = 0.95
    ) -> RegressionResult:
        """
        Perform simple linear regression with two-sided Student intervals.
        
        Mathematical formula: y = mx + b
        Correlation coefficient: r = Σ(xi - x̄)(yi - ȳ) / √[Σ(xi - x̄)²Σ(yi - ȳ)²]
        
        Args:
            x_data: Independent variable data
            y_data: Dependent variable data
            confidence_level: Confidence probability, convertible to float
            
        Returns:
            RegressionResult for the pairs retained after NaN removal.
            Exactly zero residual variance gives collapsed coefficient
            intervals. The slope p-value is zero for a nonzero slope in that
            limit, and NaN for a zero slope (the statistic is then 0/0).
            Constant retained responses give NaN for p_value and r_squared,
            independently of floating-point fitting residuals. Intervals are
            for coefficients only; mean-response and prediction intervals
            are not returned.

        Raises:
            ValueError: Inputs are not observation vectors of equal length,
                fewer than three valid pairs remain, retained values are not
                finite, the predictor is constant, or confidence_level is
                not convertible to a finite float strictly between zero and one.

        Notes:
            Inference assumes independent, normally distributed errors with
            constant variance. A perfect synthetic fit does not establish
            zero uncertainty in measured data. See docs/regression-uncertainty.md
            for equations, sources and a worked example.
        """
        try:
            # Accepted: real numbers, NumPy integers and floats included; a
            # float NaN marks a missing observation and drops its pair.
            # Complex, boolean, time, text, None and masked entries are
            # refused by finite_values before any float cast (#9060 r3).
            raws = []
            for name, values in (("x_data", x_data), ("y_data", y_data)):
                if np.ma.isMaskedArray(values) or np.iscomplexobj(values):
                    values = finite_values(name, values)
                if hasattr(values, "dtype"):
                    raw = np.asarray(values)
                else:
                    raw = np.asarray(values, dtype=object)
                if raw.ndim != 1:
                    raise ValueError("X and Y data must be one-dimensional")
                if raw.dtype.kind == "f":
                    missing = np.isnan(raw)
                elif raw.dtype == object:
                    missing = np.array([isinstance(c, (float, np.floating)) and np.isnan(c)
                                        for c in raw], dtype=bool)
                else:
                    missing = np.zeros(raw.shape, dtype=bool)
                raws.append((name, raw, missing))
            (_, x_raw, x_missing), (_, y_raw, y_missing) = raws

            if len(x_raw) != len(y_raw):
                raise ValueError("X and Y data must have the same length")

            # Student quantile domain: NIST e-Handbook (2012), section 1.3.6.7.2.
            confidence_level = _confidence(confidence_level)

            # Remove pairs with a missing value, then check what remains.
            valid_indices = ~(x_missing | y_missing)
            x_clean = finite_values("x_data", x_raw[valid_indices])
            y_clean = finite_values("y_data", y_raw[valid_indices])

            # NIST section 4.4.3.1: n-p > 0, with p=2 fitted coefficients.
            n = len(x_clean)
            if n < 3:
                raise ValueError("Need at least 3 valid data points for regression")
            if not (np.isfinite(x_clean).all() and np.isfinite(y_clean).all()):
                raise ValueError("Retained X and Y data must be finite")
            # SciPy 1.16.2 (2025), stats.linregress: identical x is not identifiable.
            # https://github.com/scipy/scipy/blob/v1.16.2/scipy/stats/_stats_py.py
            if np.all(x_clean == x_clean[0]):
                raise ValueError("X data must contain at least two distinct values")

            constant_response = np.all(y_clean == y_clean[0])

            # Perform regression
            model = LinearRegression()
            X_reshaped = x_clean.reshape(-1, 1)
            model.fit(X_reshaped, y_clean)
            
            slope = model.coef_[0]
            intercept = model.intercept_
            y_pred = model.predict(X_reshaped)
            r_squared = np.nan if constant_response else r2_score(y_clean, y_pred)
            
            # Calculate statistics
            residuals = y_clean - y_pred
            # NIST/SEMATECH e-Handbook (2012), section 4.4.3.1:
            # residual variance = SSE/(n-p), p=2 (slope and intercept).
            # https://www.itl.nist.gov/div898/handbook/pmd/section4/pmd431.htm
            mse = np.sum(residuals ** 2) / (n - 2)
            std_error = np.sqrt(mse)
            
            # Calculate t-statistic and p-value
            x_mean = np.mean(x_clean)
            ss_xx = np.sum((x_clean - x_mean) ** 2)
            slope_se = std_error / np.sqrt(ss_xx)
            if constant_response:
                p_value = np.nan
            elif slope_se == 0:
                # SSE=0: the Student tail limit is zero for a nonzero slope;
                # the zero-slope statistic is 0/0, so inference is undefined.
                p_value = 0.0 if slope != 0 else np.nan
            else:
                t_stat = slope / slope_se
                # SciPy 1.16.2 (2025), _stats_py._get_pvalue: two-sided sf
                # avoids cancellation in 1-cdf for small tail probabilities.
                p_value = 2 * stats.t.sf(abs(t_stat), n - 2)

            # Calculate confidence intervals
            alpha = 1 - confidence_level
            t_critical = stats.t.isf(alpha/2, n - 2)
            
            slope_ci = (
                slope - t_critical * slope_se,
                slope + t_critical * slope_se
            )
            
            intercept_se = std_error * np.sqrt(1/n + x_mean**2/ss_xx)
            intercept_ci = (
                intercept - t_critical * intercept_se,
                intercept + t_critical * intercept_se
            )
            
            return RegressionResult(
                slope=slope,
                intercept=intercept,
                r_squared=r_squared,
                p_value=p_value,
                std_error=std_error,
                confidence_intervals={
                    'slope': slope_ci,
                    'intercept': intercept_ci
                },
                predicted_values=y_pred,
                residuals=residuals
            )
            
        except Exception as e:
            self.logger.error(f"Error performing linear regression: {str(e)}")
            raise
    
    def calculate_confidence_interval(
        self,
        data: np.ndarray,
        confidence_level: float = 0.95
    ) -> Dict[str, Any]:
        """
        Calculate confidence interval for mean
        
        Mathematical formula: CI = x̄ ± t(s/√n), Student t with n - 1 degrees
        of freedom, because the population deviation is unknown at any n.
        
        Args:
            data: Numerical data array
            confidence_level: Confidence level (default 0.95)
            
        Returns:
            Dict with confidence interval bounds and statistics
        """
        try:
            # Remove NaN values
            confidence_level = _confidence(confidence_level)
            # Accepted: real numbers; NaN in a float array marks a missing
            # value and is dropped. Complex, boolean, time, text, None and
            # masked entries are refused by finite_values (#9060 r2).
            # A list is read cell by cell so a boolean or time cell is not
            # hidden by the float cast; only float NaN cells are dropped.
            if np.ma.isMaskedArray(data):
                data = finite_values("data", data)
            if hasattr(data, "dtype"):
                raw = np.asarray(data).ravel()
            else:
                raw = np.asarray(data, dtype=object).ravel()
            if raw.dtype.kind == "f":
                raw = raw[~np.isnan(raw)]
            elif raw.dtype == object:
                raw = raw[[not (isinstance(c, (float, np.floating)) and np.isnan(c))
                           for c in raw]]
            clean_data = finite_values("data", raw)
            
            if len(clean_data) == 0:
                raise ValueError("No valid data points found")
            
            n = len(clean_data)
            if n < 2:
                raise ValueError("A confidence interval needs at least 2 data points")
            mean = np.mean(clean_data)
            std_dev = np.std(clean_data, ddof=1)  # Sample standard deviation
            std_error = std_dev / np.sqrt(n)
            
            alpha = 1 - confidence_level
            t_critical = stats.t.ppf(1 - alpha/2, n - 1)
            margin_error = t_critical * std_error
            
            lower_bound = mean - margin_error
            upper_bound = mean + margin_error
            
            return {
                'mean': mean,
                'std_dev': std_dev,
                'std_error': std_error,
                'confidence_level': confidence_level,
                'lower_bound': lower_bound,
                'upper_bound': upper_bound,
                'margin_error': margin_error,
                'n_samples': n
            }
            
        except Exception as e:
            self.logger.error(f"Error calculating confidence interval: {str(e)}")
            raise
    
    def perform_trend_analysis(
        self,
        time_series_data: pd.DataFrame,
        time_column: str,
        value_column: str,
        trend_method: str = 'linear'
    ) -> Dict[str, Any]:
        """
        Perform trend analysis on time series data
        
        Args:
            time_series_data: DataFrame with time and value columns
            time_column: Name of time column
            value_column: Name of value column
            trend_method: 'linear', 'polynomial', or 'moving_average'
            
        Returns:
            Dict with trend analysis results. ``time_unit`` is ``'s'`` for
            datetime and timedelta timestamps, whose slope is per second
            whatever their stored resolution (a datetime intercept is at the
            earliest timestamp), and None for numeric ones,
            whose slope is per unit of the timestamp as given.
        """
        try:
            # Validate input
            if time_column not in time_series_data.columns:
                raise ValueError(f"Time column '{time_column}' not found")
            
            if value_column not in time_series_data.columns:
                raise ValueError(f"Value column '{value_column}' not found")
            
            # Clean data
            clean_data = time_series_data.dropna(subset=[time_column, value_column])
            if len(clean_data) < 3:
                raise ValueError("Need at least 3 data points for trend analysis")

            # Timestamps: datetime or timedelta, converted to seconds
            # whatever their stored resolution, so the slope is per second
            # (#9060 r4). Datetimes are measured from the earliest one, an
            # exact integer difference, so steps finer than a microsecond are
            # not lost to rounding of seconds since 1970; or
            # real numbers, numeric text included ("10" is 10), with the slope
            # per their own unit. They are converted before the chronological
            # sort, so "10" follows "9" (#9060 r3). Booleans and malformed
            # text are refused.
            times = clean_data[time_column]
            one_second = pd.Timedelta(seconds=1)
            time_unit = None
            if pd.api.types.is_datetime64_any_dtype(times):
                time_numeric = (times - times.min()) / one_second
                time_unit = 's'
            elif pd.api.types.is_timedelta64_dtype(times):
                time_numeric = times / one_second
                time_unit = 's'
            else:
                if pd.api.types.is_bool_dtype(times) or any(
                        isinstance(t, (bool, np.bool_)) for t in times):
                    raise ValueError("Timestamps must not be Boolean")
                try:
                    time_numeric = pd.to_numeric(times, errors="raise")
                except (TypeError, ValueError) as exc:
                    raise ValueError("Timestamps must be numeric, datetime or timedelta") from exc
            clean_data = clean_data.assign(_time_numeric=time_numeric.to_numpy())
            if trend_method == "moving_average":
                clean_data = clean_data.sort_values("_time_numeric", kind="stable")
            time_numeric = clean_data["_time_numeric"]

            values = clean_data[value_column].values
            
            if trend_method == 'linear':
                # Linear trend
                regression_result = self.perform_linear_regression(
                    time_numeric.values, values
                )
                
                trend_strength = abs(regression_result.slope)
                trend_direction = _direction(regression_result.slope)
                
                result = {
                    'method': 'linear',
                    'time_unit': time_unit,
                    'slope': regression_result.slope,
                    'intercept': regression_result.intercept,
                    'r_squared': regression_result.r_squared,
                    'p_value': regression_result.p_value,
                    'trend_strength': trend_strength,
                    'trend_direction': trend_direction,
                    'predicted_values': regression_result.predicted_values.tolist(),
                    'residuals': regression_result.residuals.tolist()
                }
                
            elif trend_method == 'moving_average':
                # Moving average trend
                window_size = min(10, len(values) // 3)
                moving_avg = clean_data[value_column].rolling(
                    window=window_size, center=True
                ).mean()
                
                # Calculate trend from moving average
                ma_regression = self.perform_linear_regression(
                    time_numeric.values[~moving_avg.isna()],
                    moving_avg.dropna().values
                )
                
                result = {
                    'method': 'moving_average',
                    'time_unit': time_unit,
                    'window_size': window_size,
                    'slope': ma_regression.slope,
                    'r_squared': ma_regression.r_squared,
                    'moving_average': moving_avg.tolist(),
                    'trend_direction': _direction(ma_regression.slope)
                }
            
            else:
                raise ValueError(f"Unknown trend method: {trend_method}")
            
            return result
            
        except Exception as e:
            self.logger.error(f"Error performing trend analysis: {str(e)}")
            raise
    
    def analyze_distribution(
        self,
        data: np.ndarray,
        distribution_tests: List[str] = None
    ) -> Dict[str, Any]:
        """
        Analyze data distribution and test normality
        
        Args:
            data: Numerical data array
            distribution_tests: List of tests to perform
            
        Returns:
            Dict with distribution analysis results
        """
        try:
            if distribution_tests is None:
                distribution_tests = ['shapiro', 'kstest', 'jarque_bera']
            
            # Remove NaN values
            # Accepted: real numbers; NaN in a float array marks a missing
            # value and is dropped. Complex, boolean, time, text, None and
            # masked entries are refused by finite_values (#9060 r2).
            # A list is read cell by cell so a boolean or time cell is not
            # hidden by the float cast; only float NaN cells are dropped.
            if np.ma.isMaskedArray(data):
                data = finite_values("data", data)
            if hasattr(data, "dtype"):
                raw = np.asarray(data).ravel()
            else:
                raw = np.asarray(data, dtype=object).ravel()
            if raw.dtype.kind == "f":
                raw = raw[~np.isnan(raw)]
            elif raw.dtype == object:
                raw = raw[[not (isinstance(c, (float, np.floating)) and np.isnan(c))
                           for c in raw]]
            clean_data = finite_values("data", raw)
            
            if len(clean_data) == 0:
                raise ValueError("No valid data points found")
            
            # Skewness and kurtosis divide by the variance, and every normality
            # test needs a spread: all are undefined for constant data (#1919).
            constant = bool(np.all(clean_data == clean_data[0]))

            # Basic statistics
            basic_stats = {
                'mean': np.mean(clean_data),
                'median': np.median(clean_data),
                'std_dev': np.std(clean_data, ddof=1),
                'variance': np.var(clean_data, ddof=1),
                'skewness': float('nan') if constant else stats.skew(clean_data),
                'kurtosis': float('nan') if constant else stats.kurtosis(clean_data),
                'min': np.min(clean_data),
                'max': np.max(clean_data),
                'q25': np.percentile(clean_data, 25),
                'q75': np.percentile(clean_data, 75),
                'n_samples': len(clean_data)
            }
            
            # Distribution tests
            test_results = {}

            # Two distinct points always standardise to -1/sqrt(2) and
            # +1/sqrt(2), so every fitted-normal statistic takes one value
            # whatever the sample: the tests cannot discriminate and are
            # reported as unevaluable (#9060 r2). Shapiro-Wilk needs 3.
            too_few = not constant and len(clean_data) < 3
            if constant or too_few:
                names = {'shapiro': 'shapiro', 'kstest': 'kolmogorov_smirnov',
                         'jarque_bera': 'jarque_bera'}
                for test in distribution_tests:
                    if test in names and not (
                            test == 'shapiro' and len(clean_data) > 5000):
                        test_results[names[test]] = {
                            'statistic': float('nan'),
                            'p_value': float('nan'),
                            'is_normal': False,
                            'reason': 'constant_data' if constant else 'too_few_samples',
                        }
            elif 'shapiro' in distribution_tests and len(clean_data) <= 5000:
                stat, p_val = stats.shapiro(clean_data)
                test_results['shapiro'] = {
                    'statistic': stat,
                    'p_value': p_val,
                    'is_normal': p_val > 0.05
                }
            
            if 'kstest' in distribution_tests and not (constant or too_few):
                stat, p_val = stats.kstest(clean_data, 'norm', 
                                         args=(basic_stats['mean'], basic_stats['std_dev']))
                p_val = _normal_tail(len(clean_data), "kstest", stat)
                test_results['kolmogorov_smirnov'] = {
                    'statistic': stat,
                    'p_value': p_val,
                    'is_normal': p_val > 0.05
                }
            
            if 'jarque_bera' in distribution_tests and not (constant or too_few):
                stat, p_val = stats.jarque_bera(clean_data)
                if len(clean_data) < 2000:
                    p_val = _normal_tail(len(clean_data), "jarque_bera", stat)
                test_results['jarque_bera'] = {
                    'statistic': stat,
                    'p_value': p_val,
                    'is_normal': p_val > 0.05
                }
            
            return {
                'basic_statistics': basic_stats,
                'normality_tests': test_results,
                'recommended_analysis': self._recommend_analysis_method(test_results)
            }
            
        except Exception as e:
            self.logger.error(f"Error analyzing distribution: {str(e)}")
            raise
    
    def _recommend_analysis_method(self, test_results: Dict[str, Any]) -> str:
        """
        Recommend analysis method based on distribution tests
        
        Args:
            test_results: Results from normality tests
            
        Returns:
            Recommended analysis method
        """
        if not test_results:
            return "parametric"  # Default recommendation
        
        # Count how many tests suggest normal distribution
        normal_count = sum(
            1 for test in test_results.values() 
            if test.get('is_normal', False)
        )
        
        total_tests = len(test_results)
        
        if normal_count >= total_tests * 0.5:
            return "parametric"
        else:
            return "non_parametric"
    
    def generate_statistical_report(
        self,
        analysis_results: Dict[str, Any],
        title: str = "Statistical Analysis Report"
    ) -> Dict[str, Any]:
        """
        Generate comprehensive statistical report
        
        Args:
            analysis_results: Dictionary of analysis results
            title: Report title
            
        Returns:
            Formatted statistical report. The maximum absolute correlation
            includes defined diagonals and excludes None cells. An entirely
            undefined matrix gives a None maximum and an explicit reason.
        """
        try:
            report = {
                'title': title,
                'timestamp': pd.Timestamp.now().isoformat(),
                'summary': {},
                'detailed_results': analysis_results,
                'recommendations': []
            }
            
            # Generate summary
            if 'correlation_matrix' in analysis_results:
                corr_data = analysis_results['correlation_matrix']
                defined_correlations = [
                    value for row in corr_data for value in row if value is not None
                ]
                report['summary']['max_correlation'] = (
                    float(np.max(np.abs(defined_correlations)))
                    if defined_correlations else None
                )
                if not defined_correlations:
                    report['summary']['max_correlation_reason'] = 'no_defined_correlations'
            
            if 'regression' in analysis_results:
                reg_data = analysis_results['regression']
                report['summary']['r_squared'] = reg_data.get('r_squared', 0)
                report['summary']['trend_direction'] = (
                    _direction(reg_data['slope'], 'positive', 'negative')
                    if reg_data.get('slope') is not None else 'not evaluated'
                )
            
            # Generate recommendations
            if 'distribution' in analysis_results:
                dist_data = analysis_results['distribution']
                recommended_method = dist_data.get('recommended_analysis', 'parametric')
                report['recommendations'].append(
                    f"Use {recommended_method} statistical methods based on distribution analysis"
                )
            
            return report
            
        except Exception as e:
            self.logger.error(f"Error generating statistical report: {str(e)}")
            raise
