"""
Sensitivity Analysis Service for OrcaFlex Results Dashboard

Provides environmental sensitivity analysis capabilities including:
- Parameter sensitivity analysis
- Environmental load case comparisons
- Response surface methodology
- Monte Carlo sensitivity analysis
- Design of experiments (DOE) analysis
"""

import numpy as np
from digitalmodel.common.validate import finite, in_range
import pandas as pd
from scipy import stats
from scipy.optimize import minimize_scalar
from sklearn.ensemble import RandomForestRegressor
from typing import Dict, List, Tuple, Optional, Any, Union, Callable
import logging
from dataclasses import dataclass
from enum import Enum
from datetime import datetime
import itertools
from concurrent.futures import ThreadPoolExecutor

logger = logging.getLogger(__name__)

SOBOL_NOT_EVALUATED = (
    "Sobol indices need a Saltelli-type sampling design; not computed"
)
RF_P_VALUE_NOT_EVALUATED = (
    "random forest importance has no sampling distribution here; p-value not computed"
)
RF_INTERVAL_NOT_EVALUATED = (
    "no bootstrap of the importance was run; confidence interval not computed"
)
OAT_P_VALUE_NOT_EVALUATED = (
    "a range ratio has no test statistic; p-value not computed"
)
OAT_INTERVAL_NOT_EVALUATED = (
    "a range ratio has no sampling distribution here; confidence interval not computed"
)
OAT_CONFOUNDED = (
    "no three cases change this parameter while the other parameters stay "
    "constant; its effect cannot be separated from theirs"
)


class SensitivityMethod(Enum):
    ONE_AT_A_TIME = "one_at_a_time"
    SOBOL = "sobol"
    MORRIS = "morris"
    REGRESSION = "regression"
    CORRELATION = "correlation"
    RANDOM_FOREST = "random_forest"


@dataclass
class ParameterRange:
    """Define parameter range for sensitivity analysis"""
    name: str
    min_value: float
    max_value: float
    nominal_value: float
    units: Optional[str] = None
    description: Optional[str] = None
    distribution: str = 'uniform'  # 'uniform' or 'normal'


@dataclass
class SensitivityResult:
    """Container for sensitivity analysis results"""
    parameter: str
    response: str
    sensitivity_index: Optional[float]
    confidence_interval: Optional[Tuple[float, float]]
    p_value: Optional[float]
    effect_size: str  # 'negligible', 'small', 'medium', 'large', 'undefined'
    ranking: Optional[int]
    method: str
    additional_metrics: Dict[str, Any]
    status: str = 'ok'
    undefined_reason: Optional[str] = None


class SensitivityAnalysisService:
    """Service for environmental sensitivity analysis of OrcaFlex results.

    Correlation and load-case regression require variation in both paired
    arrays. Constant inputs produce ``status='undefined'`` and a reason
    (``constant_parameter``, ``constant_response`` or ``both_constant``).
    Undefined statistics, confidence intervals and rankings are ``None``;
    effect size is ``'undefined'``. They are excluded from rankings, summaries
    and recommendations rather than treated as zero sensitivity or evidence
    of significance. Monte Carlo also uses reason ``insufficient_samples``.
    Zero baselines make percentage normalization undefined, represented by
    ``None``. Defined statistics have ``status='ok'`` and no undefined reason.
    Load-case reasons ``zero_base_parameter`` and ``zero_base_response``
    identify unavailable percentage normalization when variation exists.

    Existing dictionary/list/dataclass response containers are retained.
    ``dataclasses.asdict`` converts result objects for strict JSON encoding;
    undefined numeric fields then serialize as JSON null rather than NaN.
    Fisher correlation intervals are unavailable for at most three pairs;
    exact unit correlations use the limiting interval at that boundary.
    """
    
    def __init__(self):
        self.logger = logging.getLogger(__name__)
    
    def perform_parameter_sensitivity_analysis(
        self,
        environmental_data: Dict[str, Dict[str, float]],
        response_data: Dict[str, pd.DataFrame],
        parameter_ranges: Dict[str, ParameterRange],
        response_metrics: List[str],
        method: str = 'correlation',
        n_samples: int = 1000
    ) -> Dict[str, Any]:
        """
        Perform comprehensive parameter sensitivity analysis
        
        Args:
            environmental_data: Dict mapping case names to environmental parameters
            response_data: Dict mapping case names to response DataFrames
            parameter_ranges: Dict mapping parameter names to their ranges
            response_metrics: List of response metrics to analyze
            method: Sensitivity analysis method
            n_samples: Number of samples for Monte Carlo methods
            
        Returns:
            Comprehensive sensitivity analysis results
        """
        try:
            # Validate inputs
            if environmental_data.keys() != response_data.keys():
                raise ValueError("Environmental and response data must have matching cases")
            
            case_names = list(environmental_data.keys())
            env_params = list(parameter_ranges.keys())
            if set(env_params).intersection(response_metrics) or 'case_name' in env_params + list(response_metrics):
                raise ValueError("Parameter, response and case_name columns must be distinct")
            
            # Build data matrix
            analysis_data = self._build_analysis_matrix(
                environmental_data, response_data, case_names, env_params, response_metrics
            )
            
            sensitivity_results = {}
            
            # Perform sensitivity analysis for each response metric
            for metric in response_metrics:
                if metric not in analysis_data.columns:
                    self.logger.warning(f"Response metric {metric} not found in data")
                    continue
                
                self.logger.info(f"Analyzing sensitivity for {metric}")
                
                if method == 'correlation':
                    metric_results = self._correlation_sensitivity(
                        analysis_data, env_params, metric
                    )
                elif method == 'regression':
                    metric_results = self._regression_sensitivity(
                        analysis_data, env_params, metric
                    )
                elif method == 'random_forest':
                    metric_results = self._random_forest_sensitivity(
                        analysis_data, env_params, metric
                    )
                elif method == 'one_at_a_time':
                    metric_results = self._one_at_a_time_sensitivity(
                        analysis_data, env_params, metric, parameter_ranges
                    )
                else:
                    raise ValueError(f"Unknown sensitivity method: {method}")
                
                sensitivity_results[metric] = metric_results
            
            # Generate comprehensive analysis
            summary = self._generate_sensitivity_summary(sensitivity_results)
            recommendations = self._generate_sensitivity_recommendations(
                sensitivity_results, parameter_ranges
            )
            
            return {
                'sensitivity_results': sensitivity_results,
                'summary': summary,
                'recommendations': recommendations,
                'method': method,
                'parameters_analyzed': env_params,
                'response_metrics': response_metrics,
                'n_cases': len(case_names),
                'timestamp': datetime.now().isoformat()
            }
            
        except Exception as e:
            self.logger.error(f"Error in parameter sensitivity analysis: {str(e)}")
            raise
    
    def perform_environmental_load_case_analysis(
        self,
        base_case_data: Dict[str, float],
        response_data: pd.DataFrame,
        environmental_variations: Dict[str, List[float]],
        response_metrics: List[str]
    ) -> Dict[str, Any]:
        """
        Analyze sensitivity to environmental load case variations
        
        Args:
            base_case_data: Base case environmental parameters
            response_data: Response data for all cases
            environmental_variations: Dict mapping parameters to variation lists
            response_metrics: List of response metrics to analyze
            
        Returns:
            Environmental load case sensitivity results
        """
        try:
            load_case_results = {}
            
            for metric in response_metrics:
                if metric not in response_data.columns:
                    continue
                
                metric_data = response_data[metric].dropna()
                base_response = metric_data.mean()  # Use mean as baseline
                
                parameter_effects = {}
                
                for param in environmental_variations:
                    parameter_effects[param] = self._load_case_parameter_effect(
                        param, metric, response_data, base_case_data, base_response
                    )
                
                load_case_results[metric] = {
                    'parameter_effects': parameter_effects,
                    'base_response': base_response,
                    'most_sensitive_parameter': self._find_most_sensitive_parameter(parameter_effects),
                    'sensitivity_ranking': self._rank_parameters_by_sensitivity(parameter_effects)
                }
            
            return {
                'load_case_analysis': load_case_results,
                'base_case': base_case_data,
                'environmental_variations': environmental_variations,
                'summary': self._generate_load_case_summary(load_case_results)
            }
            
        except Exception as e:
            self.logger.error(f"Error in environmental load case analysis: {str(e)}")
            raise
    
    def _load_case_parameter_effect(
        self,
        param: str,
        metric: str,
        response_data: pd.DataFrame,
        base_case_data: Dict[str, float],
        base_response: float,
    ) -> Dict[str, Any]:
        """Relate one parameter to one response using the case rows only.

        Each row of ``response_data`` is one load case. The parameter value of
        each case must be a column of ``response_data``; without it the
        responses cannot be related to parameter values and the sensitivity
        is not evaluated. No response is estimated.
        """
        base_value = base_case_data.get(param)
        result = {
            'effects': [],
            'sensitivity_coefficient': None,
            'correlation': None,
            'p_value': None,
            'std_error': None,
            'status': 'not_evaluated',
            'undefined_reason': None,
            'base_value': base_value,
        }
        if param not in response_data.columns:
            result['undefined_reason'] = (
                f"response_data has no column for {param}; responses cannot be "
                "related to parameter values"
            )
            return result
        if base_value is None:
            result['undefined_reason'] = f"base_case_data has no value for {param}"
            return result

        base_value = finite(param, base_value)
        rows = response_data[[param, metric]].dropna()
        if rows.empty:
            # A response with no observations (all missing or NaN) has no
            # mean; it is undefined, not an error, so the other responses
            # are still analysed (#9060 r2).
            result['status'] = 'undefined'
            result['undefined_reason'] = 'insufficient_samples'
            return result
        base_response = finite(metric, base_response)
        param_values = rows[param].astype(float).tolist()
        response_values = rows[metric].astype(float).tolist()
        for value, response in zip(param_values, response_values):
            change = response - base_response
            result['effects'].append({
                'parameter_value': value,
                'parameter_change_percent': (
                    (value - base_value) / base_value * 100 if base_value != 0 else None
                ),
                'response_value': response,
                'response_change': change,
                'response_change_percent': (
                    change / base_response * 100 if base_response != 0 else None
                ),
            })

        reason = self._undefined_statistic_reason(param_values, response_values)
        if reason is None and base_value == 0:
            reason = 'zero_base_parameter'
        if reason is None and base_response == 0:
            reason = 'zero_base_response'
        if reason is not None:
            result['status'] = 'undefined'
            result['undefined_reason'] = reason
            return result

        fit = stats.linregress(param_values, response_values)
        result.update({
            'sensitivity_coefficient': fit.slope * (base_value / base_response),
            'correlation': fit.rvalue,
            'p_value': fit.pvalue if len(rows) > 2 else None,
            'std_error': fit.stderr if len(rows) > 2 else None,
            'status': 'ok',
        })
        if len(rows) == 2:
            result['not_evaluated'] = {
                'p_value': 'no_residual_degrees_of_freedom',
                'std_error': 'no_residual_degrees_of_freedom',
            }
        return result

    def generate_response_surface(
        self,
        parameter1: str,
        parameter2: str,
        response_metric: str,
        parameter_ranges: Dict[str, ParameterRange],
        response_function: Callable[[Dict[str, float]], float],
        grid_size: int = 20
    ) -> Dict[str, Any]:
        """
        Generate response surface for two parameters
        
        Args:
            parameter1: First parameter name
            parameter2: Second parameter name
            response_metric: Response metric name
            parameter_ranges: Parameter range definitions
            response_function: Function to evaluate response given parameters
            grid_size: Number of grid points per dimension
            
        Returns:
            Response surface analysis results
        """
        try:
            if parameter1 not in parameter_ranges or parameter2 not in parameter_ranges:
                raise ValueError("Parameter ranges not defined for specified parameters")
            
            # Create parameter grids
            range1 = parameter_ranges[parameter1]
            range2 = parameter_ranges[parameter2]
            
            # grid_size: a whole number of at least 2 points per axis.
            points = in_range('grid_size', grid_size, 2, 10_000)
            if points != int(points):
                raise ValueError(f"grid_size must be a whole number, got {grid_size!r}")
            grid_size = int(points)
            # Each range: finite endpoints with min_value <= max_value; equal
            # endpoints are a fixed parameter.
            axes = []
            for rng in (range1, range2):
                low = finite(f"{rng.name} min_value", rng.min_value)
                high = finite(f"{rng.name} max_value", rng.max_value)
                if high < low:
                    raise ValueError(f"{rng.name} max_value is below min_value")
                axes.append(np.linspace(low, high, grid_size))
            param1_values, param2_values = axes
            
            param1_grid, param2_grid = np.meshgrid(param1_values, param2_values)
            
            # Evaluate response surface
            response_surface = np.zeros_like(param1_grid)
            
            for i in range(grid_size):
                for j in range(grid_size):
                    params = {
                        parameter1: param1_grid[i, j],
                        parameter2: param2_grid[i, j]
                    }
                    
                    # Add nominal values for other parameters
                    for param_name, param_range in parameter_ranges.items():
                        if param_name not in params:
                            params[param_name] = param_range.nominal_value
                    
                    try:
                        response_surface[i, j] = response_function(params)
                    except Exception as e:
                        self.logger.warning(f"Error evaluating response at {params}: {str(e)}")
                        response_surface[i, j] = np.nan
            
            # Find extrema
            min_idx = np.unravel_index(np.nanargmin(response_surface), response_surface.shape)
            max_idx = np.unravel_index(np.nanargmax(response_surface), response_surface.shape)
            
            min_point = {
                parameter1: param1_grid[min_idx],
                parameter2: param2_grid[min_idx],
                'response': response_surface[min_idx]
            }
            
            max_point = {
                parameter1: param1_grid[max_idx],
                parameter2: param2_grid[max_idx],
                'response': response_surface[max_idx]
            }
            
            # Calculate gradients (sensitivity). A parameter whose range is a
            # single value has no derivative; it is reported as not evaluated
            # and the magnitude uses the evaluable axes only (#9060 r2).
            not_evaluated = {}
            grad_param1 = grad_param2 = None
            if param1_values[0] != param1_values[-1]:
                grad_param1 = np.gradient(response_surface, param1_values, axis=1)
            else:
                not_evaluated['gradient_param1'] = 'fixed_parameter'
            if param2_values[0] != param2_values[-1]:
                grad_param2 = np.gradient(response_surface, param2_values, axis=0)
            else:
                not_evaluated['gradient_param2'] = 'fixed_parameter'
            evaluable = [g for g in (grad_param1, grad_param2) if g is not None]
            if evaluable:
                gradient_magnitude = np.sqrt(sum(g**2 for g in evaluable))
                steepest_idx = np.unravel_index(
                    np.nanargmax(gradient_magnitude), gradient_magnitude.shape)
                steepest = {
                    parameter1: param1_grid[steepest_idx],
                    parameter2: param2_grid[steepest_idx],
                    'magnitude': gradient_magnitude[steepest_idx]
                }
            else:
                gradient_magnitude = steepest = None
                not_evaluated['gradient_magnitude'] = 'fixed_parameter'
            
            return {
                'parameter1': parameter1,
                'parameter2': parameter2,
                'response_metric': response_metric,
                'param1_grid': param1_grid.tolist(),
                'param2_grid': param2_grid.tolist(),
                'response_surface': response_surface.tolist(),
                'gradient_param1': None if grad_param1 is None else grad_param1.tolist(),
                'gradient_param2': None if grad_param2 is None else grad_param2.tolist(),
                'gradient_magnitude': (
                    None if gradient_magnitude is None else gradient_magnitude.tolist()),
                'not_evaluated': not_evaluated,
                'extrema': {
                    'minimum': min_point,
                    'maximum': max_point,
                    'range': max_point['response'] - min_point['response']
                },
                'steepest_gradient': steepest,
                'grid_size': grid_size
            }
            
        except Exception as e:
            self.logger.error(f"Error generating response surface: {str(e)}")
            raise
    
    def perform_monte_carlo_sensitivity(
        self,
        parameter_ranges: Dict[str, ParameterRange],
        response_function: Callable[[Dict[str, float]], Dict[str, float]],
        response_metrics: List[str],
        n_samples: int = 1000,
        confidence_level: float = 0.95
    ) -> Dict[str, Any]:
        """
        Perform Monte Carlo-based sensitivity analysis
        
        Args:
            parameter_ranges: Parameter range definitions
            response_function: Function to evaluate responses given parameters
            response_metrics: List of response metrics
            n_samples: Number of Monte Carlo samples
            confidence_level: Confidence level for intervals
            
        Returns:
            Monte Carlo sensitivity analysis results
        """
        try:
            # Generate parameter samples
            parameter_samples = self._generate_parameter_samples(parameter_ranges, n_samples)
            
            # Evaluate responses
            response_samples = []
            evaluated_parameters = []
            
            self.logger.info(f"Running {n_samples} Monte Carlo simulations...")
            
            # Use parallel execution for efficiency
            with ThreadPoolExecutor(max_workers=4) as executor:
                futures = []
                
                for i, params in enumerate(parameter_samples):
                    future = executor.submit(self._safe_response_evaluation, response_function, params, i)
                    futures.append(future)
                
                # Submission order keeps each response with its own parameters,
                # also when some evaluations fail.
                for params, future in zip(parameter_samples, futures):
                    result = future.result()
                    if result is not None:
                        try:
                            result = {key: finite(key, result[key]) for key in response_metrics}
                        except (KeyError, TypeError, ValueError):
                            continue
                        response_samples.append(result)
                        evaluated_parameters.append(params)
            
            if len(response_samples) == 0:
                raise ValueError("No successful response evaluations")
            
            # Convert to DataFrame for analysis
            response_df = pd.DataFrame(response_samples)
            parameter_df = pd.DataFrame(evaluated_parameters)
            
            # Perform sensitivity analysis
            sensitivity_results = {}
            
            for metric in response_metrics:
                if metric not in response_df.columns:
                    continue
                
                metric_sensitivities = {}
                
                for param in parameter_ranges.keys():
                    if param not in parameter_df.columns:
                        continue
                    
                    reason = self._undefined_statistic_reason(
                        parameter_df[param], response_df[metric]
                    )
                    if reason is None:
                        corr_coef, p_value = stats.pearsonr(
                            parameter_df[param], response_df[metric]
                        )
                        spearman_coef, spearman_p = stats.spearmanr(
                            parameter_df[param], response_df[metric]
                        )
                        effect_size = self._classify_effect_size(abs(corr_coef))
                        conf_int = self._calculate_correlation_confidence_interval(
                            corr_coef, len(response_samples), confidence_level
                        )
                    else:
                        corr_coef = p_value = spearman_coef = spearman_p = None
                        conf_int = None
                        effect_size = 'undefined'
                    
                    metric_sensitivities[param] = {
                        'status': 'undefined' if reason else 'ok',
                        'undefined_reason': reason,
                        'correlation': corr_coef,
                        'p_value': p_value,
                        'spearman_correlation': spearman_coef,
                        'spearman_p_value': spearman_p,
                        'sobol_index': None,
                        'sobol_index_status': 'not_evaluated',
                        'sobol_index_reason': SOBOL_NOT_EVALUATED,
                        'effect_size': effect_size,
                        'confidence_interval': conf_int,
                        'parameter_range': {
                            'min': parameter_df[param].min(),
                            'max': parameter_df[param].max(),
                            'mean': parameter_df[param].mean(),
                            'std': parameter_df[param].std() if len(parameter_df) > 1 else None
                        },
                        'response_stats': {
                            'mean': response_df[metric].mean(),
                            'std': response_df[metric].std() if len(response_df) > 1 else None,
                            'min': response_df[metric].min(),
                            'max': response_df[metric].max()
                        }
                    }
                
                # Rank parameters by sensitivity
                ranked_params = sorted(
                    ((param, data) for param, data in metric_sensitivities.items()
                     if data['correlation'] is not None),
                    key=lambda x: abs(x[1]['correlation']),
                    reverse=True
                )
                
                sensitivity_results[metric] = {
                    'parameter_sensitivities': metric_sensitivities,
                    'sensitivity_ranking': [(param, abs(data['correlation'])) 
                                          for param, data in ranked_params],
                    'most_sensitive_parameter': ranked_params[0][0] if ranked_params else None,
                    'response_statistics': {
                        'mean': response_df[metric].mean(),
                        'std': response_df[metric].std() if len(response_df) > 1 else None,
                        'coefficient_of_variation': (
                            response_df[metric].std() / response_df[metric].mean()
                            if len(response_df) > 1 and response_df[metric].mean() != 0 else None
                        )
                    }
                }
            
            return {
                'monte_carlo_results': sensitivity_results,
                'simulation_info': {
                    'n_samples_requested': n_samples,
                    'n_successful_evaluations': len(response_samples),
                    'success_rate': len(response_samples) / n_samples,
                    'confidence_level': confidence_level
                },
                'parameter_samples': parameter_df.to_dict('records')[:100],  # First 100 samples
                'response_samples': response_df.to_dict('records')[:100],   # First 100 samples
                'global_sensitivity_ranking': self._generate_global_sensitivity_ranking(sensitivity_results)
            }
            
        except Exception as e:
            self.logger.error(f"Error in Monte Carlo sensitivity analysis: {str(e)}")
            raise
    
    def _build_analysis_matrix(
        self,
        environmental_data: Dict[str, Dict[str, float]],
        response_data: Dict[str, pd.DataFrame],
        case_names: List[str],
        env_params: List[str],
        response_metrics: List[str]
    ) -> pd.DataFrame:
        """Build combined data matrix for analysis"""
        analysis_rows = []
        
        for case in case_names:
            if case not in environmental_data or case not in response_data:
                continue
            
            # Get environmental parameters
            env_data = environmental_data[case]
            
            # Get response data (use mean for each metric)
            response_df = response_data[case]
            
            # Create row for this case
            row = {}
            
            # Add environmental parameters
            for param in env_params:
                row[param] = env_data.get(param, np.nan)
            
            # Add response metrics (using mean values)
            for metric in response_metrics:
                if metric in response_df.columns:
                    metric_data = response_df[metric].dropna()
                    if len(metric_data) > 0:
                        row[metric] = metric_data.mean()
                    else:
                        row[metric] = np.nan
                else:
                    row[metric] = np.nan
            
            row['case_name'] = case
            analysis_rows.append(row)
        
        return pd.DataFrame(analysis_rows)
    
    @staticmethod
    def _undefined_statistic_reason(parameter_values, response_values) -> Optional[str]:
        """Check paired variation before calling regression or correlation.

        Two pairs are the algebraic minimum for a slope or correlation.
        Exact equality detects constants without a scale-dependent tolerance.
        """
        if len(parameter_values) < 2 or len(response_values) < 2:
            return 'insufficient_samples'
        x = np.asarray(parameter_values)
        y = np.asarray(response_values)
        constant_x = np.all(x == x[0])
        constant_y = np.all(y == y[0])
        if constant_x and constant_y:
            return 'both_constant'
        if constant_x:
            return 'constant_parameter'
        if constant_y:
            return 'constant_response'
        return None

    def _correlation_sensitivity(
        self,
        data: pd.DataFrame,
        env_params: List[str],
        response_metric: str
    ) -> List[SensitivityResult]:
        """Perform correlation-based sensitivity analysis"""
        results = []
        
        response_data = data[response_metric].dropna()
        
        for i, param in enumerate(env_params):
            if param not in data.columns:
                continue
            
            # Get valid data pairs
            valid_mask = ~(data[param].isna() | data[response_metric].isna())
            param_data = data.loc[valid_mask, param]
            response_data_valid = data.loc[valid_mask, response_metric]
            
            if len(param_data) < 3:
                continue

            reason = self._undefined_statistic_reason(param_data, response_data_valid)
            if reason is not None:
                results.append(SensitivityResult(
                    parameter=param,
                    response=response_metric,
                    sensitivity_index=None,
                    confidence_interval=None,
                    p_value=None,
                    effect_size='undefined',
                    ranking=None,
                    method='correlation',
                    additional_metrics={
                        'correlation_coefficient': None,
                        'sample_size': len(param_data)
                    },
                    status='undefined',
                    undefined_reason=reason
                ))
                continue
            
            # Calculate correlation
            corr_coef, p_value = stats.pearsonr(param_data, response_data_valid)
            
            # Calculate confidence interval
            n = len(param_data)
            conf_int = self._calculate_correlation_confidence_interval(corr_coef, n, 0.95)
            
            # Classify effect size
            effect_size = self._classify_effect_size(abs(corr_coef))
            
            result = SensitivityResult(
                parameter=param,
                response=response_metric,
                sensitivity_index=abs(corr_coef),
                confidence_interval=conf_int,
                p_value=p_value,
                effect_size=effect_size,
                ranking=i + 1,  # Will be updated after sorting
                method='correlation',
                additional_metrics={
                    'correlation_coefficient': corr_coef,
                    'sample_size': n
                }
            )
            results.append(result)
        
        # Sort and update rankings
        results.sort(key=lambda x: (x.sensitivity_index is not None,
                                   x.sensitivity_index if x.sensitivity_index is not None else 0),
                     reverse=True)
        for i, result in enumerate(results):
            result.ranking = i + 1 if result.sensitivity_index is not None else None
        
        return results
    
    def _regression_sensitivity(
        self,
        data: pd.DataFrame,
        env_params: List[str],
        response_metric: str
    ) -> List[SensitivityResult]:
        """Multiple least-squares regression on standardised inputs.

        All inputs are fitted together, so each coefficient, standard error
        and p-value accounts for correlation between inputs (for example Hs
        with Tp). With design matrix ``X`` (intercept plus standardised
        inputs), ``n`` rows and ``p`` inputs::

            b = (X'X)^-1 X'y,  s^2 = SSE/(n-p-1),  SE(b) = sqrt(s^2 diag((X'X)^-1))
            t = b/SE(b),       p_value = 2*Student_sf(|t|, n-p-1)

        Each input's variance inflation factor ``1/(1-R_j^2)`` is reported.
        A rank-deficient design (an input constant or an exact linear
        combination of others) has no unique coefficients: every result is
        then returned with ``status='undefined'`` and reason
        ``rank_deficient_design``. A zero residual variance leaves the
        p-value and interval undefined (``zero_residual_variance``).
        """
        X_cols = [param for param in env_params if param in data.columns]
        
        clean_data = data[X_cols + [response_metric]].dropna()
        
        if len(clean_data) < len(X_cols) + 2:
            return []
        
        X = clean_data[X_cols].to_numpy(dtype=float)
        y = clean_data[response_metric].to_numpy(dtype=float)
        n, p = X.shape
        dof = n - p - 1

        std = X.std(axis=0)  # population standard deviation, as StandardScaler
        design_rank = np.linalg.matrix_rank(np.column_stack([np.ones(n), X - X.mean(axis=0)]))
        constant_response = np.all(y == y[0])
        if constant_response or np.any(std == 0) or design_rank < p + 1:
            return [
                SensitivityResult(
                    parameter=param, response=response_metric,
                    sensitivity_index=None, confidence_interval=None, p_value=None,
                    effect_size='undefined', ranking=None, method='regression',
                    additional_metrics={'coefficient': None, 'r_squared': None,
                                        'sample_size': n,
                                        'variance_inflation_factor': None},
                    status='undefined', undefined_reason=(
                        'constant_response' if constant_response else 'rank_deficient_design'),
                )
                for param in X_cols
            ]

        Z = (X - X.mean(axis=0)) / std
        design = np.column_stack([np.ones(n), Z])
        xtx_inv = np.linalg.inv(design.T @ design)
        beta = xtx_inv @ design.T @ y
        residuals = y - design @ beta
        sse = float(residuals @ residuals)
        sst = float(((y - y.mean()) ** 2).sum())
        r_squared = 1.0 - sse / sst if sst > 0 else None
        s2 = sse / dof
        coef_se = np.sqrt(s2 * np.diag(xtx_inv))[1:]
        coefs = beta[1:]
        response_sd = y.std()

        if p > 1:
            vif = np.diag(np.linalg.inv(np.corrcoef(X, rowvar=False)))
        else:
            vif = np.ones(1)
        t_critical = stats.t.ppf(0.975, dof)

        results = []
        for i, param in enumerate(X_cols):
            coef = float(coefs[i])
            index = abs(coef) / response_sd
            metrics = {
                'coefficient': coef,
                'r_squared': r_squared,
                'sample_size': n,
                'residual_degrees_of_freedom': dof,
                'variance_inflation_factor': float(vif[i]),
            }
            if sse > 0:
                se = float(coef_se[i])
                p_value = float(2 * stats.t.sf(abs(coef / se), dof))
                conf_int = (coef - t_critical * se, coef + t_critical * se)
                metrics['standard_error'] = se
            else:
                p_value = None
                conf_int = None
                metrics['standard_error'] = None
                metrics['not_evaluated'] = {
                    'p_value': 'zero_residual_variance',
                    'confidence_interval': 'zero_residual_variance',
                }
            results.append(SensitivityResult(
                parameter=param,
                response=response_metric,
                sensitivity_index=index,
                confidence_interval=conf_int,
                p_value=p_value,
                effect_size=self._classify_effect_size(index),
                ranking=None,
                method='regression',
                additional_metrics=metrics,
            ))
        
        results.sort(key=lambda x: x.sensitivity_index, reverse=True)
        for i, result in enumerate(results):
            result.ranking = i + 1
        
        return results
    
    def _random_forest_sensitivity(
        self,
        data: pd.DataFrame,
        env_params: List[str],
        response_metric: str
    ) -> List[SensitivityResult]:
        """Perform Random Forest-based sensitivity analysis"""
        # Prepare data
        X_cols = [param for param in env_params if param in data.columns]
        
        clean_data = data[X_cols + [response_metric]].dropna()
        
        if len(clean_data) < 10:  # Need more data for RF
            return []
        
        X = clean_data[X_cols].values
        y = clean_data[response_metric].values
        
        # Fit Random Forest
        rf = RandomForestRegressor(n_estimators=100, random_state=42)
        rf.fit(X, y)
        
        # Get feature importances
        importances = rf.feature_importances_
        
        results = []
        
        for i, param in enumerate(X_cols):
            importance = importances[i]
            
            effect_size = self._classify_effect_size(importance)
            
            result = SensitivityResult(
                parameter=param,
                response=response_metric,
                sensitivity_index=importance,
                confidence_interval=None,
                p_value=None,
                effect_size=effect_size,
                ranking=i + 1,
                method='random_forest',
                additional_metrics={
                    'feature_importance': importance,
                    'oob_score': rf.oob_score_ if hasattr(rf, 'oob_score_') else None,
                    'n_estimators': rf.n_estimators,
                    'not_evaluated': {
                        'p_value': RF_P_VALUE_NOT_EVALUATED,
                        'confidence_interval': RF_INTERVAL_NOT_EVALUATED,
                    },
                }
            )
            results.append(result)
        
        # Sort and update rankings
        results.sort(key=lambda x: x.sensitivity_index, reverse=True)
        for i, result in enumerate(results):
            result.ranking = i + 1
        
        return results
    
    def _one_at_a_time_sensitivity(
        self,
        data: pd.DataFrame,
        env_params: List[str],
        response_metric: str,
        parameter_ranges: Dict[str, ParameterRange]
    ) -> List[SensitivityResult]:
        """One-at-a-time sensitivity from cases where only one input changes.

        For each parameter the cases are grouped by the values of the other
        analysed parameters, and the largest group with at least three cases
        in which this parameter varies is used. The index is the response
        range over ``|median response|``, divided by the parameter range over
        ``|nominal value|``. Without such a group the response range cannot
        be attributed to one parameter, so the result is ``not_evaluated``.
        A zero nominal value or median response leaves the index undefined
        (``zero_base_parameter``, ``zero_base_response``).
        """
        results = []
        analysed = [p for p in env_params
                    if p in data.columns and p in parameter_ranges]

        for param in analysed:
            rows = data[analysed + [response_metric]].dropna()
            if len(rows) < 3 or rows[param].nunique() < 2:
                continue

            others = [p for p in analysed if p != param]
            groups = [g for _, g in rows.groupby(others)] if others else [rows]
            groups = [g for g in groups if len(g) >= 3 and g[param].nunique() > 1]

            result = SensitivityResult(
                parameter=param,
                response=response_metric,
                sensitivity_index=None,
                confidence_interval=None,
                p_value=None,
                effect_size='undefined',
                ranking=None,
                method='one_at_a_time',
                additional_metrics={
                    'not_evaluated': {
                        'p_value': OAT_P_VALUE_NOT_EVALUATED,
                        'confidence_interval': OAT_INTERVAL_NOT_EVALUATED,
                    },
                },
            )
            results.append(result)
            if not groups:
                result.status = 'not_evaluated'
                result.undefined_reason = OAT_CONFOUNDED
                continue

            group = max(groups, key=len)
            nominal = finite(param, parameter_ranges[param].nominal_value)
            param_range = float(group[param].max() - group[param].min())
            response_range = float(group[response_metric].max() - group[response_metric].min())
            baseline_response = float(group[response_metric].median())
            result.additional_metrics.update({
                'parameter_range': param_range,
                'response_range': response_range,
                'baseline_response': baseline_response,
                'sample_size': len(group),
                'held_constant': {p: group[p].iloc[0] for p in others},
            })
            if nominal == 0 or baseline_response == 0:
                result.status = 'undefined'
                result.undefined_reason = (
                    'zero_base_parameter' if nominal == 0 else 'zero_base_response')
                continue

            result.sensitivity_index = (
                (response_range / abs(baseline_response)) / (param_range / abs(nominal)))
            result.effect_size = self._classify_effect_size(result.sensitivity_index)

        # Ranked results first; the others keep no rank
        results.sort(key=lambda r: (r.sensitivity_index is None, -(r.sensitivity_index or 0.0)))
        for i, result in enumerate(results):
            if result.sensitivity_index is not None:
                result.ranking = i + 1

        return results
    
    def _generate_parameter_samples(
        self,
        parameter_ranges: Dict[str, ParameterRange],
        n_samples: int
    ) -> List[Dict[str, float]]:
        """Generate parameter samples for Monte Carlo analysis"""
        samples = []
        
        for _ in range(n_samples):
            sample = {}
            
            for param_name, param_range in parameter_ranges.items():
                if param_range.distribution == 'uniform':
                    value = np.random.uniform(param_range.min_value, param_range.max_value)
                elif param_range.distribution == 'normal':
                    mean = param_range.nominal_value
                    std = (param_range.max_value - param_range.min_value) / 6  # 3-sigma rule
                    value = np.random.normal(mean, std)
                    # Clip to bounds
                    value = np.clip(value, param_range.min_value, param_range.max_value)
                else:
                    raise ValueError(f"Unsupported distribution: {param_range.distribution}")

                sample[param_name] = value
            
            samples.append(sample)
        
        return samples
    
    def _safe_response_evaluation(
        self,
        response_function: Callable,
        parameters: Dict[str, float],
        sample_index: int
    ) -> Optional[Dict[str, float]]:
        """Safely evaluate response function with error handling"""
        try:
            result = response_function(parameters)
            if isinstance(result, dict):
                return result
            else:
                self.logger.warning(f"Response function returned non-dict for sample {sample_index}")
                return None
        except Exception as e:
            self.logger.warning(f"Error evaluating sample {sample_index}: {str(e)}")
            return None
    
    def _calculate_correlation_confidence_interval(
        self,
        correlation: float,
        n: int,
        confidence_level: float
    ) -> Optional[Tuple[float, float]]:
        """Calculate a Fisher interval, or None when it is unavailable.

        For bivariate normal pairs, Fisher's transform has approximate standard
        error 1/sqrt(n-3) [1]. Three or fewer pairs have no finite real standard
        error. This service returns None in that case, consistent with R's
        four-pair minimum for reporting a Fisher interval [2]; SciPy instead
        returns the full [-1, 1] range. At r=+/-1 the inverse transform tends to r.

        References:
            [1] SciPy, PearsonRResult.confidence_interval, method description:
            https://docs.scipy.org/doc/scipy/reference/generated/scipy.stats._result_classes.PearsonRResult.confidence_interval.html
            [2] R stats, cor.test, Details:
            https://stat.ethz.ch/R-manual/R-devel/library/stats/html/cor.test.html
        """
        if n <= 3 or not np.isfinite(correlation):
            return None
        if abs(correlation) == 1:
            return (correlation, correlation)
        z = np.arctanh(correlation)
        z_critical = stats.norm.ppf((1 + confidence_level) / 2)
        se = 1 / np.sqrt(n - 3)
        return (float(np.tanh(z - z_critical * se)),
                float(np.tanh(z + z_critical * se)))
    
    def _classify_effect_size(self, value: float) -> str:
        """Classify effect size based on magnitude"""
        abs_value = abs(value)
        
        if abs_value < 0.1:
            return 'negligible'
        elif abs_value < 0.3:
            return 'small'
        elif abs_value < 0.5:
            return 'medium'
        else:
            return 'large'
    
    def _find_most_sensitive_parameter(self, parameter_effects: Dict[str, Any]) -> Optional[str]:
        """Find parameter with highest sensitivity"""
        if not parameter_effects:
            return None
        
        max_sensitivity = 0
        most_sensitive = None
        
        for param, effects in parameter_effects.items():
            coefficient = effects.get('sensitivity_coefficient', 0)
            if coefficient is None:
                continue
            sensitivity = abs(coefficient)
            if sensitivity > max_sensitivity:
                max_sensitivity = sensitivity
                most_sensitive = param
        
        return most_sensitive
    
    def _rank_parameters_by_sensitivity(self, parameter_effects: Dict[str, Any]) -> List[Tuple[str, float]]:
        """Rank parameters by sensitivity coefficient"""
        sensitivities = [
            (param, abs(effects.get('sensitivity_coefficient', 0)))
            for param, effects in parameter_effects.items()
            if effects.get('sensitivity_coefficient') is not None
        ]
        
        return sorted(sensitivities, key=lambda x: x[1], reverse=True)
    
    def _generate_sensitivity_summary(self, sensitivity_results: Dict[str, Any]) -> Dict[str, Any]:
        """Generate summary of sensitivity analysis"""
        summary = {
            'total_metrics_analyzed': len(sensitivity_results),
            'most_sensitive_parameters': {},
            'least_sensitive_parameters': {},
            'average_sensitivities': {}
        }
        
        # Find most/least sensitive parameters for each metric
        for metric, results in sensitivity_results.items():
            if isinstance(results, list):
                results = [r for r in results if r.sensitivity_index is not None]
            if isinstance(results, list) and results:
                most_sensitive = results[0].parameter
                least_sensitive = results[-1].parameter
                avg_sensitivity = np.mean([r.sensitivity_index for r in results])
                
                summary['most_sensitive_parameters'][metric] = most_sensitive
                summary['least_sensitive_parameters'][metric] = least_sensitive
                summary['average_sensitivities'][metric] = avg_sensitivity
        
        return summary
    
    def _generate_sensitivity_recommendations(
        self,
        sensitivity_results: Dict[str, Any],
        parameter_ranges: Dict[str, ParameterRange]
    ) -> List[str]:
        """Generate recommendations based on sensitivity analysis"""
        recommendations = []
        
        # Find globally most sensitive parameters
        all_sensitivities = {}
        for metric, results in sensitivity_results.items():
            if isinstance(results, list):
                for result in results:
                    if result.sensitivity_index is None:
                        continue
                    if result.parameter not in all_sensitivities:
                        all_sensitivities[result.parameter] = []
                    all_sensitivities[result.parameter].append(result.sensitivity_index)
        
        # Ignore roundoff in unit conversions when comparing dimensionless
        # scores. Keep the unrounded indices in the individual results.
        avg_sensitivities = {
            param: round(float(np.mean(sensitivities)), 14)
            for param, sensitivities in all_sensitivities.items()
        }
        
        # Sort by average sensitivity
        sorted_params = sorted(avg_sensitivities.items(), key=lambda x: x[1], reverse=True)
        
        if sorted_params:
            top_param = ", ".join(p for p, score in sorted_params if score == sorted_params[0][1])
            recommendations.append(f"Focus design optimization on {top_param} - highest overall sensitivity")
            
            # Recommend monitoring for top 3 parameters
            top_3_params = [param for param, _ in sorted_params[:3]]
            recommendations.append(f"Implement enhanced monitoring for: {', '.join(top_3_params)}")
            
            # Recommend tight tolerances for highly sensitive parameters
            high_sensitivity_params = [
                param for param, sens in sorted_params 
                if sens > 0.5  # Threshold for high sensitivity
            ]
            
            if high_sensitivity_params:
                recommendations.append(
                    f"Use tight control tolerances for highly sensitive parameters: {', '.join(high_sensitivity_params)}"
                )
        
        return recommendations
    
    def _generate_load_case_summary(self, load_case_results: Dict[str, Any]) -> Dict[str, Any]:
        """Generate summary of load case analysis"""
        summary = {
            'metrics_analyzed': list(load_case_results.keys()),
            'most_sensitive_overall': None,
            'parameter_rankings': {}
        }
        
        # Find overall most sensitive parameter
        all_sensitivities = {}
        
        for metric, results in load_case_results.items():
            rankings = results.get('sensitivity_ranking', [])
            for param, sensitivity in rankings:
                if param not in all_sensitivities:
                    all_sensitivities[param] = []
                all_sensitivities[param].append(sensitivity)
        
        if all_sensitivities:
            avg_sensitivities = {
                param: np.mean(sensitivities)
                for param, sensitivities in all_sensitivities.items()
            }
            
            most_sensitive = max(avg_sensitivities, key=avg_sensitivities.get)
            summary['most_sensitive_overall'] = most_sensitive
            summary['parameter_rankings'] = sorted(
                avg_sensitivities.items(), key=lambda x: x[1], reverse=True
            )
        
        return summary
    
    def _generate_global_sensitivity_ranking(
        self,
        sensitivity_results: Dict[str, Any]
    ) -> List[Tuple[str, float]]:
        """Generate global sensitivity ranking across all metrics"""
        parameter_scores = {}
        
        for metric, results in sensitivity_results.items():
            param_sensitivities = results.get('parameter_sensitivities', {})
            
            for param, data in param_sensitivities.items():
                if data.get('correlation') is None:
                    continue
                correlation = abs(data.get('correlation', 0))
                
                if param not in parameter_scores:
                    parameter_scores[param] = []
                parameter_scores[param].append(correlation)
        
        # Calculate average sensitivity for each parameter
        global_rankings = []
        for param, scores in parameter_scores.items():
            avg_score = np.mean(scores)
            global_rankings.append((param, avg_score))
        
        return sorted(global_rankings, key=lambda x: x[1], reverse=True)
