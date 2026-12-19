# Sensitivity statistics: what is computed and what is not

`SensitivityAnalysisService` reports a statistic only when it is computed from
the data supplied. A statistic that cannot be computed is returned as `None`
with a status and a reason. No number replaces it.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 0 | 2026-12-19 | Remove fixed coefficients, fixed p-values, fixed intervals and the median-split "Sobol index" (issue 4958). |

## Environmental load cases

`perform_environmental_load_case_analysis` treats each row of `response_data`
as one load case. The parameter value of each case is read from the column of
the same name in `response_data`. The metric is regressed on those values with
`scipy.stats.linregress`; the reported sensitivity coefficient is the
elasticity `slope * base_value / base_response`, with `base_response` equal to
the mean of the metric.

When `response_data` has no column for a parameter, the responses cannot be
related to parameter values. The parameter is returned with
`status='not_evaluated'` and the reason in `undefined_reason`; the
coefficient, correlation, p-value and standard error are `None`. Constant
inputs and zero baselines keep the existing `status='undefined'` reasons.

The previous method derived responses from a fixed table of coefficients,
with 0.1 for any pair not in the table. That table is removed.

## Regression

`_regression_sensitivity` fits all inputs together by least squares on
standardised inputs. Coefficient standard errors come from
`s^2 (X'X)^-1` with `n-p-1` residual degrees of freedom, and two-sided p-values
from `2*Student_sf(|t|, n-p-1)`. Correlated inputs such as Hs with Tp therefore
widen the standard errors. Each input's variance inflation factor
`1/(1-R_j^2)` is reported in `additional_metrics`.

A rank-deficient design (a constant input, or an input that is an exact linear
combination of others) has no unique coefficients. Every input is then
returned with `status='undefined'` and reason `rank_deficient_design`. With a
zero residual sum of squares the p-value and interval are `None` with reason
`zero_residual_variance`.

## Random forest and one-at-a-time

Random-forest importance and the one-at-a-time range ratio have no sampling
distribution in this service. Their p-values and confidence intervals are
`None`; `additional_metrics['not_evaluated']` names the reason. The previous
values (p = 0.0, p = 0.05 and a band of 0.8 to 1.2 times the index) were fixed
numbers, not statistics.

## Sobol indices

Sobol indices need a Saltelli-type sampling design, which the Monte Carlo
routine does not use. `sobol_index` is `None` with
`sobol_index_status='not_evaluated'` and the reason in `sobol_index_reason`.
The previous median-split ratio was not a variance-based Sobol index.
