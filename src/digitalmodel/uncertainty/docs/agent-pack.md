# Uncertainty analysis knowledge pack

Engineering calculations (EC) · source revision `a4f93b328` · screening

## 1. Purpose and scope

Use the study to estimate response percentiles and identify influential inputs.
Keep input units, parameter sources and the response threshold with the study.
The package has no built-in unit conversion.

## 2. Inputs and outputs

| Public symbol | Inputs and result | Source |
| --- | --- | --- |
| `tornado` | Sample table and response to ranked standardised regression coefficients | [src/digitalmodel/uncertainty/analytics.py:L16-L29] |
| `spearman_ranks` | Input columns and response to rank correlations and p-values | [src/digitalmodel/uncertainty/analytics.py:L32-L40] |
| `percentile_summary` | One column to requested percentiles in response units | [src/digitalmodel/uncertainty/analytics.py:L43-L52] |
| `fan` | Ordered columns to percentile rows per step | [src/digitalmodel/uncertainty/analytics.py:L55-L65] |
| `DoeConfig` | Sampling method, positive sample count and seed | [src/digitalmodel/uncertainty/config.py:L21-L26] |
| `EvaluatorConfig` | Exactly one evaluator identifier or dotted path, plus fixed constants | [src/digitalmodel/uncertainty/config.py:L29-L40] |
| `ScreeningConfig` | Metric, comparison operator and finite threshold | [src/digitalmodel/uncertainty/config.py:L43-L48] |
| `OutputsConfig` | Primary response and optional screening rule | [src/digitalmodel/uncertainty/config.py:L51-L55] |
| `UncertaintyStudy` | Priors, design, evaluator and output specifications | [src/digitalmodel/uncertainty/config.py:L58-L64] |
| `load_study` | YAML path to validated study | [src/digitalmodel/uncertainty/config.py:L67-L71] |
| `Prior` | Named uniform, normal, lognormal or triangular marginal | [src/digitalmodel/uncertainty/distributions.py:L13-L115] |
| `Prior.from_dict` | Mapping to validated prior | [src/digitalmodel/uncertainty/distributions.py:L98-L99] |
| `Prior.frozen` | Parameters to SciPy distribution | [src/digitalmodel/uncertainty/distributions.py:L101-L111] |
| `Prior.ppf` | Quantiles to physical values | [src/digitalmodel/uncertainty/distributions.py:L113-L115] |
| `sample_lhs` | Priors, count and seed to Latin hypercube rows | [src/digitalmodel/uncertainty/doe.py:L17-L28] |
| `sample_random` | Priors, count and seed to random rows | [src/digitalmodel/uncertainty/doe.py:L31-L41] |
| `Evaluator` | Single-sample evaluation protocol | [src/digitalmodel/uncertainty/evaluator.py:L11-L13] |
| `Evaluator.run` | Named inputs to scalar output mapping | [src/digitalmodel/uncertainty/evaluator.py:L12-L13] |
| `run_matrix` | Callable or evaluator and input table to combined rows | [src/digitalmodel/uncertainty/evaluator.py:L25-L53] |
| `arps_decline_evaluator` | qi, decline, b and days to Arps cumulative and rate | [src/digitalmodel/uncertainty/study.py:L35-L53] |
| `resolve_evaluator` | Study to built-in or dotted-path evaluator callable | [src/digitalmodel/uncertainty/study.py:L63-L83] |
| `StudyResult` | Run matrix, percentiles, tornado, Spearman and screening share | [src/digitalmodel/uncertainty/study.py:L86-L94] |
| `run_study` | Study to sampled, evaluated and summarised result | [src/digitalmodel/uncertainty/study.py:L119-L155] |
| `plot_tornado` | Tornado table and output name to bar figure | [src/digitalmodel/uncertainty/plots.py:L13-L24] |
| `plot_fan` | Fan table and axis label to P10-P90 band figure | [src/digitalmodel/uncertainty/plots.py:L27-L40] |

Table 1. Public definitions and their implementation.

## 3. Method and governing sources

`doe.py` transforms stratified quantiles through each prior or draws directly
with column-specific seeds. The uniform scale is high minus low. Lognormal
spread is in log space [src/digitalmodel/uncertainty/distributions.py:L101-L115].
`analytics.py` ranks absolute least-squares coefficients after centring and
scaling inputs and response. Spearman ranks measure monotone association.
NumPy percentiles operate on the realised response column.

## 4. Worked examples and regression examples

`tests/docs/test_routed_pack_functions.py::test_uncertainty_percentiles` uses a
synthetic dimensionless response y = 2x for x = 0, 5 and 10. Sorted outcomes
are 0, 10 and 20. Linear interpolation between adjacent samples gives P10 = 2,
P50 = 10 and P90 = 18. Ranking x and y in the same order gives Spearman ρ = 1.

## 5. QA gates and executable checks

Run `python -m pytest tests/uncertainty tests/docs/test_routed_pack_functions.py`.
Check prior validation and unique sample names (G0), reproducible seeded rows
(G1), interpolated percentiles (G2) and recorded input and output names (G5).

## 6. Known failure modes and pitfalls

A constant column prevents standardisation. Collinear inputs make individual
coefficients ambiguous. An evaluator exception stops the batch and reports
its row. Keep output names distinct from input names and any `output_` aliases.

## 7. Lessons log

Preserve the order of priors as well as the seed. Reordering changes the
random stream assigned to each variable. Reuse one run matrix for comparisons.

## 8. Ownership

The uncertainty maintainer owns sampling and summaries. The model owner
supplies distributions, evaluator, units and the evidence for a decision rule.

## 9. Dependencies and implementation inventory

PyYAML and Pydantic load the study. `run_study` resolves the evaluator (the
built-in `arps_decline`, or a `dotted_path`), merges fixed `constants` into each
sample, runs the design and reports the screening share as a sample statistic,
not an acceptance verdict. The primary output and screening metric must be
evaluator outputs present on every row; a prior name is refused (a same-named
result is `output_<name>`). `run_matrix` remains available for a callable given
directly. SciPy supplies the distributions, pandas holds the rows and
matplotlib draws the figures without pyplot. Worked example:
`examples/uncertainty/arps_decline_study.yml` (synthetic inputs).

## 10. Coverage and open items

NOT_EVALUATED — input dependence, tail convergence, model bias and threshold
qualification. A sample percentile alone cannot establish a reliability target.
