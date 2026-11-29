# Uncertainty module knowledge pack

| Header | Value |
| --- | --- |
| Module / repository | uncertainty / digitalmodel |
| Package | `src/digitalmodel/uncertainty` |
| Pack revision / verification date | 0 / 2026-11-29 |
| Code pin (BASE) | `dce383204899a5dd369f83db6bfbf1c95d708799` |
| Analysis family / registry code | Engineering calculations / EC |
| Clearance role | Engineering calculations quality manager |
| Status | DRAFT; A8 evidence outstanding |

## 1. Purpose and scope

The core samples distribution priors, evaluates a supplied model for each sample, and produces sensitivity and percentile tables; its public exports comprise `Prior`, `UncertaintyStudy`, `load_study`, `Evaluator`, `run_matrix`, `sample_lhs`, `sample_random`, `tornado`, `spearman_ranks`, `percentile_summary` and `fan`. [src/digitalmodel/uncertainty/__init__.py:L1-L34]

The package distinguishes live evaluator sampling from deterministic interpolation in `digitalmodel.parametric`; the registered maturity is `development`. [src/digitalmodel/uncertainty/__init__.py:L3-L8] [docs/registry/module-routing.yaml:L973-L978]

This pack covers the whole package, including configuration, distributions, both samplers, dispatch and analytics; configuration parsing returns a typed study, while execution requires a separately supplied evaluator object or callable. [src/digitalmodel/uncertainty/config.py:L57-L70] [src/digitalmodel/uncertainty/evaluator.py:L11-L28]

An evaluator selection string is configuration data, not an implementation of an evaluator resolver, and the screening threshold is stored without being applied by `run_matrix`. [src/digitalmodel/uncertainty/config.py:L29-L63] [src/digitalmodel/uncertainty/evaluator.py:L25-L53]

## 2. Inputs and outputs

### Inputs

| Input | Unit | Allowed values / range | Default | Source and evidence |
| --- | --- | --- | --- | --- |
| `Prior.name`, `dist` | identifier | Nonblank stripped name; uniform, normal, lognormal or triangular | Required | [src/digitalmodel/uncertainty/distributions.py:L10-L37] |
| Uniform `low`, `high` | Caller-declared scalar unit | Finite, `low < high` | Neither supplied automatically | [src/digitalmodel/uncertainty/distributions.py:L43-L78] |
| Normal `mean`, `std` | Caller-declared scalar unit | Finite mean; finite positive standard deviation | Required for normal | [src/digitalmodel/uncertainty/distributions.py:L28-L37] [src/digitalmodel/uncertainty/distributions.py:L53-L78] |
| Lognormal `mean_log` or `median`, `std_log` | Log parameters dimensionless; median in caller-declared scalar unit | Exactly one location parameter; positive median and `std_log`; finite parameters | Inactive parameters `None` | [src/digitalmodel/uncertainty/distributions.py:L28-L37] [src/digitalmodel/uncertainty/distributions.py:L79-L85] [src/digitalmodel/uncertainty/distributions.py:L107-L109] |
| Triangular `low`, `mode`, `high` | Caller-declared scalar unit | Finite, `low <= mode <= high`, `low < high` | Required for triangular | [src/digitalmodel/uncertainty/distributions.py:L86-L94] |
| Study `priors`, `doe` | Count and dimensionless identifiers | At least 1 prior; method lhs/random; positive sample count; integer seed | Required | [src/digitalmodel/uncertainty/config.py:L21-L26] [src/digitalmodel/uncertainty/config.py:L57-L63] |
| `evaluator.builtin` / `dotted_path` | identifier | Exactly 1 nonblank selection string | Both `None` before validation | [src/digitalmodel/uncertainty/config.py:L18-L39] |
| `outputs.primary`, optional `screening` | Output identifier; threshold in caller-declared output unit | Nonblank primary/metric; operator `<=`, `<`, `>=` or `>`; finite threshold | Screening `None` | [src/digitalmodel/uncertainty/config.py:L42-L54] |
| `load_study(path)` | UTF-8 YAML | Parsed with `yaml.safe_load`, then model validation; extra model fields forbidden | No path default | [src/digitalmodel/uncertainty/config.py:L57-L70] |
| Sampler arguments | Count; seed dimensionless | Nonempty priors with unique names; `n_samples > 0` | No sampler defaults | [src/digitalmodel/uncertainty/doe.py:L9-L41] |
| Evaluator and sample matrix | Per-column scalar units supplied by caller | Object with `run(sample)` or callable; outputs must be mappings of finite real scalars | Required | [src/digitalmodel/uncertainty/evaluator.py:L11-L53] |
| Analytics columns and percentiles | Column names; percentile points | Numeric columns selected by name; requested percentiles forwarded to NumPy | `(10, 50, 90)` | [src/digitalmodel/uncertainty/analytics.py:L16-L65] |

No unit, coordinate-frame, origin, sign or phase fields occur in the typed study schema; evaluator providers must declare these separately before engineering use. [src/digitalmodel/uncertainty/config.py:L18-L70]

### Outputs

| Output | Unit / shape | Evidence |
| --- | --- | --- |
| `sample_lhs`, `sample_random` | DataFrame, 1 column per prior name; sampled values retain distribution parameter units | [src/digitalmodel/uncertainty/doe.py:L17-L41] |
| `run_matrix` | DataFrame combining input and output scalars; direct name collisions receive `output_` prefix, with the additional collision risk in section 6 | [src/digitalmodel/uncertainty/evaluator.py:L34-L53] |
| `tornado` | `input`, dimensionless standardized `coefficient`, integer `abs_rank` | [src/digitalmodel/uncertainty/analytics.py:L8-L29] |
| `spearman_ranks` | `input`, dimensionless `coefficient`, dimensionless `pvalue` | [src/digitalmodel/uncertainty/analytics.py:L32-L40] |
| `percentile_summary` | Mapping `pN` to scalar in selected output unit | [src/digitalmodel/uncertainty/analytics.py:L43-L52] |
| `fan` | DataFrame `step` and percentile columns; step is the supplied column label, not a converted time axis | [src/digitalmodel/uncertainty/analytics.py:L55-L65] |

## 3. Method and governing standards

| Method | Implementation and basis |
| --- | --- |
| Prior construction | `Prior._validate_params` rejects non-finite and irrelevant parameters; `frozen` maps uniform to `loc=low, scale=high-low`, normal to mean/std, lognormal to `s=std_log, scale=exp(mean_log)` or `exp(log(median))`, and triangular to `c=(mode-low)/(high-low)`; `ppf` delegates inverse-CDF evaluation to SciPy. [src/digitalmodel/uncertainty/distributions.py:L39-L115] |
| Latin hypercube | `sample_lhs` draws a seeded SciPy `qmc.LatinHypercube` unit design, then transforms each column through its prior's `ppf`. [src/digitalmodel/uncertainty/doe.py:L17-L28] |
| Random Monte Carlo | `sample_random` draws from each frozen prior using `random_state=seed+index`; the design is columnwise rather than a correlated-prior construction. [src/digitalmodel/uncertainty/doe.py:L31-L41] |
| Evaluator dispatch | `_call_evaluator` uses `.run` when present, otherwise calls the object; `run_matrix` iterates rows, checks returned mappings/scalars and re-raises evaluator exceptions with a row index. [src/digitalmodel/uncertainty/evaluator.py:L16-L53] |
| Standardized regression | `_zscore` uses population standard deviation (`ddof=0`); `tornado` solves least squares on standardized inputs/output and ranks by descending coefficient magnitude. [src/digitalmodel/uncertainty/analytics.py:L8-L29] |
| Rank correlation | `spearman_ranks` calls SciPy `spearmanr` separately for each input against the selected output. [src/digitalmodel/uncertainty/analytics.py:L32-L40] |
| Percentiles and fan | `percentile_summary` calls NumPy `percentile`; `fan` repeats it for named step columns. [src/digitalmodel/uncertainty/analytics.py:L43-L65] |

The implementation specifies SciPy/NumPy operations rather than a governing engineering standard, edition or clause; no standards-derived constant or `Citation` sidecar is emitted by these methods. [src/digitalmodel/uncertainty/distributions.py:L101-L115] [src/digitalmodel/uncertainty/doe.py:L17-L41] [src/digitalmodel/uncertainty/analytics.py:L8-L65]

AQG r0 supplies the Python-calculation gate set used below; it does not supply the statistical formulas. (AQG r0, sections 9–11, Python calculations.)

## 4. Validated worked examples

Verification record: BASE and AFTER tests ran on 2026-11-29 at the header code pin, each with 40 passed, 0 failed, 0 skipped and 0 NOT_RUN; AFTER used the uncommitted documentation tree.

The command form is `PYTHONPATH=src uv run --no-sources python -m pytest tests/uncertainty/ -q -rA -p no:cacheprovider --basetemp=<scratch>`; the live `pytest.ini` addopts are retained without an override. [pytest.ini:L48-L52]

| ID / classification | Source and input | Independent expectation / tolerance | Existing test node ID | BASE / AFTER |
| --- | --- | --- | --- | --- |
| V1 / validated closed form | Independent normal `a` (mean 3, std 0.5) and uniform `b` (1 to 2), `y=4*a+b`; inline fixture, 2,000 samples, seed 2026 | Mean `4*3+1.5=13.5` dimensionless; variance `16*0.5**2+1/12=49/12` dimensionless squared; relative tolerances 2.0 % and 5.0 %, as explicitly selected by the test, not engineering acceptance margins. [tests/uncertainty/test_roundtrip.py:L8-L24] | `tests/uncertainty/test_roundtrip.py::test_linear_model_recovers_analytic_mean_and_variance` | PASS / PASS |
| R1 / regression | Fixed-seed LHS and the same SciPy sampler/prior transform | DataFrames equal under `pd.testing.assert_frame_equal`; shared implementation is not an independent statistical benchmark. [tests/uncertainty/test_doe.py:L12-L27] | `tests/uncertainty/test_doe.py::test_lhs_matches_scipy_qmc_for_fixed_seed` | PASS / PASS |
| R2 / regression | Triangular prior (1, 2, 5), 5 samples, seed 42, repeated | Equal seeded DataFrames, 1 named column, all 5 samples between 1 and 5 in synthetic scalar units. [tests/uncertainty/test_doe.py:L39-L47] | `tests/uncertainty/test_doe.py::test_random_sampler_is_seeded_and_uses_prior_names` | PASS / PASS |
| R3 / regression | Synthetic linear response `10*x-y+0.1*weak` | `x` first, rank 1; synthetic ranking regression only. [tests/uncertainty/test_analytics.py:L15-L36] | `tests/uncertainty/test_analytics.py::test_tornado_ranks_dominant_input_first` | PASS / PASS |
| R4 / regression | Two synthetic step columns | 4 columns (`step`, `p10`, `p50`, `p90`), 2 steps, ordered percentiles; no independent engineering benchmark. [tests/uncertainty/test_analytics.py:L15-L28] [tests/uncertainty/test_analytics.py:L50-L56] | `tests/uncertainty/test_analytics.py::test_fan_returns_p10_p50_p90_per_step` | PASS / PASS |

## 5. QA gates

The gate assignments below follow AQG r0, sections 9–11, Python calculations; checks are requirements for this pack's evidence, not new physical qualification claims.

| Gate | Applicability and executable route |
| --- | --- |
| G0 | Applicable: validate priors/configuration and declare units before evaluation; U0.1 and U0.2. |
| G1 | Applicable: import `digitalmodel.uncertainty` through the dedicated tests and exercise YAML loading and the supplied Python evaluator; U1.1 and U1.2. No target solver file is generated by these functions. [src/digitalmodel/uncertainty/config.py:L66-L70] [src/digitalmodel/uncertainty/evaluator.py:L25-L53] |
| G2 | Applicable: closed-form moments and sampler/analytics checks; U2.1 and U2.2. |
| G3 | NOT_APPLICABLE: the scope is the Python-calculation harness, with user-supplied scalar evaluation rather than a dynamic solver. [src/digitalmodel/uncertainty/evaluator.py:L11-L28] |
| G4 | NOT_APPLICABLE: no mesh, buoyancy or diffraction input is part of the typed configuration. [src/digitalmodel/uncertainty/config.py:L21-L63] |
| G5 | Applicable: retain run evidence and link it to pin, inputs, units, tolerances and limitations; U5.1. (AQG r0, section 9.) |

| Check | Quantity, pass criterion and unit | Evidence / executable route | Gate |
| --- | --- | --- | --- |
| U0.1 | All 11 invalid-prior cases raise validation errors; unexpected acceptances = 0 cases | Run the prior rejection tests in `tests/uncertainty/test_doe.py`; finite numbers, missing/irrelevant parameters, blank name and conflicting lognormal locations are covered. [tests/uncertainty/test_doe.py:L50-L115] | G0 |
| U0.2 | All 14 invalid-study cases raise validation errors; unexpected acceptances = 0 cases | Run the rejection tests in `tests/uncertainty/test_config.py`; non-finite values, blank identifiers, unknown distributions and dispatch exclusivity are covered. [tests/uncertainty/test_config.py:L56-L170] | G0 |
| U1.1 | 1 YAML-loading case passes; selected prior name, lhs method and stored threshold agree, 0 mismatches (count) | `tests/uncertainty/test_config.py::test_uncertainty_study_loads_yaml_front_door`. This tests configuration loading, not an economic calculation. [tests/uncertainty/test_config.py:L22-L53] | G1 |
| U1.2 | 6 evaluator cases pass; synthetic outputs `[2,4,6]` and `[11,12]` agree exactly, 1 raised batch failure identifies row 1, and 3 invalid outputs are rejected (count) | Run `tests/uncertainty/test_evaluator.py`; scalar values are synthetic and dimensionless. [tests/uncertainty/test_evaluator.py:L9-L56] | G1 |
| U2.1 | V1 mean relative error <= 2.0 %, variance relative error <= 5.0 %; both dimensionless test quantities | Run V1; the moment expectations are formed separately from `sample_lhs` and `run_matrix`. [tests/uncertainty/test_roundtrip.py:L8-L24] | G2 |
| U2.2 | 7 cases pass: 3 sampling cases and 4 analytics cases; 8 LHS strata each contain exactly 1 point, random samples remain in bounds, rank/sign/order/shape assertions have 0 mismatches (count) | Run positive sampler tests and all `tests/uncertainty/test_analytics.py` tests. [tests/uncertainty/test_doe.py:L12-L47] [tests/uncertainty/test_analytics.py:L15-L84] | G2 |
| U5.1 | 40 dedicated node results present; failures, skips, NOT_RUN and missing case-to-node links each = 0 cases; 2 run records carry the same 1 code pin and the same source-file digests, with 0 mismatches (count) | Compare BASE and AFTER logs, each section-4 node result, and digests of all 6 package files plus all 5 dedicated test files. Test expectations are those cited above; this evidence record does not replace a signed application QA appendix. (AQG r0, section 9.) | G5 |

## 6. Known failure modes and pitfalls

sweep: 15 found

The sweep count is the 15 candidate sites below, including guarded paths; it is not a count of confirmed silent defects. Verification date: 2026-11-29. Commands used:

```bash
rg -n 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970|0\.05|int\(|float\(|unit|cache' src/digitalmodel/uncertainty --glob '*.py'
rg -n 'return|dtype=float|ddof=0|rows|safe_load|None|default|seed|percentiles' src/digitalmodel/uncertainty --glob '*.py'
```

Every function and return was also read to catch empty DataFrames, implicit assumptions and schema gaps that the literal empty-container search cannot find. [src/digitalmodel/uncertainty/analytics.py:L8-L65] [src/digitalmodel/uncertainty/config.py:L18-L70] [src/digitalmodel/uncertainty/distributions.py:L13-L115] [src/digitalmodel/uncertainty/doe.py:L9-L41] [src/digitalmodel/uncertainty/evaluator.py:L16-L53]

| Site | Symptom / cause at pin | Detection / disposition |
| --- | --- | --- |
| S1 | Input `output_x` is overwritten when evaluator output `x` is prefixed to the same name; only original input membership is considered. [src/digitalmodel/uncertainty/evaluator.py:L44-L51] | U1.2 covers a simple collision only; no detection check exists for the secondary collision; issue pending (1). |
| S2 | Empty output mappings are accepted and differing output keys across rows produce missing values when the DataFrame is assembled. [src/digitalmodel/uncertainty/evaluator.py:L42-L53] | no detection check exists; issue pending (1). |
| S3 | Empty sample matrices return an empty DataFrame without the input schema, because `rows` stays empty. [src/digitalmodel/uncertainty/evaluator.py:L34-L36] [src/digitalmodel/uncertainty/evaluator.py:L52-L53] | no detection check exists; issue pending (1). |
| S4 | Non-finite or otherwise invalid input values are passed to the evaluator and retained; scalar finiteness is checked only on outputs. [src/digitalmodel/uncertainty/evaluator.py:L36-L51] | no detection check exists; issue pending (1). |
| S5 | `_zscore` casts numeric data, uses `ddof=0` and raises for zero variance; non-finite data have no explicit rejection and text separators have no normalization policy. [src/digitalmodel/uncertainty/analytics.py:L8-L13] | U2.2 covers regular inputs only; no detection check exists for these boundary inputs; issue pending (1). |
| S6 | `spearman_ranks` can return non-finite correlations for constant data, or a schema-free empty DataFrame for an empty input list. [src/digitalmodel/uncertainty/analytics.py:L32-L40] | no detection check exists; issue pending (1). |
| S7 | `percentile_summary` casts the selected data and resulting scalars without rejecting NaNs; repeated percentile keys collapse in the dictionary. [src/digitalmodel/uncertainty/analytics.py:L43-L52] | U2.2 checks percentile order only; no detection check exists for non-finite data or duplicate requests; issue pending (1). |
| S8 | `fan` with no step columns returns an empty DataFrame without the regular output columns. [src/digitalmodel/uncertainty/analytics.py:L55-L65] | no detection check exists; issue pending (1). |
| S9 | `load_study` delegates YAML loading without duplicate-key rejection before model validation. [src/digitalmodel/uncertainty/config.py:L66-L70] | U0.2 tests model values, not repeated YAML keys; no detection check exists; issue pending (1). |
| S10 | Unit compatibility, coordinate conventions and threshold-to-output consistency are caller assumptions, with no schema fields or runtime conversion. [src/digitalmodel/uncertainty/config.py:L21-L63] [src/digitalmodel/uncertainty/evaluator.py:L25-L53] | no detection check exists for physical unit consistency; issue pending (1). |
| S11 | Optional prior parameters start at `None`; missing, irrelevant or non-finite values are rejected rather than replaced with zero. [src/digitalmodel/uncertainty/distributions.py:L28-L95] | U0.1; guarded path, not a silent default. |
| S12 | `_validate_priors` rejects empty/duplicate priors; `sample_lhs` rejects nonpositive sample counts before creating the design. [src/digitalmodel/uncertainty/doe.py:L9-L28] | no detection check exists for these explicit rejection branches; issue pending (1). |
| S13 | `sample_random` likewise rejects nonpositive sample counts; `seed+index` deliberately selects the per-column random stream. [src/digitalmodel/uncertainty/doe.py:L31-L41] | U2.2 covers repeatability; no detection check exists for the count-rejection branch; issue pending (1). |
| S14 | The broad evaluator `except` re-raises a row-indexed error and preserves the cause; it does not skip the row or substitute a result. [src/digitalmodel/uncertainty/evaluator.py:L38-L41] | U1.2; guarded exception path. |
| S15 | Output `float(value)` is evaluated only after a real-scalar type check; non-finite outputs are rejected. [src/digitalmodel/uncertainty/evaluator.py:L45-L49] | U1.2; guarded conversion. |

There are no swallowed exceptions, record-skipping `continue` statements, error-path literal `return None`/`[]`/`{}`, epoch defaults or cache writes in the inspected package; the only `except` is S14. [src/digitalmodel/uncertainty/analytics.py:L1-L65] [src/digitalmodel/uncertainty/config.py:L1-L70] [src/digitalmodel/uncertainty/distributions.py:L1-L115] [src/digitalmodel/uncertainty/doe.py:L1-L41] [src/digitalmodel/uncertainty/evaluator.py:L1-L53] [src/digitalmodel/uncertainty/__init__.py:L1-L34]

The capability request is tracked by #1427, referenced by the package docstring; it is not evidence that a workflow, plotting layer or application benchmark has been delivered. [src/digitalmodel/uncertainty/__init__.py:L3-L8]

The uniform-prior docstring describes low/high as SciPy loc/scale, whereas executable `frozen` uses `high-low` for scale; this documentation inconsistency is included in issue pending (1). [src/digitalmodel/uncertainty/distributions.py:L14-L24] [src/digitalmodel/uncertainty/distributions.py:L101-L111]

## 7. Lessons log

This initial pack will not assert a historical incident, a second-provider clearance or a shared-log write. Future entries will append the date, change reference, lesson, supporting evidence, pack change and shared-log reference; private lessons will carry only a sidecar entry identifier.

## 8. Ownership

The engineering calculations quality manager will review this pack on a provider different from the producer. A deputy engineering calculations quality manager will cover absence; unresolved method classifications will go to that family role, and wider scope decisions will go to the maintainer. (AQG r0, section 11; module lifecycle revision 0, section 4, escalation.)

UNVERIFIED: a deputy assignment and shared-log destination have not been established for this pack; issue pending (3). No clearance is claimed.

## 9. Dependencies and implementation inventory

NumPy supplies array operations, least squares and percentiles; pandas supplies input/output tables; SciPy supplies distributions, Latin hypercube design and rank correlation; Pydantic and PyYAML supply typed YAML configuration. [src/digitalmodel/uncertainty/analytics.py:L8-L65] [src/digitalmodel/uncertainty/distributions.py:L101-L115] [src/digitalmodel/uncertainty/doe.py:L17-L41] [src/digitalmodel/uncertainty/config.py:L18-L70]

The dedicated tests are direct consumers of the package; external physics remains the responsibility of the evaluator passed to `run_matrix`. [tests/uncertainty/test_roundtrip.py:L5-L19] [src/digitalmodel/uncertainty/evaluator.py:L16-L39]

UNVERIFIED: the required implementation-map branch revision is unavailable, so the A8 inventory and counted-family search at that revision are NOT_RUN, rather than a zero-miss pass; issue pending (2).

The supplementary map on BASE declares data revision `270c8759c374b67a7f032953e7fcdb14e0224461`; the two package entries located there are rejected candidates for irregular-frequency treatment, explicitly excluded from implementation counts. [docs/registry/implementation-map.yaml:L1-L3] [docs/registry/implementation-map.yaml:L45389-L45402]

Supplementary parsed inventory: 0 map families with in-package implementation rows, 0 implementation rows, 0 counted families; the counted-family grep is NOT_APPLICABLE for this supplementary snapshot only. The map source digest is `c96649490f347e6582f116387c2a26ea1dcd82b767fc0105d3e857b52387a71f`; equivalence to the required branch revision is not established, so A8 remains open under issue pending (2).

Map follow-up will name every section-3 method family: distribution priors/inverse CDF, Latin hypercube design, random Monte Carlo sampling, evaluator execution, standardized-regression sensitivity, Spearman correlation, scalar percentiles and fan aggregation; issue pending (2). [src/digitalmodel/uncertainty/distributions.py:L101-L115] [src/digitalmodel/uncertainty/doe.py:L17-L41] [src/digitalmodel/uncertainty/evaluator.py:L16-L53] [src/digitalmodel/uncertainty/analytics.py:L8-L65]

The supplementary whole-repository search includes `src/` and `scripts/`; its command is recorded below. It supplements rather than replaces A8's exact map signals.

```bash
rg -n 'sample_lhs|sample_random|LatinHypercube|spearmanr|def tornado|def percentile_summary|def monte_carlo' src scripts --glob '*.py'
```

| Outside-package candidate | Classification and evidence |
| --- | --- |
| `geotechnical.soil_sensitivity.monte_carlo`, `tornado` | Separate independent-uniform sampling and one-at-a-time bound sensitivity; neither delegates to this core. [src/digitalmodel/geotechnical/soil_sensitivity.py:L150-L211] |
| `structural.fatigue.fatigue_reliability.monte_carlo_fatigue` | Domain-specific Monte Carlo fatigue simulation, not the general evaluator interface. [src/digitalmodel/structural/fatigue/fatigue_reliability.py:L276-L326] |
| `hydrodynamics.fender_design.tornado` | Ranks endpoint energy changes, not standardized regression coefficients. [src/digitalmodel/hydrodynamics/fender_design.py:L2059-L2067] |
| Results-analysis correlation methods | Separate calls to SciPy Spearman correlation; candidates for the map follow-up, not in-package misses. [src/digitalmodel/solvers/orcaflex/results_analysis/statistical_analysis.py:L136-L145] [src/digitalmodel/solvers/orcaflex/results_analysis/sensitivity_analysis.py:L458-L471] |

These candidates will be reconciled in the map follow-up, issue pending (2); no claim of a complete repository-wide statistical-method inventory is made.

## 10. Coverage and open items

Files read: all six package sources (`__init__.py`, `analytics.py`, `config.py`, `distributions.py`, `doe.py`, `evaluator.py`) and all five dedicated test files (`test_analytics.py`, `test_config.py`, `test_doe.py`, `test_evaluator.py`, `test_roundtrip.py`), including their complete definitions. [src/digitalmodel/uncertainty/__init__.py:L1-L34] [src/digitalmodel/uncertainty/analytics.py:L1-L65] [src/digitalmodel/uncertainty/config.py:L1-L70] [src/digitalmodel/uncertainty/distributions.py:L1-L115] [src/digitalmodel/uncertainty/doe.py:L1-L41] [src/digitalmodel/uncertainty/evaluator.py:L1-L53] [tests/uncertainty/test_analytics.py:L1-L84] [tests/uncertainty/test_config.py:L1-L170] [tests/uncertainty/test_doe.py:L1-L115] [tests/uncertainty/test_evaluator.py:L1-L56] [tests/uncertainty/test_roundtrip.py:L1-L24]

Documentation discovery found the module in `docs/STRUCTURE.md`, `docs/maps/digitalmodel-operator-map.md` and `docs/domains/cathodic_protection/technical-quality-review-2026-09-24.md`, plus the registry entry; the last document proposes an application and does not validate one. [docs/STRUCTURE.md:L918-L918] [docs/STRUCTURE.md:L1164-L1164] [docs/maps/digitalmodel-operator-map.md:L113-L113] [docs/domains/cathodic_protection/technical-quality-review-2026-09-24.md:L143-L143] [docs/registry/module-routing.yaml:L973-L978]

| Open item | Responsible role / reference | Closure criterion |
| --- | --- | --- |
| Evaluator/analytics boundary gaps and untested guards (S1–S10, S12–S13) | Maintainer; issue pending (1) | Explicit input/output/schema/NaN and duplicate-YAML-key policy, with failing-then-passing boundary tests; do not infer full-domain qualification from 40 regular/validation test passes. |
| A8 map evidence and omitted method families; unverified map-branch equivalence | Maintainer; issue pending (2) | Pin the required map revision, inventory every in-package family row, rank counted families, apply exact Python regex signals with package-path exclusion, and classify every definition hit; or establish the empty-inventory exemption at that revision. |
| Deputy assignment and shared lessons destination (unverified) | Maintainer; issue pending (3) | Record the deputy role assignment and authoritative shared-log locator without asserting an unwritten entry. |
| Application worked example, config-driven evaluator resolution, workflow integration and report/plot generation | Maintainer; #1427 | Provide a separately tested application and independent reference; current coverage is the core described in sections 1–4. [src/digitalmodel/uncertainty/__init__.py:L1-L34] [src/digitalmodel/uncertainty/config.py:L29-L70] |
| Automatic function-inventory consistency check | Maintainer; #3338 | Add and exercise the checker in that issue's scope; this pack does not add tests or checker code. |

Private application data, solver execution and signed application QA are outside this pack's evidence. No physical application result or second-provider clearance is established here.
