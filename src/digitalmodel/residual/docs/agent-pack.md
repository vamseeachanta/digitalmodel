# Residual module knowledge pack

## Summary

The package fits a bounded affine correction and exposes error metrics on generic
float arrays. This pack describes existing software behavior and synthetic
consistency checks. Forecast validity, physical bounds and operational suitability
are NOT_EVALUATED. The empirical fit is not a standards-derived value.
[src/digitalmodel/residual/model.py:L1-L12]
[src/digitalmodel/residual/skill.py:L1-L7]

## Revision history

| Revision | Date       | What changed and why                                                                                                       |
| -------- | ---------- | -------------------------------------------------------------------------------------------------------------------------- |
| Initial  | 2026-10-28 | Document the residual API and executable metric example so inventory drift and arithmetic inconsistencies can be detected. |
| 1 | 2026-10-28 | Restore source filenames and the inventory evidence column; add locator and table guards and record the required failure sweep. |
| 2 | 2026-12-26 | Record paired masks, shape checks, fit limits and boolean input handling. |
| 3 | 2026-12-28 | Document how nullable observations affect fits and standalone metrics. |
| 4 | 2026-12-28 | Record validation of nested array dtypes and preservation of row masks. |
| 5 | 2026-12-29 | Clarify how the fit counts pairs when an entire column is missing. |

| Header       | Value                                                                                       |
| ------------ | ------------------------------------------------------------------------------------------- |
| Module       | `residual`                                                                                  |
| Repository   | `digitalmodel`                                                                              |
| Package      | `src/digitalmodel/residual/`                                                                |
| Source basis | `84bdf3e212121ef111d868aa1a5e4b6245f8a6a7` |
| Status       | Draft for maintainer review; software consistency only; independent engineering clearance pending |

## 1. Purpose and scope

`ResidualModel.fit` estimates scale and bias from measured/predicted pairs;
`apply` returns a `Correction` containing a tracking estimate and status.
The metrics report RMSE, correlation, RMSE reduction and a strict comparison
against a supplied noise floor. No timing, sensor alignment, coordinate transform
or unit conversion is supplied by this package.
[src/digitalmodel/residual/model.py:L94-L173]
[src/digitalmodel/residual/skill.py:L16-L96]

The registry points to the Python package and its residual tests. There is no
package-specific command or configuration router. The demonstrated route is
`from digitalmodel.residual import ...`; direct submodule imports are also used
by the response-correction adapter.
`[src/digitalmodel/residual/__init__.py:L20-L42]`
[src/digitalmodel/drilling_riser/response_correction.py:L27-L29]

This pack covers only `residual`. The seismic and uncertainty packs in #3338
remain follow-up work.

## 2. Inputs and outputs

The following table inventories definitions across every package Python file,
including public class members. The initializer re-exports these definitions;
it has no additional definitions. Generated dataclass methods, imported helpers
and constants do not require duplicate definition rows under the existing AST
checker contract.
`[src/digitalmodel/residual/__init__.py:L20-L42]`
[scripts/docs/check_agent_pack_functions.py:L1-L10]

| Public symbol              | Inputs and units                                                                                                                             | Output and convention                                                                                                | Evidence                                       |
| -------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------- |
| `Correction`               | `value`: caller's channel unit; `status`, `reason`: strings                                                                                  | Frozen dataclass; default status `active`; escalated values may be raw predictions                                   | [src/digitalmodel/residual/model.py:L40-L54]   |
| `Correction.escalated`     | Stored status                                                                                                                                | Boolean; status differs from `active`                                                                                | [src/digitalmodel/residual/model.py:L53-L54]   |
| `ResidualModel`            | Coefficients, bounds, domain, pair count, fit errors and status                                                                              | Frozen dataclass; direct construction does not perform fit gates                                                     | [src/digitalmodel/residual/model.py:L58-L197]  |
| `ResidualModel.active`     | Stored status                                                                                                                                | Boolean; status equals `active`                                                                                      | [src/digitalmodel/residual/model.py:L84-L85]   |
| `ResidualModel.identity`   | Reason string; optional output bounds in channel units                                                                                       | Inactive identity fallback with `escalate:<reason>` status                                                           | [src/digitalmodel/residual/model.py:L89-L91]   |
| `ResidualModel.fit`        | Equal-shaped measured/predicted arrays; output bounds and bias bound in channel units; dimensionless scale bounds; minimum finite pair count | Affine model with training domain and pre/post RMSE, or an escalated fallback; unequal shapes raise `ValueError`     | [src/digitalmodel/residual/model.py:L94-L155]  |
| `ResidualModel.apply`      | Scalar prediction in the training channel unit                                                                                               | `Correction`; active in-domain output is clipped; escalated output is the raw scalar                                 | [src/digitalmodel/residual/model.py:L158-L173] |
| `ResidualModel.provenance` | Model state                                                                                                                                  | Plain dictionary containing empirical markers, coefficients, bounds, domain, fit errors, pair count, status and note | [src/digitalmodel/residual/model.py:L176-L197] |
| `rmse`                     | Equal-shaped real numeric arrays in the same unit                                                                                       | Float RMSE in that unit; empty arrays give NaN; shapes are checked before subtraction                                | [src/digitalmodel/residual/skill.py:L57-L62]   |
| `correlation`              | Paired real numeric series                                                                                                              | Dimensionless Pearson coefficient; insufficient or constant series give NaN; equal shapes required           | [src/digitalmodel/residual/skill.py:L65-L70]   |
| `skill_gain`               | RMSE before and after in the same unit                                                                                                       | Float `before - after`; positive means error reduction                                                               | [src/digitalmodel/residual/skill.py:L73-L81]   |
| `is_significant`           | RMSE before/after and noise sigma in the same unit                                                                                           | Boolean; gain must strictly exceed noise; invalid noise returns `False`                                              | [src/digitalmodel/residual/skill.py:L84-L96]   |

Table: Public definitions and source-relative definition locators.

| Setting or stored field    | Existing default or meaning                                                                           | Source                                         |
| -------------------------- | ----------------------------------------------------------------------------------------------------- | ---------------------------------------------- |
| `SCALE_MIN`, `SCALE_MAX`   | Dimensionless software bounds, 0.5 and 2.0; engineering suitability is NOT_EVALUATED                  | [src/digitalmodel/residual/model.py:L25-L27]   |
| `BIAS_MAX`                 | 1.0 in the caller's channel unit; not a universal physical limit                                      | [src/digitalmodel/residual/model.py:L28-L28]   |
| `MIN_PAIRS`                | 8 finite pairs; a software gate, not a statistical sample-size qualification                          | [src/digitalmodel/residual/model.py:L29-L30]   |
| `lo`, `hi`                 | Output bounds default to 0.0 and positive infinity; scale/bias defaults are 1.0/0.0                   | [src/digitalmodel/residual/model.py:L65-L68]   |
| Domain and fit errors      | Default domain is unbounded; default errors are NaN and pair count is zero; unfitted status escalates | [src/digitalmodel/residual/model.py:L69-L77]   |
| Bound comparison tolerance | 1e-9 in the existing coefficient comparison; not an engineering allowance                             | [src/digitalmodel/residual/model.py:L137-L140] |

Table: Software defaults; each numeric value is attributed to its implementation.

Measured and predicted channels must use compatible units, signs and aligned
samples. Scale is dimensionless when their units match; bias, domain, clipping
bounds, RMSE, gain and noise sigma use the channel unit. The generic arrays carry
no unit, clock, frame or phase metadata. Fit and metrics exclude pairs with a masked
or boolean entry before float conversion. Fit also filters nonfinite pairs.
Unmasked missing values, including pandas `NA` and Python `None`, become NaN.
Standalone RMSE and correlation return NaN if any such value remains.

`ResidualModel.fit` counts complete pairs across the entire array. There is no
per-column coverage check. A fully missing column contributes zero pairs. The fit
escalates for insufficient pairs only when the total falls below `min_pairs`
(eight by default).

Both input arrays must be rectangular and have the same shape. Only finite
real observations form complete pairs. Text, complex numbers, dates and
durations are invalid. Each row in a nested list or tuple is checked before
stacking, so nanosecond arrays retain their time dtype for validation and
masked entries stay excluded.
[src/digitalmodel/residual/model.py:L114-L136]
[src/digitalmodel/residual/skill.py:L16-L96]

## 3. Method and governing standards

The fit uses NumPy least squares for `measured ≈ scale * predicted + bias`.
Finite pairs are retained, insufficient pairs and constant predictions escalate,
and fitted scale/bias are compared with caller bounds. The fit is rejected when
coefficients exceed those bounds; coefficients are not silently clamped into an
active fit. The active output alone is clipped to the output interval.
[src/digitalmodel/residual/model.py:L114-L155]
[src/digitalmodel/residual/model.py:L158-L173]

RMSE is the square root of the mean squared elementwise error. Correlation
delegates to NumPy's Pearson calculation. Gain is RMSE before minus RMSE after;
`is_significant` implements `gain > noise_sigma` after validating the noise value.
This name denotes the implemented threshold rule, not a statistical hypothesis
test or a calibrated confidence level.
[src/digitalmodel/residual/skill.py:L16-L96]

No governing engineering standard or calibrated physical limit is established
by the package. Provenance explicitly marks the fit as `data_driven`,
`not_a_standard` and `not_cited`; these are metadata statements, not qualification.
[src/digitalmodel/residual/model.py:L176-L197]

## 4. Validated worked examples

Only software arithmetic is checked here. The inputs below are synthetic,
dimensionless fixtures selected for independent hand calculation; they are not
measured observations or engineering acceptance data. Their basis is the
following calculation, with executable checks in
`tests/docs/test_residual_agent_pack.py::test_documented_example_matches_independent_calculation`.

For observed `[0, 0]` and predicted `[3, 4]`, the squared errors are 9 and 16;
their mean is `(9 + 16) / 2 = 12.5`, giving `RMSE = sqrt(12.5)`.
The second prediction `[0, 0]` gives zero error, hence `RMSE = 0` and
`gain = sqrt(12.5) - 0 = sqrt(12.5)`. These are hand-derived expectations,
independent of the implementation's output.

For separate synthetic before/after errors, hand subtraction gives `5 - 3 = 2`,
`5 - 2 = 3` and `5 - 4 = 1`. Against noise sigma 2 the required results are,
respectively, `False`, `True`, `False`: equality does not clear a strict threshold.
All literals in this example come from these synthetic hand calculations.

In the two-column fit below, the first column supplies eight pairs on the line
`measured = 1.5 * predicted + 0.5`. The second supplies none. Together they meet
the default minimum, and the active fit returns `1.5 * 4 + 0.5 = 6.5`. Fitting
the missing column alone leaves zero pairs, so the model escalates and returns
the raw prediction of 4.

```python
import numpy as np

from digitalmodel.residual import ResidualModel, is_significant, rmse, skill_gain

observed = [0, 0]
predicted = [3, 4]
improved = [0, 0]
before = rmse(observed, predicted)
after = rmse(observed, improved)
gain = skill_gain(before, after)
boundary_cases = [(5, 3, 2), (5, 2, 2), (5, 4, 2)]
boundary_gains = [skill_gain(pre, post) for pre, post, noise in boundary_cases]
significant = [is_significant(pre, post, noise) for pre, post, noise in boundary_cases]

x = np.arange(8, dtype=np.int32)
predicted_matrix = np.column_stack((x, x))
measured_matrix = np.column_stack((1.5 * x + 0.5, np.full(x.shape, np.nan)))
pooled = ResidualModel.fit(measured_matrix, predicted_matrix)
missing_only = ResidualModel.fit(measured_matrix[:, 1], predicted_matrix[:, 1])
```

The executable check uses relative tolerance 1e-12 and zero absolute tolerance
for the square-root arithmetic, as specified for this example. It checks exact
Booleans for each threshold case. Neither the zero-error example nor these
threshold comparisons establish forecast validity or measured-data performance.

## 5. QA gates

The package-specific tests run the unchanged AST checker against the real pack,
resolve the registry pointer and execute the fenced example above against the
public interface. The drift test first checks copied packages, then adds a new
public class/member in a nested source file and separately renames a documented
definition. Nonzero checker exits and directional diagnostics are required for
both copies; the real package's file digests are checked for preservation.
[tests/docs/test_residual_agent_pack.py]
[scripts/docs/check_agent_pack_functions.py:L76-L193]

The existing residual tests check synthetic fit recovery, held-out error
reduction, escalation, clipping, plain-value provenance and generic-array reuse.
Passing these checks supports software behavior for those fixtures; it does not
qualify arbitrary input data or the output interval.
[tests/residual/test_residual_model.py]

The source-locator guard checks every locator in this pack against a real file
and its line count; the table guard checks every table row against its header.
`tests/docs/test_residual_agent_pack.py::test_all_source_locators_resolve`
`tests/docs/test_residual_agent_pack.py::test_tables_preserve_every_cell`

Detection checks used by the section-6 sweep:

- E: `tests/docs/test_residual_agent_pack.py::test_empty_and_constant_series_limits`.
- B: `tests/docs/test_residual_agent_pack.py::test_documented_example_matches_independent_calculation`.
- F: `tests/residual/test_residual_model.py::test_fit_out_of_bounds_escalates_and_applies_identity`.
- S: `tests/residual/test_residual_model.py::test_insufficient_pairs_escalates`.
- O: `tests/residual/test_residual_model.py::test_out_of_domain_query_escalates`.
- C: `tests/residual/test_residual_model.py::test_apply_active_clips_to_output_bounds`.
- P: `tests/residual/test_residual_model.py::test_provenance_marks_data_driven_not_cited`.
- G: `tests/residual/test_residual_model.py::test_fit_recovers_known_scale_bias`.

Required verification routes:

```text
PYTHONPATH=src uv run --no-project --with pytest python -m pytest tests/residual tests/docs/test_residual_agent_pack.py tests/docs/test_agent_pack_functions.py tests/test_main_module_routing.py -q -rA -p no:cacheprovider
python scripts/docs/check_agent_pack_functions.py --pack src/digitalmodel/residual/docs/agent-pack.md
```

Basetemp and log output are directed to scratch when executing these commands.
Routing-test results are reported separately from residual/checker results;
distribution metadata and optional dependency availability affect that root.
`[src/digitalmodel/__main__.py:L51-L68]`
`[src/digitalmodel/__main__.py:L117-L120]`

## 6. Known failure modes and pitfalls

sweep: 21 found

The sweep covers all three package Python files at the source basis above.
Each row below is one reviewed failure mode or default/conversion group; labels
refer to the existing checks listed in section 5, with their limits stated here.
Untested cases are recorded in issue pending (1); no implementation change is
implied by this inventory.

```text
rg -n --glob '*.py' 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970|int\(|float\(|dtype=float|MIN_PAIRS|SCALE_MIN|SCALE_MAX|BIAS_MAX|_tol|unit|cache|write' src/digitalmodel/residual
```

| Condition | Existing behavior and limitation | Evidence | Detection check |
| --- | --- | --- | --- |
| Empty RMSE inputs | Returns NaN rather than zero error | [src/digitalmodel/residual/skill.py:L60-L61] | E |
| Empty, singleton or constant correlation series | Returns NaN; correlation skill is unavailable | [src/digitalmodel/residual/skill.py:L68-L69] | E |
| Mismatched metric shapes | RMSE and correlation raise ValueError | [src/digitalmodel/residual/skill.py:L48-L70] | E and `test_correlation_uses_corresponding_cells` |
| Nonfinite metric inputs | Standalone metrics retain unmasked NaNs; invalid errors must not qualify a gain | [src/digitalmodel/residual/skill.py:L16-L96] | `test_nullable_observations_fit_only_complete_pairs` |
| Invalid noise | Boolean, negative or nonfinite sigma returns `False` for valid RMSEs | [src/digitalmodel/residual/skill.py:L84-L96] | B and `test_boolean_noise_cannot_establish_significance` |
| Empty/short fit | Returns inactive identity with an insufficient-pairs reason | [src/digitalmodel/residual/model.py:L127-L128] | E, S |
| Constant predicted training series | Returns inactive identity rather than a fitted slope | [src/digitalmodel/residual/model.py:L129-L130] | E |
| Discarded nonfinite training pairs | The total can meet the minimum even when a column has no complete pairs | [src/digitalmodel/residual/skill.py:L48-L54] [src/digitalmodel/residual/model.py:L124-L128] | B and `test_nullable_observations_fit_only_complete_pairs` |
| Coefficient bounds exceeded | Stores a rejected fit, escalates and returns raw predictions on application | [src/digitalmodel/residual/model.py:L137-L146] [src/digitalmodel/residual/model.py:L165-L166] | F |
| Out-of-domain query | Returns an escalated raw input rather than a clipped correction | [src/digitalmodel/residual/model.py:L169-L171] | O |
| Nonfinite active query | Returns an escalated raw input which may itself be nonfinite | [src/digitalmodel/residual/model.py:L167-L168] | no detection check exists; issue pending (1) |
| Invalid caller controls | Fit checks ordered output and scale limits, finite nonnegative bias limit and positive integer pair count | [src/digitalmodel/residual/model.py:L94-L155] | `test_invalid_fit_limits` |
| Direct dataclass construction | Can bypass fit gates; an `active` status alone does not establish qualification | [src/digitalmodel/residual/model.py:L40-L91] | no detection check exists; issue pending (1) |
| Provenance mistaken for retained evidence | State dictionary has no dataset digest or held-out validation record | [src/digitalmodel/residual/model.py:L176-L197] | P checks empirical markers only; no detection check exists for retained evidence; issue pending (1) |
| Software bounds and pair defaults | Scale/bias limits and minimum pairs are software defaults without engineering qualification; initializer only re-exports them | [src/digitalmodel/residual/model.py:L26-L30] [src/digitalmodel/residual/model.py:L74-L76] [src/digitalmodel/residual/model.py:L101-L103] | F, S check rejection; no detection check exists for engineering suitability; issue pending (1) |
| Zero, identity and unbounded defaults | Default bias, output floor and pair count are zero; unbounded domains and NaN fit errors do not establish a trained model | [src/digitalmodel/residual/model.py:L65-L77] [src/digitalmodel/residual/model.py:L89-L91] [src/digitalmodel/residual/model.py:L99-L100] | no detection check exists for all default fields; issue pending (1) |
| Caller array/scalar conversion | Fit and metrics reject text, complex numbers and time arrays, including nested time arrays | [src/digitalmodel/residual/model.py:L114-L123] [src/digitalmodel/residual/model.py:L164-L164] [src/digitalmodel/residual/skill.py:L16-L54] | `test_non_numeric_observations_cannot_become_real_pairs`, `test_time_arrays_refused_before_stacking`, `test_nested_observations_keep_masks_and_missing_values` |
| Internal count/result conversion and clipping | Casts operate on in-memory counts or arithmetic results; clipping can conceal a large pre-clip output | [src/digitalmodel/residual/model.py:L126-L136] [src/digitalmodel/residual/model.py:L172-L173] [src/digitalmodel/residual/skill.py:L62-L81] | G, B check ordinary arithmetic; C checks clipping |
| Coefficient comparison tolerance | Floating comparison tolerance is a software boundary choice, not an engineering allowance | [src/digitalmodel/residual/model.py:L138-L139] | no detection check exists for tolerance-edge cases; issue pending (1) |
| Nonfinite fitted coefficients | A fallback branch exists; the earlier bounds check can also reject these coefficients | [src/digitalmodel/residual/model.py:L137-L148] | no detection check exists; issue pending (1) |
| Unit/alignment assumptions | Generic arrays carry no unit or sample-alignment metadata; compatible channel units and aligned pairs are caller obligations | [src/digitalmodel/residual/model.py:L94-L112] [src/digitalmodel/residual/skill.py:L16-L96] | no detection check exists; issue pending (1) |

Table: Software limits; missing results are distinct from true zero error.

No swallowed exception, record-skipping `continue`, `return None`, empty-container
error return, epoch default or cache write is present in the package Python files.
The initializer re-exports the software defaults without a second implementation.
`[src/digitalmodel/residual/__init__.py:L20-L42]`

Empty/constant behavior is executed in
`tests/docs/test_residual_agent_pack.py::test_empty_and_constant_series_limits`.
These are software limits, with no forecast-validity implication.

## 7. Lessons log

- Gain equal to the noise floor is not significant under the implemented rule;
  preserve exact Boolean checks around that boundary.
  [src/digitalmodel/residual/skill.py:L84-L96]
- Check the correction status before using its value: escalation returns raw
  input and does not promise output clipping.
  [src/digitalmodel/residual/model.py:L158-L173]
- An empirical fit's self-described provenance does not supply independent
  measured evidence or a standards basis.
  [src/digitalmodel/residual/model.py:L176-L197]

## 8. Maintenance and qualification responsibility

The maintainer will keep the pack inventory and registry pointer consistent with
the package. Engineering acceptance requires qualified measured data, units,
physical bounds, a governing use case and an independent review criterion;
those inputs are NOT_EVALUATED by this documentation change.

Consumer policy remains outside the generic spine. The inspected adapter uses
`max(corrected, raw)` for its decision quantity, so a lower tracking estimate
does not reduce that adapter's raw decision demand. This route was inspected as
source only; adapter integration and physical suitability were not tested here.
[src/digitalmodel/drilling_riser/response_correction.py:L83-L112]

## 9. Dependencies and implementation inventory

| Source file   | Role and dependencies                                                                                      | Inspection boundary                                                                                  | Evidence |
| ------------- | ---------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------- | --- |
| `__init__.py` | Public re-exports from `model` and `skill`                                                                 | Complete file; no additional function/class definitions; export list includes the software constants | `[src/digitalmodel/residual/__init__.py:L1-L42]` |
| `model.py`    | NumPy, standard-library dataclasses/math/typing and local RMSE; private `_escalate` formats status strings | Complete file; public definitions appear in section 2                                                | [src/digitalmodel/residual/model.py:L1-L197]   |
| `skill.py`    | NumPy metrics, pandas nulls and shared numeric validation                                                | Complete file; metric definitions appear in section 2                                                | [src/digitalmodel/residual/skill.py:L1-L96]    |

Table: Complete package Python source inventory at the source basis above.

The generic package performs no file I/O or solver invocation. The initializer's
reference to future cross-domain reuse is not proof of an implemented consumer.
The inspected response adapter imports and fits `ResidualModel` directly.
`[src/digitalmodel/residual/__init__.py:L1-L42]`
[src/digitalmodel/drilling_riser/response_correction.py:L61-L80]

## 10. Coverage and open items

| Test root/file                            | Observations supported by its assertions                                                                                                                    | Limit                                                                                           |
| ----------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------- |
| `tests/residual/test_residual_model.py`   | Fit recovery, synthetic interior holdout gain, bounds/short-fit/domain escalation, clipping, provenance, no citation imports and generic-array correction   | Synthetic regression fixtures; no measured-data qualification                                   |
| `tests/docs/test_residual_agent_pack.py`  | Real inventory, registry resolution, added/stale copied-source rejection, independent example arithmetic, empty/constant behavior, numbered-section form, every source locator and table cell | Software/documentation consistency |
| `tests/docs/test_agent_pack_functions.py` | Existing checker calibration, class-member inventory, exports, source locators, nested definitions and CLI status                                           | AST inventory does not check engineering correctness                                            |
| `tests/test_main_module_routing.py`       | General module/console-script routing, file/unknown-argument dispatch and help behavior                                                                     | Not a residual workflow or forecast test; environment-dependent results are reported separately |

Table: Inspected test files and supported observations; execution counts accompany the PR.

| Item                                   | Status and evidence needed                                                                                           |
| -------------------------------------- | -------------------------------------------------------------------------------------------------------------------- |
| Forecast/field validity                | NOT_EVALUATED; independent measured data and case-specific error criteria are absent                                 |
| Physical limits and sample sufficiency | NOT_EVALUATED; channel-specific bounds and a justified sample/coverage criterion are required                        |
| Statistical significance/confidence    | NOT_EVALUATED; the noise threshold is a software comparison, not a confidence model                                  |
| Consumer integration                   | NOT_EVALUATED; only the cited response-adapter import, fit and decision sites were inspected; its tests were not run |
| Wider routing/dependencies             | NOT_EVALUATED beyond the named routing tests; no repository-wide or licensed-solver execution is claimed             |
| Sibling modules                        | NOT_EVALUATED; seismic and uncertainty remain in the open parent issue                                               |

Table: Open qualification and scope boundaries.

## Continual improvement

Quantify the effect of missing observations on held-out forecast skill across operating conditions.
