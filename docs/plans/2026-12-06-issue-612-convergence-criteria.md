# Plan for #612: caller-set convergence criteria and mesh-variant comparison

> Status: draft for adversarial review
> Complexity: T2
> Issue: https://github.com/vamseeachanta/digitalmodel/issues/612
> Basis: engineering-basis ruling recorded 6 Dec 2026 (item 7)

## Scope and basis

The ruling makes convergence tolerances caller inputs per output quantity (added mass, damping, excitation, RAO), with no defaults:

- The tool reports the convergence measure.
- The verdict is NOT_EVALUATED when no tolerance is given.
- The outlier rule is caller-set too.

The plan builds the part of #612 that applies this ruling and can be built and tested offline, without a licensed OrcaWave host and without #611:

- a criteria model;
- a defined convergence measure;
- a comparison of mesh variants held as in-memory `DiffractionResults` objects;
- a verdict per quantity and component;
- a machine-readable and tabular report.

It does not add a solver run, a result reader or a CLI command. The plan supersedes the comparison and tolerance parts of `docs/plans/2026-05-15-issue-612-orcawave-convergence-sensitivity-workflow.md`.

## Current state on main (verified at ce89ccd5)

- `src/digitalmodel/hydrodynamics/diffraction/convergence_study_schema.py:99-126`: `ConvergenceStudy` holds mesh, frequency-grid and heading-grid axes and parses YAML through `_UniqueKeySafeLoader` (`:41-53`). It has no tolerance, comparison-metric, baseline or outlier field.
- `convergence_study_schema.py:141-176`: `expand_study` builds the Cartesian case list and requires a caller cap with no default (`:153-154`). This is the same "no default" pattern the ruling asks for.
- `src/digitalmodel/hydrodynamics/diffraction/output_schemas.py:375-393`: `DiffractionResults` has `raos`, `added_mass`, `damping` and `hydrostatics`, plus `phase_convention` and `unit_system` (`:392-393`). It has no excitation field, so excitation cannot be compared from this object.
- `output_schemas.py:117-124`: `RAOComponent` holds magnitude and phase (degrees) as `[nfreq x nheading]` arrays with frequency and heading data.
- `output_schemas.py:225-231`: `HydrodynamicMatrix` is 6 x 6 per frequency and carries `source` as `"solver"`, `"placeholder"` or `"unknown"`.
- `src/digitalmodel/hydrodynamics/diffraction/convergence_compare.py` and `tests/hydrodynamics/diffraction/test_convergence_compare.py` are absent. So are `orcawave_convergence.py` and the `orcawave-convergence` command named in the earlier plan.
- Prior art for the measure: `src/digitalmodel/solvers/mystran/convergence.py:29` defines the successive relative change `|v_i - v_{i-1}| / |v_i|`. Two parts of that module are not reused, because they conflict with the ruling:
  - it substitutes a denominator of 1.0 when the value is zero (`:52`);
  - it defaults `tolerance = 0.01` (`:32`).
- #611 (result export and postprocess contract) is OPEN. No run manifest or per-case result reader exists on main.

## Proposed change

1. **New module** `src/digitalmodel/hydrodynamics/diffraction/convergence_compare.py`. It will import only `numpy`, `pydantic` and `yaml` by package name. `output_schemas.py` (standard library and numpy only) and the YAML loader in `convergence_study_schema.py` will be loaded by file path relative to the module's own location, through `importlib.util.spec_from_file_location` under private module names, as `test_convergence_study_schema.py` loads the schema; the `digitalmodel.hydrodynamics.diffraction` package `__init__`, which imports the runner modules, therefore never runs. Because a file-loaded class differs from the package class, inputs will be validated by attribute (duck typing), not `isinstance`, so `DiffractionResults` built through the package import are accepted. The module will open no data files, detect no solver and will not be imported by the package `__init__`.
2. **Criteria model** (in that module):
   - `ConvergenceQuantity` enum with `ADDED_MASS`, `DAMPING`, `EXCITATION` and `RAO`.
   - `OutlierRule`, a frozen model with one required field, `max_growth_ratio`: a strict, finite float above zero.
   - `ConvergenceCriteria`, frozen with `extra="forbid"`:
     - `tolerances: dict[ConvergenceQuantity, float]`, empty by default. Each value is a strict, finite float above zero. No numeric default exists for any quantity.
     - `outlier_rule: OutlierRule | None = None`.
     - `ConvergenceCriteria.from_yaml(text)` parses through the same duplicate-key-rejecting loader.
3. **Convergence measure** (documented in the module docstring as a definition, not a criterion). Mesh variants are compared in the caller's declared order. For each component c and each successive pair (k-1, k):

   `m_k(c) = max |Q_k(c) - Q_{k-1}(c)| / max |Q_k(c)|`

   Both maxima are taken over all frequencies (and headings for RAO). Components:
   - added mass and damping: the six diagonal terms (i, i) over frequency;
   - RAO: the six DOFs, compared as complex values `magnitude * exp(i * phase)`, with phase converted from degrees.

   Off-diagonal coupling terms are excluded, because their reference magnitude can be near zero. When `max |Q_k(c)|` is zero the measure is undefined and is reported as `None`, never replaced by a fallback denominator.
4. **Verdict per component**:
   - `NOT_EVALUATED` with a stated reason when any of these holds:
     - no tolerance is given for the quantity;
     - fewer than two variants are supplied;
     - the last-pair measure is undefined;
     - either variant holds a matrix with `source == "placeholder"`;
     - the quantity is excitation, which is absent from `DiffractionResults` (reason cites #611).
   - `CONVERGED` when the last-pair measure is less than or equal to the caller tolerance.
   - `NOT_CONVERGED` otherwise.

   Per-quantity aggregate:
   - `NOT_CONVERGED` if any component is `NOT_CONVERGED`;
   - otherwise `NOT_EVALUATED` if any component is `NOT_EVALUATED`;
   - otherwise `CONVERGED`.

   Measures are always reported, with or without a tolerance.
5. **Outliers**. With an `OutlierRule`, a pair k (k at least 2) is flagged when `m_k > max_growth_ratio * m_{k-1}`, that is, when refinement increases the change. Without a rule, or with fewer than three variants, outlier status is `NOT_EVALUATED`.
6. **Input checks**. `compare_mesh_variants(variants: Sequence[tuple[str, DiffractionResults]], criteria: ConvergenceCriteria) -> ConvergenceReport` will raise `ValueError` when variants differ in:
   - frequency arrays;
   - heading arrays;
   - `unit_system`;
   - `phase_convention`;
   or when labels repeat. These are caller errors, not verdicts.
7. **Report**. `ConvergenceReport` will provide `to_dict()` (JSON-serialisable; echoes the criteria, with tolerances absent shown as `null`) and `to_rows()`. Each row will hold quantity, component, pair labels, measure, tolerance (`"not given"` when absent) and verdict, for tabular output. Every output (the dict, each row and the module's text summary) will state the measure by name: `measure_definition = "relative max change between successive variants"`, because the measure is a plan-chosen definition and not a ruled criterion.
8. **Callers affected**. None on main: the module is new, and `convergence_study_schema.py` is only read from, not changed. Its private `_UniqueKeySafeLoader` will be imported. If review prefers, it can be made public as `UniqueKeySafeLoader` in the same change, with the schema module keeping the old name as an alias.

## Tests, red then green

All tests are new, in `tests/hydrodynamics/diffraction/test_convergence_compare.py`. Every test is red on main first because `convergence_compare` does not exist (`ModuleNotFoundError`). The column below states the behaviour each test pins once the module exists. Fixtures are synthetic `DiffractionResults` with two frequencies and two headings. Every diagonal term and RAO magnitude is a constant per variant, so measures can be computed by hand. Tolerance values in tests are test inputs only and carry no engineering meaning.

| Test | Behaviour pinned |
| --- | --- |
| `test_criteria_have_no_default_tolerances` | `ConvergenceCriteria()` has empty `tolerances` and `outlier_rule is None`; no field default is numeric. |
| `test_tolerance_rejects_nonpositive_nonfinite_and_bool` | `0`, `-1`, `nan`, `inf`, `True` and `"0.01"` are rejected for each quantity. |
| `test_criteria_yaml_rejects_unknown_and_duplicate_keys` | Unknown keys and repeated keys fail, matching the study schema loader. |
| `test_verdict_not_evaluated_without_tolerance` | Three variants (100, 110, 111) with no tolerances: every quantity is `NOT_EVALUATED`, and measures are still reported (0.090909 and 0.009009 for added mass). |
| `test_measure_is_successive_relative_max_change` | Measures equal `10/110` and `1/111` to 1e-12. |
| `test_converged_within_caller_tolerance` | Added-mass tolerance 0.01 gives `CONVERGED`; 0.005 gives `NOT_CONVERGED`. Damping with no tolerance stays `NOT_EVALUATED` in the same report. |
| `test_excitation_not_evaluated_pending_611` | An excitation tolerance is supplied; the verdict is still `NOT_EVALUATED` with a reason naming the missing excitation data and #611. |
| `test_zero_reference_is_not_evaluated` | All-zero component values give measure `None` and `NOT_EVALUATED`, never `CONVERGED`. |
| `test_placeholder_matrices_not_evaluated` | A variant with `source="placeholder"` matrices gives `NOT_EVALUATED` for added mass and damping. |
| `test_single_variant_not_evaluated` | One variant: no measures, every verdict `NOT_EVALUATED`. |
| `test_rao_phase_change_detected` | Equal magnitudes with a 90 degree phase change give a non-zero RAO measure. |
| `test_outliers_not_evaluated_without_rule` | No rule: outlier status `NOT_EVALUATED`. |
| `test_outlier_flagged_by_caller_rule` | Variants 100, 110, 140 with `max_growth_ratio=1.0` flag the second pair (0.2143 > 0.0909). |
| `test_grid_or_convention_mismatch_raises` | Differing frequencies, headings, `unit_system` or `phase_convention` raise `ValueError`. |
| `test_report_round_trips_to_json` | `json.dumps(report.to_dict())` succeeds; absent tolerances appear as `null`. |
| `test_every_output_states_the_measure` | `to_dict()["measure_definition"]` and every row's `measure_definition` equal "relative max change between successive variants". |
| `test_measure_is_ratio_of_maxima_not_other_norms` | Frequency-varying fixture: one added-mass diagonal over two frequencies, coarse variant [10, 1], fine variant [11, 2]. Stated measure max|dQ| / max|Q_fine| = 1/11 = 0.090909. Other definitions give different values: maximum of per-frequency ratios 1/2 = 0.5, L2 ratio sqrt(2)/sqrt(125) = 0.126491, coarse-variant denominator 1/10 = 0.1. The test asserts 0.090909 and that it differs from each alternative. |
| `test_package_built_results_are_accepted` | `DiffractionResults` created through the package import are accepted by the file-loaded comparer (duck typing). |
| `test_compare_module_is_solver_free` | Loading the module by file path in a fresh process leaves no `digitalmodel.` module and no `OrcFxAPI` module in `sys.modules`, and touches no file. Modelled on `test_study_schema_import_and_expansion_are_solver_free` (`tests/hydrodynamics/diffraction/test_convergence_study_schema.py:308-312`). |

Existing schema tests (`test_convergence_study_schema.py`) are not modified and will stay green.

## Acceptance criteria

- No convergence tolerance or outlier threshold has a default anywhere in the new module.
- Every output states the measure as "relative max change between successive variants".
- With no tolerance for a quantity, the report gives the measures and the verdict `NOT_EVALUATED`; it never gives `CONVERGED`.
- With a caller tolerance, the verdict follows the documented measure and rule, and the report echoes the tolerance used.
- Excitation is always `NOT_EVALUATED` until #611 lands an excitation field.
- Outlier flags appear only under a caller-set rule.
- All tests in the table pass offline, with no OrcaWave installation.

## Out of scope and still blocked

Blocked on #611:
- reading per-case OrcaWave results into `DiffractionResults`;
- the run manifest that ties a case directory to its results;
- excitation comparison;
- any `orcawave-convergence` CLI that reads run directories.

Blocked on a licensed host:
- running the cases.

Offline, but not part of this ruling:
- dry-run creation of one package directory per study case from `expand_study` and `package_spec_meshes` (`src/digitalmodel/hydrodynamics/diffraction/mesh_packaging.py:214`). This needs neither #611 nor a licence and will be planned as its own slice.

Not ruled:
- hydrostatics and warning comparison, and plots;
- frequency-grid and heading-grid sensitivity measures (comparison across grids needs interpolation, which needs its own basis);
- off-diagonal coupling terms and caller selection of components;
- runtime and memory warnings, for which no calibration source is held (`docs/domains/orcawave/notes/run_time.md` holds observations only).

## Risks

- The measure is a definition chosen here (relative L-infinity change between successive variants). A reviewer may require a different norm or a comparison against the finest variant. Making the measure caller-selectable would be a later change; the report states the definition in use.
- The successive-pair rule assumes the caller declares mesh variants from coarse to fine. The module cannot check refinement order, because panel counts are not part of `DiffractionResults`. The docstring will state the assumption.
- Constant fixtures cannot tell the stated measure from other norms; the frequency-varying fixture below separates them.
- The same defect class (an uncited default tolerance, and a zero-denominator fallback) exists in `src/digitalmodel/solvers/mystran/convergence.py:32` and `:52`. It is outside this issue and is tracked in #4646.

Generated with Claude Code
