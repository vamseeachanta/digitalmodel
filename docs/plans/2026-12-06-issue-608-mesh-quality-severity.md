# Plan for #608: severity rule for mesh quality gates

> Status: draft for adversarial review
> Complexity: T2
> Issue: https://github.com/vamseeachanta/digitalmodel/issues/608
> Basis: engineering-basis ruling recorded 6 Dec 2026 (item 8)

## Scope and basis

The ruling sets three rules for the pre-solve mesh quality gate:

1. Any zero-area or degenerate panel gives FAIL, unconditionally.
2. `max_panels = 50000`, `max_aspect_ratio = 10` and `element_size_tolerance = 0.5` become caller policy. They are kept as documented screening defaults labelled "no source".
3. A breach of a screening threshold reports WARN, not FAIL.

The count-of-passed-checks rule that currently sets the overall status will be replaced by these rules. The plan is limited to the severity rule, the threshold labelling and the caller-policy entry point. It supersedes the severity sections of `docs/plans/2026-05-15-issue-608-orcawave-mesh-quality-gates.md`. The gate already runs during packaging and `validate-spec`, so no new command is proposed.

The existing status token `WARNING` (used by `quality_gates.py`, `cli.py` and the tests) will be kept as the WARN level, so downstream consumers of `mesh_quality_report.json` do not break.

## Current state on main (verified at ce89ccd5)

- `src/digitalmodel/hydrodynamics/diffraction/geometry_quality.py:64-70`: `GeometryQualityChecker.__init__` defaults `max_panels=50000`, `min_aspect_ratio=0.1`, `max_aspect_ratio=10.0`, `element_size_tolerance=0.5`. No basis is recorded for any of them.
- `geometry_quality.py:226`: a second panel-count threshold, `num_panels < 100`, is hard-coded and has no basis either.
- `geometry_quality.py:108-123`: degenerate (zero-area) panels are counted inside `check_watertightness`, so they share one pass/fail flag with duplicate nodes and open edges (`:148`).
- `geometry_quality.py:112` and `:117-119`: the area test uses only the first three nodes of a panel, against an absolute threshold of `1e-10`. A quad whose first three nodes are collinear but whose fourth node is not is reported as degenerate although its area is non-zero.
- `geometry_quality.py:417-423`: overall status is PASS when 5 of 5 checks pass, WARNING when at least 3 pass, otherwise FAIL. A mesh whose only defect is zero-area panels loses one check (watertightness) and scores WARNING. A mesh with no degenerate panel but three screening breaches scores FAIL.
- `geometry_quality.py:267-268`: aspect ratio is `max_edge / min_edge`, which is never below 1, so `min_aspect_ratio = 0.1` (`:273`) never triggers.
- `geometry_quality.py:455`: the recommendation "Target aspect ratios between 0.5 and 2.0" has no source and cannot be met by a ratio defined as max/min.
- `geometry_quality.py:473-476`: `export_report` labels a watertightness failure `FAIL`, although diffraction hull meshes are open at the waterline by design (see `quality_gates.py:8-11`).
- `src/digitalmodel/hydrodynamics/diffraction/quality_gates.py:6-11`: the module docstring documents the count rule ("fewer than 3 of 5 checks pass").
- `quality_gates.py:204`: `run_mesh_quality_gate` always builds `GeometryQualityChecker()` with the defaults. A caller cannot set thresholds.
- `quality_gates.py:219-234`: when the report is FAIL, every collected issue (including screening issues) goes to `blocking`; otherwise every issue goes to `warnings`.
- `quality_gates.py:203`: `MeshPipeline().load` raises on unreadable files. This gap and the unchecked `.fdf` path are tracked in #4641 and are not part of this plan.
- Callers of the changed functions:
  - `src/digitalmodel/hydrodynamics/diffraction/mesh_packaging.py:327-334` (`run_mesh_quality_gate`) and `:343-349` (`enforce_quality_gates`) inside `package_spec_meshes` (`:214-220`).
  - `src/digitalmodel/hydrodynamics/diffraction/spec_converter.py:254-273` (`check_mesh_quality`), used by `cli.py:559-580` (`validate-spec`).
  - `package_spec_meshes` is called from `spec_converter.py:132-138`, `orcawave_runner.py:411-417`, and indirectly from `cli.py:519` and `cli.py:856`.
  - `GeometryQualityChecker` is re-exported at `src/digitalmodel/hydrodynamics/diffraction/__init__.py:88-89`.
  - Tests: `tests/hydrodynamics/diffraction/test_geometry_quality.py`, `test_quality_gates.py`, `test_gdf_header_compat.py:68-70`, and `tests/hydrodynamics/hull_library/test_curvature_screen.py:493-519`.
- Existing test fixture `BAD_GDF` (`tests/hydrodynamics/diffraction/test_quality_gates.py:35-51`) has no zero-area panel. It scores FAIL on main only through the count rule (sliver aspect ratio, two panels, open edges).

## Proposed change

1. **Separate degenerate detection** (`geometry_quality.py:108-123`). A new method `check_degenerate_panels(nodes, panels) -> tuple[int, list[str]]` will compute each panel's area as the magnitude of the polygon vector area over all distinct vertex indices, after dropping the repeated last index of a triangle stored as a quad (the convention already handled at `:131-135`). A panel will count as degenerate when it has fewer than three distinct vertex indices or when its area is below `1e-10`. The `1e-10` value is retained from `:119` as a numerical zero test, not as an engineering threshold. `check_watertightness` will keep reporting the degenerate count in its issue list so `test_degenerate_panels_detected` (`test_geometry_quality.py:210-213`) keeps its meaning.
2. **New report fields** (`GeometryQualityReport`, `geometry_quality.py:25-58`): `degenerate_panel_count: int = 0`, `degenerate_issues: list[str]`, and `screening_thresholds: dict[str, dict]`. Each entry of `screening_thresholds` will hold `value` and `basis`, with `basis` set to `"no source"` for every default. `total_checks` will become 6.
3. **Caller policy for thresholds** (`geometry_quality.py:64-83`). The constructor will keep the three ruled defaults (`max_panels`, `max_aspect_ratio`, `element_size_tolerance`) and add `min_panels: int | None = None` with no numeric default, replacing the literal at `:226`, because ruling 8 covers only the three named values. When `min_panels` is not supplied, the low-count check reports `NOT_EVALUATED (no caller value)`, emits no advisory and never affects the status. A module constant `SCREENING_DEFAULTS` will record each of the three default values with the basis `"no source"` and the note "screening default; caller policy". When a caller passes a value, the recorded basis will be `"caller policy"`. `min_aspect_ratio` will be kept for API stability and documented as inactive for the max/min ratio definition.
4. **Replace the overall status rule** (`geometry_quality.py:417-423`):
   - FAIL when `degenerate_panel_count > 0`, regardless of any other check.
   - Otherwise WARNING when any of watertightness (open edges, duplicate nodes), normals, panel count, aspect ratio or element size reports an issue.
   - Otherwise PASS.
   `passed_checks` will stay as an informational count and will no longer set the status. Open edges, duplicate nodes and inconsistent normals are not ruled on; they stay at WARN, which matches the current outcome for open-waterline meshes.
5. **Report export** (`geometry_quality.py:463-503`): add a `degenerate_panels` section with status `FAIL` or `PASS`, change the watertight section status to `WARNING`, and add `screening_thresholds`. Remove the uncited recommendation at `:455`.
6. **Gate verdict** (`quality_gates.py:163-242`):
   - `run_mesh_quality_gate` will accept a keyword `checker: GeometryQualityChecker | None = None` and use `GeometryQualityChecker()` only when none is passed (`:204`).
   - On FAIL, `blocking` will hold only `report.degenerate_issues` plus any curvature blocking. Screening and watertightness issues will go to `warnings` (`:219-234`).
   - The module docstring (`:6-11`) will describe the new rule.
7. **Pass-through for callers**: `SpecConverter.check_mesh_quality` (`spec_converter.py:254-273`) and `package_spec_meshes` (`mesh_packaging.py:214-220`, call at `:333`) will accept an optional `quality_checker` keyword and forward it. The defaults keep current call sites (`spec_converter.py:132-138`, `orcawave_runner.py:411-417`, `cli.py:519`, `cli.py:856`, `cli.py:561`) unchanged in signature.
8. **Fixture update**: `BAD_GDF` (`test_quality_gates.py:35-51`) will gain a third panel with zero area, with the panel count line changed to 3. This keeps the blocking tests (`:86-91`, `:117-129`, `:143-149`) exercising a real FAIL condition under the new rule. The sliver-only mesh will move to a new constant `SLIVER_GDF` for the WARN test.

## Tests, red then green

All tests named below are new unless marked "updated".

| Test (file) | Red on main because | Green after |
| --- | --- | --- |
| `TestOverallStatus::test_zero_area_panel_alone_fails` (`tests/hydrodynamics/diffraction/test_geometry_quality.py`) | Fixture: a flat plate of at least 100 triangles with consistent normals, plus one collinear triangle (edge lengths 0.5, 0.5, 1.0; aspect ratio 2). Only watertightness fails, so the count rule gives 4 of 5 and status WARNING. | Change 4 gives FAIL because the degenerate count is 1. |
| `TestOverallStatus::test_same_plate_without_degenerate_panel_warns` (same file) | Control, green on main (WARNING). | Still WARNING; shows the FAIL comes only from the degenerate panel. |
| `TestOverallStatus::test_screening_breaches_warn_not_fail` (same file) | Fixture: the `BAD_GDF` geometry as arrays (two disjoint panels, sliver aspect ratio about 10000). Watertightness, panel count and aspect ratio fail, so the count rule gives 2 of 5 and status FAIL. | No degenerate panel, so status is WARNING. |
| `TestOverallStatus::test_low_panel_count_needs_caller_value` (same file) | Fixture: a closed 12-panel box. On main `num_panels < 100` adds the advisory with no basis. | With no `min_panels`, the report records the low-count check as NOT_EVALUATED and adds no advisory; with `min_panels=20`, the advisory appears and the status is WARNING, not FAIL. |
| `TestCheckDegenerate::test_quad_with_collinear_first_three_nodes_not_degenerate` (same file) | `:112` uses only the first three nodes, so a non-zero-area quad is reported as degenerate. | Change 1 uses the full polygon area; no degenerate issue. |
| `TestCheckerInit::test_screening_defaults_labelled_no_source` (same file) | `GeometryQualityReport` has no `screening_thresholds` attribute. | Every default in the report has basis `"no source"`; a caller-set value has basis `"caller policy"`. |
| `TestExportReport::test_export_marks_degenerate_fail_and_watertight_warning` (same file) | Export has no `degenerate_panels` section and labels watertight `FAIL` (`:474`). | Section present; watertight labelled `WARNING`. |
| `TestGateVerdicts::test_zero_area_panel_blocks_gate` (`tests/hydrodynamics/diffraction/test_quality_gates.py`) | GDF fixture: 100 quads forming an open plate plus a quad `[a, m, b, b]` with `m` the midpoint of `a`-`b`. The gate returns WARNING. | Gate returns FAIL; `blocking` names the degenerate panel and contains no screening issue. |
| `TestGateVerdicts::test_sliver_mesh_without_degenerate_panels_warns` (same file) | `SLIVER_GDF` with `curvature=False` returns FAIL through the count rule. | Returns WARNING; `blocking == []`. |
| `TestGateVerdicts::test_caller_checker_overrides_screening_defaults` (same file) | `run_mesh_quality_gate` has no `checker` keyword (TypeError). | The caller's thresholds are applied and echoed with basis `"caller policy"`. |
| `TestValidateSpecQuality::test_validate_spec_exits_nonzero_on_zero_area_panel` (same file) | `validate-spec` prints `[QUALITY WARN]` and exits 0 for the zero-area fixture. | Prints `[QUALITY FAIL]` and exits 1. |
| `test_bad_mesh_fails`, `test_bad_mesh_blocks_conversion`, `test_machine_readable_report_written_on_fail`, `test_bad_mesh_blocks_run` (updated, same file) | Not red. They pass on main through the count rule. | Still pass, because the updated `BAD_GDF` holds a zero-area panel. |

Existing tests that must stay green unchanged: `test_legit_open_waterline_mesh_warns_not_blocks` (`test_quality_gates.py:80-84`), `test_check_mesh_quality_reports_per_mesh` (`:172-175`), `test_fixture_passes_quality_gate_structure` (`test_gdf_header_compat.py:68-70`), and the HullProd gate tests (`test_curvature_screen.py:493-519`).

## Acceptance criteria

- A mesh with at least one zero-area or degenerate panel returns FAIL from `GeometryQualityChecker.generate_report` and from `run_mesh_quality_gate`, whatever the other checks report. Packaging and `validate-spec` block on it.
- A mesh with no degenerate panel never returns FAIL from the geometry checks; screening breaches return WARNING. HullProd POOR reliability and GDF structural errors keep their current blocking behaviour.
- `mesh_quality_report.json` records every screening threshold with its value and basis (`"no source"` for defaults, `"caller policy"` for caller values).
- A caller can set every screening threshold through `run_mesh_quality_gate`, `SpecConverter.check_mesh_quality` and `package_spec_meshes`.
- The count-of-passed-checks rule is absent from code and docstrings.
- All tests in the table pass; the listed existing tests stay green.

## Out of scope and still blocked

- Unreadable meshes raising instead of returning FAIL, and `.fdf` validation: #4641.
- CLI flags and `RunConfig` fields for screening thresholds. Library callers get the policy hook here; CLI exposure will be a follow-up issue.
- Panels-per-wavelength and non-planarity checks proposed in the earlier plan. Both would need a cited source or a basis ruling before they gate anything.
- Severity of open edges, duplicate nodes and inconsistent normals beyond WARN, and the 10 % normals message at `geometry_quality.py:201-202`. These are not ruled on.
- The HullProd curvature gate (`quality_gates.py:68-105`), whose blocking rule belongs to #2170.

## Risks

- The `1e-10` zero-area test is absolute, in squared mesh length units. A mesh in millimetres with a genuine sliver could pass or fail differently from the same mesh in metres. The plan keeps the existing value and records it as a numerical tolerance; a scale-relative test would need its own basis.
- If the optional HullProd extra is installed, slivers may still block through the curvature gate. The WARN tests pass `curvature=False` so they test only the ruled checks.
- The GDF reader merges coincident vertices (`src/digitalmodel/hydrodynamics/bemrosetta/mesh/gdf_handler.py:150-154`). The gate-level red fixture relies on the midpoint vertex staying distinct, which holds because its coordinates differ. This has not been run.
- Meshes that FAIL on main only through the count rule will start to pass with WARNING. Users who relied on that block for slivers will now see a warning only. This follows from the ruling and will be stated in the change log.

Generated with Claude Code
