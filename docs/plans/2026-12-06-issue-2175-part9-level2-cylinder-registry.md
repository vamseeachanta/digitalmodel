# Plan for #2175: Part 9 intake wired to the Level 2 FAD through a cylinder-solution registry

> Status: draft for adversarial review
> Complexity: T2
> Issue: https://github.com/vamseeachanta/digitalmodel/issues/2175
> Basis: engineering-basis ruling recorded 6 Dec 2026 (item 2)

## Scope and basis

The ruling (item 2) directs:

- API 579-1/ASME FFS-1, 2007 (2nd edition) governs, because the full text is held.
- BS 7910:2013+A1:2015 is a cross-check only.
- The plate functions `newman_raju_k` and `reference_stress_surface_flaw` may not stand in for cylinder solutions; the prohibition at `part9_inspection.py:72-74` stays.
- Cylinder solutions only; NOT_EVALUATED where none is implemented.

This plan covers the smallest slice: the inspection intake will feed a Level 2 evaluator that looks up an explicit cylinder-solution registry. The registry will ship empty, so every case on main after this change returns NOT_EVALUATED with a named reason. The slice establishes the gates, the registry contract, the citation requirement and the edition labels; it adds no stress-intensity, reference-stress, residual-stress or partial-safety-factor numbers.

The Level 2 FAD curve and its cut-off are located in the held 2007 text at para. 9.4.3.2 STEP 13.1, Figure 9.20 and Eq. (9.30); the cut-off rule by material category is Figure 9.20 note 2. The note 4 option (Eq. (9.31) when Lr(max) is unity) is not adopted (desk ruling 6 Dec 2026): Eq. (9.31) gives a higher f(Lr) than Eq. (9.30) over part of the range (by 0.4 % at Lr 0.5 and 5.8 % at Lr 0.9), so Eq. (9.30) is used for every category. Their values are not reproduced in this plan. Where another clause is needed (partial safety factors, Annex C and Annex D solutions), it will be supplied from the held 2007 text at implementation, and the code will carry a `Citation` sidecar (`digitalmodel.citations.schema.Citation`, `code_id`, `publisher`, `revision="2007"`, `section`, `wiki_path`) checked fail-closed by `validate_citation` at calculation time.

## Current state on main (verified at ce89ccd5)

`src/digitalmodel/asset_integrity/part9_inspection.py`:

- `:9-10` docstring: "API 579-1/ASME FFS-1 (2016), Part 9 and (2007), Annexes C/D/E remain qualification requirements. The annex crosswalk to later editions is unverified."
- `:62-83` `METHOD_REQUIREMENTS`, seven entries. Editions: `fad` "2016" (`:63`), `partial_safety_factors` "2016" (`:66`), `annex_c_k` "2007" (`:69`), `annex_d_reference_stress` "2007" (`:72`), `annex_e_residual` "2007" (`:75`), `growth` "2016" (`:78`), `published_example` "2016" (`:81`).
- `:72-74` the prohibition: "A geometry-matched reference-stress solution is required; plate stress and uncracked pressure stress shall not substitute for a cylinder solution."
- `:215-227` `_applicability_flags`: always emits `STANDARD_METHODS_UNQUALIFIED`, `ANNEX_C_SOLUTION_UNQUALIFIED`, `EDITION_CROSSWALK_UNQUALIFIED` (`:216` comment: "The requirements mix 2007 annexes and 2016 Part 9; no edition mapping is qualified").
- `:230-271` `assess_inspection(data, *, as_of=None)`: returns `verdict "NOT_EVALUATED"`, `acceptable None`, `kr None`, `lr None` (`:260`), seven NOT_EVALUATED checks (`:252-255`).
- `:30` geometry shapes `cylinder`, `sphere`, `plate`, `other`; `:135-136` a cylinder or sphere requires `geometry.inside_radius_mm`.

`src/digitalmodel/asset_integrity/part9_workflow.py`:

- `:14-46` `_report` builds the FFSReport sections; `:49-74` `router(cfg)` calls `assess_inspection` (`:56`) and stores the result at `cfg["api579_part9_crack_fad"]` (`:73`).

`src/digitalmodel/asset_integrity/assessment/crack_fad.py`:

- `:59-61` `lr_max`, docstring cites BS 7910 Cl. 7.3.2.
- `:92-111` `fad_curve_api579_level2`; `:101` source line: "API 579-1/ASME FFS-1 Part 9 Level 2 (2016) = BS 7910 Level 2A generic curve". No 2007 citation sidecar is attached.
- `:117` `newman_raju_k` (flat plate) and `:179` `reference_stress_surface_flaw` (flat plate, BS 7910 Annex P per `:37-38`); both are re-exported by `src/digitalmodel/asset_integrity/assessment/__init__.py:21-22`.
- `:42-45` states that a thin cylinder is assessed on its wall as a plate in the separate BS 7910 tracer (`assess_crack_like_flaw`).

Citation contract: `src/digitalmodel/citations/schema.py:40-77` `Citation` (non-empty `code_id`, `publisher`, `revision`, `section`, `wiki_path` under `wikis/`); `:141-180` `validate_citation` raises `CitationResolutionError` when the knowledge-base page is missing or its frontmatter `code_id`, `publisher` or `revision` disagree. `src/digitalmodel/asset_integrity/hull_wastage_screen.py:95-104` is the in-repo pattern (caller-passed citation, optional `wiki_root`, validation per use).

Callers and consumers of the changed functions:

- `assess_inspection`: `part9_workflow.py:56`; `tests/asset_integrity/test_part9_inspection.py` (throughout).
- `router`: `src/digitalmodel/engine.py:830-833` (basename `api579_part9_crack_fad`); `digitalmodel.workflow_api.run_workflow` through `docs/registry/workflows.yaml:1344-1354`; `tests/asset_integrity/test_part9_workflow.py`; `tests/workflows/test_durable_workflows.py:1799-1810`.
- `fad_curve_api579_level2`: no production caller on main; its only callers are `tests/asset_integrity/test_fad_curves.py:32`, `:76-77` and `:88-90` (f(0.5) pinned at 0.9582). The new evaluator will be the first Part 9 caller, and its signature will not change.

Tests pinning current behaviour that this plan changes: `tests/asset_integrity/test_part9_inspection.py:224-229` (`test_an_edition_label_cannot_qualify_methods`, expects `EDITION_CROSSWALK_UNQUALIFIED` for "2007") and `:232-243` (`test_annex_references_use_the_edition_of_the_lettered_annexes`, expects "2016" for four checks). `test_durable_workflows.py:1803` and `test_part9_inspection.py:212` expect exactly 7 checks; this plan keeps 7.

History: main history restarts at 5d3f3c9f; a tree diff from the stop-note commit 8c09f59a to ce89ccd5 shows no change to `part9_inspection.py`, `part9_workflow.py` or `crack_fad.py`. Open pull requests 4564 and 4598 touch only `tests/asset_integrity/test_pipeline_defect_screen.py` and `tests/asset_integrity/test_crack_inspection_policy.py` (changed-file lists read); no overlap.

## Proposed change

1. `part9_inspection.py:9-10`: docstring states that API 579-1/ASME FFS-1 2007 (2nd edition) governs Part 9 and Annexes C, D and E, and that BS 7910:2013+A1:2015 is a cross-check only.
2. `part9_inspection.py:62-83`: the edition of every `METHOD_REQUIREMENTS` entry becomes "2007". The `fad` reason (`:64-65`) will state that `crack_fad.fad_curve_api579_level2` is used only after its equation and cutoff are confirmed against the 2007 text and carried by a 2007 citation. The `annex_d_reference_stress` reason at `:72-74` stays verbatim. The number of checks stays 7.
3. `part9_inspection.py:215-218`: `EDITION_CROSSWALK_UNQUALIFIED` is emitted only when the requested `standard_edition` is not "2007"; the comment at `:216` is replaced accordingly. `STANDARD_METHODS_UNQUALIFIED` and `ANNEX_C_SOLUTION_UNQUALIFIED` stay unconditional while the registry is empty.
4. New module `src/digitalmodel/asset_integrity/part9_level2.py`:
   - `SolutionKey = tuple[str, str, str]` for `(geometry.shape, flaw.orientation, flaw.position)`.
   - `CylinderSolution` protocol: `key`, `citations: tuple[Citation, ...]` (each `code_id` for API 579-1, `revision == "2007"`), and `evaluate(observed, partial_safety_factors) -> SolutionPoint(lr, kr, applicability_flags)`. Partial-safety-factor application lives inside a registered solution, because the procedure is part of the held 2007 text and will be implemented with the first registered solution.
   - `CYLINDER_SOLUTIONS: Mapping[SolutionKey, CylinderSolution] = MappingProxyType({})`. The registry ships empty.
   - `register_check(solution)`: rejects a key whose shape is not `"cylinder"` and a citation whose revision is not "2007".
   - `evaluate_level2(intake_result, inspection, *, level2_inputs=None, solutions=CYLINDER_SOLUTIONS, wiki_root=None) -> dict`. Gates, in order, each returning `{"status": "NOT_EVALUATED", "reason": <code>, ...}`:
     1. `INTAKE_INCOMPLETE` when `measurement_sufficiency.status` is not `COMPLETE_FOR_REVIEW`.
     2. `GEOMETRY_NOT_CYLINDER` for `sphere`, `plate` and `other` (no plate or sphere solution is offered in this workflow).
     3. `NO_REGISTERED_CYLINDER_SOLUTION` when the key is absent from `solutions`.
     4. `PARTIAL_SAFETY_FACTORS_NOT_SUPPLIED` when `level2_inputs.partial_safety_factors` (a mapping with non-empty `source` text and finite positive named `values`) is absent or invalid. No default factor and no unity factor is assumed.
     5. `FAD_CURVE_CITATION_NOT_SUPPLIED` when `level2_inputs.fad_curve_citation` is absent, and `ValueError` when it is present but not API 579-1 revision "2007".
     6. `MATERIAL_CATEGORY_NOT_SUPPLIED` when `level2_inputs.material_category` is absent or is not one of the categories of Figure 9.20 note 2 (including the category for unknown strain-hardening characteristics). No default category is assumed.
   - When every gate passes, the evaluator calls `validate_citation` on the FAD-curve citation and on each solution citation (fail-closed; `CitationResolutionError` propagates), calls `solution.evaluate`, computes `f(Lr)` with `crack_fad.fad_curve_api579_level2` and the cut-off with a new `lr_max_2007(material_category, yield_mpa, ultimate_mpa)` in `part9_level2.py`, which implements Figure 9.20 note 2 from the held 2007 text with a 2007 `Citation` (flow/yield is used only for the note's "other materials" category). Eq. (9.30) is used for every category; the note 4 option is not adopted (see Scope and basis). `crack_fad.lr_max` (BS 7910 Cl. 7.3.2) is not called. It returns `{"status": "POINT_EVALUATED", "lr", "kr", "f_lr", "lr_max", "inside_envelope": kr <= f_lr and lr <= lr_max, "citations", "applicability_flags"}`.
   - The module will not import `newman_raju_k`, `reference_stress_surface_flaw` or `assess_crack_like_flaw`.
5. `part9_workflow.py:56-73`: after `assess_inspection`, the router will attach `result["level2_fad"] = evaluate_level2(result, cfg["part9_inspection"], level2_inputs=cfg.get("part9_level2"))`. The top-level `verdict`, `acceptable`, `kr` and `lr` stay `NOT_EVALUATED` / `None` in every case in this slice, because the `published_example` check remains unqualified. `_report` (`:14-46`) gains a "Level 2 FAD" section showing status and reason.
6. `examples/workflows/api579-part9-crack-fad/input.yml:10`: `standard_edition` changes from `'2016'` to `'2007'`. The example has no `part9_level2` block, so its Level 2 result is NOT_EVALUATED with `NO_REGISTERED_CYLINDER_SOLUTION`.
7. FAD curve edition label: `crack_fad.py:92-111` implements the Eq. (9.30) curve of the held 2007 text, so its edition labels at `crack_fad.py:30` and `:101` change from "(2016)" to the held 2007 edition, citing para. 9.4.3.2 STEP 13.1, Figure 9.20 and Eq. (9.30). The cut-off line in that docstring is not presented as the 2007 rule, which comes from step 4. At implementation the equation is still compared term by term with the held text; if any difference remains, the evaluator will not call the function, returns `FAD_CURVE_EDITION_MISMATCH`, and a follow-up issue is filed.

## Tests, red then green

New file `tests/asset_integrity/test_part9_level2.py`. Inputs reuse the synthetic `inspection` fixture pattern of `test_part9_inspection.py:36-60`; all numbers are synthetic. Tests 1 to 10 fail on main because `digitalmodel.asset_integrity.part9_level2` does not exist (ImportError at collection); the reason each passes is given per test.

1. `test_cylinder_registry_ships_empty`: `len(CYLINDER_SOLUTIONS) == 0` and the mapping is read-only. Passes after step 4.
2. `test_unregistered_cylinder_case_is_not_evaluated`: complete cylinder intake, longitudinal external-surface flaw; status NOT_EVALUATED, reason `NO_REGISTERED_CYLINDER_SOLUTION`. Passes after step 4.
3. `test_non_cylinder_geometry_is_not_evaluated`: parametrized over `sphere`, `plate`, `other`; reason `GEOMETRY_NOT_CYLINDER`, including when an injected registry holds a solution under the same orientation and position. Passes after step 4.
4. `test_plate_functions_are_never_called`: monkeypatches `crack_fad.newman_raju_k`, `crack_fad.reference_stress_surface_flaw` and `crack_fad.assess_crack_like_flaw` to raise; runs every shape and orientation, with and without an injected cylinder solution; no call occurs. Passes after step 4.
5. `test_level2_module_does_not_import_plate_functions`: AST scan of `part9_level2.py` finds none of the three names. Passes after step 4.
6. `test_incomplete_intake_is_not_evaluated`: empty inspection; reason `INTAKE_INCOMPLETE`. Passes after step 4.
7. `test_missing_partial_safety_factors_are_not_evaluated`: injected synthetic cylinder solution, no factors (and, separately, factors without `source` text or with a non-finite value); reason `PARTIAL_SAFETY_FACTORS_NOT_SUPPLIED`. Passes after step 4.
8. `test_fad_curve_citation_must_be_2007`: absent citation gives `FAD_CURVE_CITATION_NOT_SUPPLIED`; a citation with revision "2016" or a different `code_id` raises `ValueError`; `register_check` rejects a solution citation with revision "2016" and a key whose shape is `plate`. Passes after step 4.
9. `test_unresolvable_citation_fails_closed`: all gates satisfied, `wiki_root` pointing at an empty temporary directory; `CitationResolutionError` is raised rather than a result. Passes after step 4.
10. `test_injected_solution_reaches_level2_fad_curve`: temporary knowledge-base page with frontmatter matching a synthetic 2007 citation; injected solution returning Lr 0.5 and Kr 0.4 with yield 250 MPa and ultimate 400 MPa. Hand check: f(0.5) = (1 - 0.14 x 0.25)(0.3 + 0.7 exp(-0.65 x 0.015625)) = 0.95817. Material category: unknown strain hardening; `lr_max` equals that category's Figure 9.20 note 2 value from the citation-bound table, and the test asserts it is not the BS 7910 flow/yield value (250 + 400)/(2 x 250) = 1.3. Status POINT_EVALUATED, `inside_envelope` True. With Kr 0.99, `inside_envelope` False. The returned citations equal the injected ones. Passes after step 4.
10b. `test_unity_cutoff_categories_use_eq_9_30`: parametrized over Figure 9.20 note 2 categories a) and f); `lr_max` is 1.0 from the citation-bound table; f(0.5) = 0.95817 by Eq. (9.30), not Eq. (9.31); a point with Lr 1.05 and Kr 0.1 is outside the envelope (`inside_envelope` False); and `crack_fad.lr_max` (the BS 7910 flow/yield route, 1.3 for the synthetic 250/400 MPa inputs) is never called (monkeypatched to raise). Passes after step 4.
10a. `test_missing_material_category_is_not_evaluated`: all other gates satisfied, no `material_category` (and, separately, an unlisted category); reason `MATERIAL_CATEGORY_NOT_SUPPLIED`, and `crack_fad.lr_max` is never called (monkeypatched to raise). Passes after step 4.

Changed tests in `tests/asset_integrity/test_part9_inspection.py`:

11. `test_annex_references_use_the_edition_of_the_lettered_annexes` (`:232-243`), renamed `test_every_method_requirement_uses_the_governing_2007_edition`: expects "2007" for all seven checks, and its `EDITION_CROSSWALK_UNQUALIFIED` assertion for "2007" at `:240-242` inverts to absent. Fails on main because `:63`, `:66`, `:78` and `:81` carry "2016". Passes after steps 2 and 3.
12. `test_an_edition_label_cannot_qualify_methods` (`:224-229`): for "2016", "2021" and "unverified" expects `EDITION_CROSSWALK_UNQUALIFIED`; for "2007" expects the flag absent while every check stays NOT_EVALUATED and `STANDARD_METHODS_UNQUALIFIED` remains. The "2007" case fails on main because `:217-218` always emits the flag. Passes after step 3.

New test in `tests/asset_integrity/test_part9_workflow.py`:

13. `test_router_attaches_level2_result_without_changing_the_verdict`: example input through `router`; `result["level2_fad"]["status"] == "NOT_EVALUATED"`, reason `NO_REGISTERED_CYLINDER_SOLUTION`, top-level `verdict` NOT_EVALUATED, `kr` and `lr` None, and the report HTML contains the Level 2 reason. Fails on main because the router adds no `level2_fad` key. Passes after step 5.

Existing tests expected to stay green without edits: `test_durable_workflows.py:1799-1810` (7 checks, NOT_EVALUATED, `kr is lr is None`); `test_part9_workflow.py:84-101` (`not envelope.provenance.get("standard_revisions")`, since the example passes no citation); `test_part9_workflow.py:113-138` (result hash independent of report date); `tests/asset_integrity/test_fad_curves.py` and `test_crack_fad.py` (`crack_fad.py` unchanged).

Verification command: `uv run pytest tests/asset_integrity/test_part9_level2.py tests/asset_integrity/test_part9_inspection.py tests/asset_integrity/test_part9_workflow.py "tests/workflows/test_durable_workflows.py::test_workflow_registry[api579-part9-crack-fad]" tests/asset_integrity/test_fad_curves.py tests/asset_integrity/test_crack_fad.py -q`.

## Acceptance criteria

- Every `METHOD_REQUIREMENTS` entry names edition 2007; the plate-substitution prohibition text at `part9_inspection.py:72-74` is unchanged.
- The Level 2 evaluator returns NOT_EVALUATED with a named reason for incomplete intake, non-cylinder geometry, an unregistered cylinder case, missing partial safety factors and a missing FAD-curve citation; the shipped registry is empty.
- No Part 9 code path calls `newman_raju_k`, `reference_stress_surface_flaw` or `assess_crack_like_flaw` (tests 4 and 5).
- Any citation the evaluator relies on is API 579-1 revision 2007 and is validated fail-closed.
- The workflow verdict, `acceptable`, `kr` and `lr` remain NOT_EVALUATED / None; the 13 red tests pass and the listed existing tests stay green.

## Out of scope and still blocked

- Annex C cylinder stress-intensity solutions and Annex D cylinder reference-stress solutions: none is registered in this slice. Each later registration needs the held 2007 text, a citation sidecar, its validity range as applicability flags, and an independently reproducible check value. The licensed tables themselves cannot be copied into this public repository; a later plan will decide how influence coefficients are supplied (for example as caller-supplied data with a source locator).
- Part 9 partial safety factors: caller-supplied in this slice and applied only by a registered solution; no factor values ship.
- Annex E residual stress and the plasticity-interaction treatment, crack growth, remaining life and leak-before-break.
- Golden tests against the 2007 Part 9 worked examples; the `published_example` check stays NOT_EVALUATED and keeps the overall verdict NOT_EVALUATED.
- BS 7910:2013+A1:2015 cross-check of an evaluated point: deferred until a cylinder solution is registered.
- `crack_fad.py:42-45` (plate-on-wall treatment in the separate BS 7910 tracer): not edited here; a follow-up issue will restrict the tracer statement so it cannot be read as a Part 9 method.
- Sphere geometry: NOT_EVALUATED under the cylinder-only ruling.

## Risks

- With an empty registry the slice adds no numerical capability; its value is the enforced gate order and the fail-closed citation path. Reviewers should confirm this is the intended first slice before any solution is registered.
- If any term of the 2007 Eq. (9.30) curve differs from `fad_curve_api579_level2`, step 7 blocks the POINT_EVALUATED path with `FAD_CURVE_EDITION_MISMATCH`. The cut-off no longer depends on `crack_fad.lr_max`; a wrong material category is a caller input error that the result records with its source.
- Changing the example edition label to "2007" alters the rendered example report text; no committed report output exists, so no retained artefact needs regeneration.

Generated with Claude Code
