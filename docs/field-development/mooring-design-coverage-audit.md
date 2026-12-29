# Mooring design coverage audit

**PARTIAL overall.** The minimum breaking load (MBL) pilot emits an **ABS**
citation for a supplied dynamic maximum. The DNV-OS-E301 label in the issue
is stale. The strongest evidence is for line geometry, arithmetic and citation
validation. No audited path reproduced an entire failure incident. In particular,
the damaged equilibrium check omits peak loads immediately after a break.

Of [40 seeds](#seed-to-code-map), 17 have a partial code match and 23 are
gaps. Ten have tested proxies. The [pilot tests](#pilot-measurement) reached
96.3% combined statement and branch coverage in the design module, yet the
[workflow loses the citation's source sibling](#what-the-pilot-actually-returns).

[Issue #1809](https://github.com/vamseeachanta/digitalmodel/issues/1809) ·
[Parent #1804](https://github.com/vamseeachanta/digitalmodel/issues/1804) ·
Production code at `3e756cd15`, 2026-12-17. Test counts include the regressions
added with this audit.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-17 | Clarify existing drift and recoil proxies, remove the polyester implication, identify the catenary length defect and replace an unsupported arrangement adjective. |

## How to read the ratings

- **STRONG** means the stated operation has an executable path, documented assumptions and tests with an independent check or failure case.
- **PARTIAL** means a narrower calculation, proxy, fixture or incomplete provenance covers part of the claim.
- **GAP** means the required behavior was absent, explicitly refused or unsupported by evidence.

Ratings apply to the named operation only. They do not confer standards approval.
The audit traced mooring, catenary, anchor, E301 and 2SK references under `src/digitalmodel`
through their callers, engine routes, examples and tests. Related modules are
grouped by calculation. The review excludes riser-only mechanics, general hull
hydrodynamics, unrelated rigging and plot-only helpers. Tests used local inputs.
No licensed OrcaFlex solve was run.

## Pilot and citation infrastructure

| Scope | Rating | Exposed API and method | Standards and citation | Tests, documentation and failure boundary |
|---|---|---|---|---|
| [Preliminary line geometry](../../src/digitalmodel/orcaflex/mooring_design.py) | PARTIAL | `solve_catenary` returns `CatenaryResult`. `MooringLineDesign.total_length` and `estimate_catenary` use `MooringLineSegment` lengths and the submerged weight of each segment. `calculate_pretension` combines horizontal and vertical forces. | Classical static catenary with weight in N/m and tension in kN. No standards sidecar. | Docstrings specify units. Tests check reach by hand. Tests reject a short line, low pretension and unknown material. With 100 m depth, 120 m line, 1,000 N/m and 500 kN pretension, the solver reported 300 m suspended: an unphysical result exceeding the available line length. The missing length constraint also invalidates the anchor radius; tracked in #4278, finding 5. `calculate_pretension` ignores its depth argument and was unexecuted in the pilot suite. |
| [Materials and layout](../../src/digitalmodel/orcaflex/mooring_design.py) | PARTIAL | `MooringPattern`, `SegmentMaterial`, `MooringMaterialProperties`, `SyntheticRopeStiffness`, `SyntheticRopeProperties`, `MOORING_MATERIAL_LIBRARY`, `estimate_line_length`, `SpreadMooringConfig.generate_layout`, `TurretMooringConfig.generate_layout` | Docstrings name 2SK, E301 and E302. No `Citation` for material values, scope or the 10% length allowance. | Tests cover spacing, taut radius, zero reach and impossible depth. Spread radius uses the spread depth and the nested line segments. Turret spacing ignores `angular_spread` and `turret_radius`. CALM is an enum choice without a dedicated layout here. |
| [Raw and factored strength](../../src/digitalmodel/orcaflex/mooring_design.py) | STRONG for the two dynamic screens | `check_mbl`, `check_mbl_with_safety_factor`, `get_intact_safety_factor`, `get_damaged_safety_factor` on `MooringLineDesign` | Raw ratio is uncited. The configured factor path returns one ABS citation. | [Raw worked example](../examples/mooring-explicit-factor-check.md) and [factored input](../../examples/workflows/mooring-design-mbl/input.yml). A supplied maximum applies to every material. Repeated material keys collapse into one result. No line-loss simulation. |
| [Schema](../../src/digitalmodel/citations/schema.py) | STRONG for record identity | Frozen `Citation` and `CitedValue`, `validate_citation`, `CitationValidationError`, `CitationResolutionError` | Defines and validates records. Supplies no factors or emissions of its own. | Validator docstring and [fixture tests](../../tests/citations/test_schema.py) cover construction, paths, missing pages and revision drift. No incident model applies here. Section contents and source ownership remain unchecked. |
| [Registry](../../src/digitalmodel/citations/registry.py) and [resolver](../../src/digitalmodel/citations/resolver.py) | STRONG for configured factor lookup | `MooringCondition`, `get_mooring_safety_factor`, `get_anchor_safety_factor`, `resolve_wiki_base`, `resolve_wiki_path` | Validated `CitedValue` for four ABS line cases. A separate DNV screening value covers foundations. | Condition docstrings and [registry tests](../../tests/citations/test_registry.py) cover all four condition and analysis combinations, unknown cases and metadata errors. [Resilience tests](../../tests/unit/marine_ops/test_mooring_resilience.py) exercise the foundation lookup. |
| [Workflow serialization](../../src/digitalmodel/orcaflex/mooring_workflow.py) | PARTIAL | `MooringMBLWorkflow.router` via `run_workflow("mooring-design-mbl")` | Serializes citations and lifts revision metadata into provenance. Loses the required source sibling. | [Workflow tests](../../tests/workflow_api/test_run_workflow_mooring_mbl.py) check a repeatable result, provenance and the reserved `mooring` route. The [golden result](../../tests/workflow_api/goldens/mooring_mbl.json) shows the reduced fields. |
| [OrcaFlex skill](../../.claude/skills/engineering/orcaflex-agents/orcaflex/SKILL.md) | PARTIAL for workflow guidance | Prompts for layout, batch runs and tension analysis. No callable API. | Lists API RP 2SK. A storm prompt names DNV-ST-F201. Neither demonstrates an E301 calculation or emits a citation. | Includes a turret prompt and API snippets. The `src/modules` batch path is stale. No executable skill test or seed replay found. |

### What the pilot actually returns

The issue's `calc-citation-contract.md` lives outside this checkout. Its rules
2–8 require a resolvable source, a separate citation record, validation during
calculation and source routing. The implementation changed in
[#4252](https://github.com/vamseeachanta/digitalmodel/pull/4252). This supersedes
both the issue's DNV attribution and the preliminary observation of zero callers.
The [OrcaFlex knowledge pack](../../src/digitalmodel/orcaflex/docs/agent-pack.md)
also describes the older DNV attribution.

1. **Select the analysis basis.** The registry's dynamic intact/damaged pair is
   1.67/1.25 and its quasi-static pair is 2.00/1.43. These match the mobile and
   permanent design environmental condition (DEC) rows in the
   [ABS Guide for Position Mooring Systems, April 2022, §3/7.7, Table 3, p. 36](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/offshore/292-position-mooring-systems/position-mooring-guide-apr22.pdf#page=37).
   Damaged means one broken line at new equilibrium. The pilot selects only
   dynamic rows. It does not select separate transient, terminal or fibre-rope
   criteria.
2. **Resolve and validate.** `_resolve_sf_for_condition` calls the registry.
   `validate_citation` reads frontmatter and compares `code_id`, `publisher`
   and `revision` against `ABS-POSITION-MOORING`, `ABS` and `2022-04`.
   The [test page](../../tests/citations/fixtures/knowledge/wikis/engineering-standards/wiki/standards/abs-position-mooring.md)
   proves fixture resolution only. A missing page or mismatched field raises
   `CitationResolutionError` with the code ID, including on an override.
   The section locator and numerical value are outside this comparison.
3. **Inspect the numeric result and sidecar separately.** `check_mbl` returns
   `T / MBL`. The factored method passes only when unrounded
   `T × SF / MBL < 1`, then reports four-decimal ratios under `results`. A synthetic chain at
   60% MBL gives 1.002 (fail) intact and 0.75 (pass) damaged for the same input.
   This isolates factor selection. Actual damaged demand must be supplied separately.
   An explicit change to the factor takes precedence. The note records both values.
4. **Check the exceptions.** With no resolvable wiki base, the factored method
   warns once per condition and returns `citations=[]` with the field factor.
   The two getters require a citation and raise. An invalid configured location
   propagates an error. Passing this checkout's root explicitly returned
   `page_missing` because it has a wiki tree but lacks the ABS page. Passing
   `tests/citations/fixtures` resolved both conditions.
5. **Check routing end to end.** The Python sidecar holds one `Citation` with
   `source_sibling="generic"` and `source_project=None`. Schema construction
   checks their form. The validator does not compare sibling identity to the
   resolved target. `_citation_to_dict` retains ID, publisher, revision, section,
   wiki path and note, dropping both routing fields. **GAP for rule 8 on the
   serialized route.** The golden test currently preserves that omission.

## Standards and theory cross-check

| Question | Rating | Evidence and limit |
|---|---|---|
| DNV-OS-E301 line strength | GAP | The registry distinguishes pretension and environmental partial factors in its commentary. Neither the pilot nor the scalar `MooringDesigner` checks implement that split with consequence-class selection. `get_anchor_safety_factor` cites `DNV-OS-E301` revision `2021-07` for a representative foundation screen only. |
| API RP 2SK line strength | PARTIAL | [Code checks](../../src/digitalmodel/orcaflex/code_check_engine.py) identify 2005 and §7.2 Table 5 (corrected from §6.2 Table 1 under #5703). `APIRP2SKInput.required_safety_factor` maps operating/extreme and accidental cases to scalar dynamic factors and refuses the temporary case, which Table 5 does not cover. `check_mooring_api_2sk` compares achieved factor with the required value using `>=`. No edition selector, quasi-static branch or `Citation`. The [API catalogue](https://www.api.org/-/media/files/publications/2025-catalog/2025_pubs%20catalog.pdf#page=10) lists a fourth edition dated February 2024. Agreement of two numbers with ABS cannot validate an API clause. |
| R1 standards evidence | PARTIAL | The [R1 research note](https://github.com/vamseeachanta/digitalmodel/issues/1805#issuecomment-6115053802) distinguishes verified catalogue entries from unverified methods. No `docs/standards/mooring-inventory.yaml` at this revision. DNV edition applicability and API factor tables remain unverified here. |
| R2 method evidence | PARTIAL | The [academic index](../research/mooring-academic-references.md#topic-to-source-cross-reference) links catenaries to M13/M2 and M3, damping to M14–M16, rope behavior to M19–M22, anchors to M7/M9 and M26–M29, counting to M34–M36 and chain fatigue to M37–M40. These are comparison targets. In particular M3 identifies the book but does not verify the pilot's chapter locator. No dedicated 2SK Annex C basis was established in R2. |

## Related calculation paths

Each row gives the entry point, its documented scope and an example or test.
“None” in the citation column means no structured `Citation` found on the
identified output. Source strings, report references and input provenance are
useful evidence but do not by themselves meet the pilot contract.

### System design and loads

| Module and public API | Rating | Method and citation | Documentation, tests and failure limits |
|---|---|---|---|
| [Marine catenary](../../src/digitalmodel/marine_ops/marine_analysis/catenary/solver.py) · `CatenarySolver.solve` | STRONG for suspended lines | Elastic 2D boundary value problem in N. None. | Documents both spans and EA. [Reference and friction tests](../../tests/marine_ops/marine_engineering/catenary/) include rejection of nonzero seabed friction. The [engineering package](../../src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/__init__.py) re-exports this solver. The five historical copies are absent. |
| [Subsea catenary](../../src/digitalmodel/subsea/mooring_analysis/catenary.py) · `CatenaryAnalyzer.solve_catenary`, `solve_for_horizontal_tension`, `calculate_stiffness`, `check_touchdown` | STRONG for touchdown geometry | Uniform inextensible line with prescribed horizontal tension in kN. E301 named, no citation. | Assumptions in method docstring. [Geometry](../../tests/subsea/mooring_analysis/test_catenary_geometry.py) and [unit tests](../../tests/subsea/mooring_analysis/test_mooring_analysis_unit.py) cover reach, stiffness and buoyant-line rejection. Not interchangeable with the suspended-line solver. |
| [Subsea models](../../src/digitalmodel/subsea/mooring_analysis/models.py), [designer](../../src/digitalmodel/subsea/mooring_analysis/designer.py) · `get_material`, `DesignLoadCase.safety_factor_required`, `MooringDesigner.analyze_all_conditions` | PARTIAL | Computes environmental loads and applies a dynamic multiplier to line estimates. `analyze_damaged_condition` drops one line and scales demand by `N/(N−1)`. E301 label on scalar factors, none cited. | [Unit tests](../../tests/subsea/mooring_analysis/test_mooring_analysis_unit.py) cover intact, one matching failure ID and refused transients. No cascade or transient survivor peaks. [FPSOMooringWorkflow.router](../../src/digitalmodel/subsea/mooring_analysis/fpso_workflow.py) screens an intact spread in the `fpso-spread-mooring` example. |
| [Offline case review](../../src/digitalmodel/mooring_analysis_workflow.py) · `build_case_table`, `catenary_screen`, `linear_offset`, `assess_case`, `render_report` | STRONG for review | Spread and turret cases, eight headings, intact and damaged. Caller supplies criteria. Source text only. | [Tests](../../tests/subsea/test_generic_mooring_workflow.py) verify stiffness, stale metrics and exclusion of removed lines. Missing criteria stay unevaluated. No built-in E301/2SK limits. |
| [MoorPy adapter](../../src/digitalmodel/subsea/mooring_analysis/moorpy_adapter.py) · `solve_single_line` and [wind platform equilibrium](../../src/digitalmodel/marine_ops/fowt_quasi_static/mooring.py) · `mooring_system`, `equilibrate`, `line_results` | STRONG for static equilibrium | Prescribed ends in SI or system equilibrium with a removed line. No E301/2SK sidecar. | [Single-line example](../domains/mooring/moorpy-single-line.md), [input tests](../../tests/subsea/mooring_analysis/test_moorpy_input_validation.py) and [three-line tests](../../tests/marine_ops/fowt_quasi_static/test_mooring.py) including two survivors. No failure transient. |
| [Full FPSO workflow](../../src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py) · `FPSOMooringFullWorkflow.router` | PARTIAL | Spectrum, environmental loads, static equilibrium and MBL/top tension. None. | [Worked case](../../examples/workflows/fpso-mooring-full/) and engine registry test. Static equilibrium does not supply the pilot's dynamic maximum. |
| [Environmental matrix](../../src/digitalmodel/orcaflex/environment.py), [sweeps](../../src/digitalmodel/orcaflex/batch_parametric.py) and [statistics](../../src/digitalmodel/orcaflex/postprocessor.py) · `EnvironmentalMatrix.generate_all_cases`, `ParametricStudy.generate_case_matrix`, `process_multi_seed` | PARTIAL | Associated extremes and simplified return-period scaling, parameter combinations and simulation statistics. E301/2SK references, no sidecar. | [Environment](../../tests/orcaflex/test_environment.py), [matrix](../../tests/orcaflex/test_batch_parametric.py) and [statistics](../../tests/orcaflex/test_postprocessor.py) tests. Can vary period and heading. No berth wave transformation or coupled thruster-loss analysis found. |
| [API screen](../../src/digitalmodel/orcaflex/code_check_engine.py) and [router](../../src/digitalmodel/code_checks/workflow.py) · `check_mooring_api_2sk`, `router` | PARTIAL | Scalar dynamic check as above. None. | Five [2SK unit cases](../../tests/orcaflex/test_code_check_engine.py) plus [workflow example](../../examples/workflows/api-2sk-mooring/input.yml). Pass/fail arithmetic does not qualify transient demand or prove fourth-edition compliance. |
| [Watch circle](../../src/digitalmodel/orcaflex/mooring_design_fowt.py) · `WatchCircleConstraint.check`, `check_watch_circle_vs_cable` | PARTIAL | Minimum radius of a bending-free catenary at the near and far excursions. DNV-ST-0359 scope sidecar when configured. | Geometry derivation, [bend tests](../../tests/orcaflex/test_mooring_design_fowt.py) and [workflow](../../tests/orcaflex/test_fowt_mooring_workflow.py). Infeasible geometry fails. Mooring strength and the offset time history are external. |
| [Resilience](../../src/digitalmodel/mooring_resilience/screening.py) · `assess`, `safety_factor_citations` | PARTIAL | Atlas interpolation, scaled damaged load and fatigue proxy. Separate helper returns ABS quasi-static and DNV foundation values, or warns and returns an empty mapping on resolution error. | [Examples](../../examples/marine_ops/mooring_resilience/) and [tests](../../tests/unit/marine_ops/test_mooring_resilience.py) cover stronger soil, damaged demand, fatigue sensitivity and out-of-range escalation. `assess` does not attach the citations. |

### Components, fatigue and integrity

| Module and public API | Rating | Method and citation | Documentation, tests and failure limits |
|---|---|---|---|
| [Component database](../../src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/component_database.py) · `ComponentDatabase.get_chain`, `get_wire_rope`, `get_provenance` | STRONG for lookup | [Table validation](../../src/digitalmodel/data/mooring_component_schema.py) and row provenance, no calculation citation. | [Public table tests](../../tests/marine_ops/marine_engineering/test_component_database_public.py) cover unverifiable rows and missing metadata. No degraded capacity prediction. |
| [Procurement](../../src/digitalmodel/data_systems/data_procurement/mooring/client.py) · `MooringClient.design_mooring_line`, `validate_design`, `to_orcaflex_mooring` | PARTIAL | Chain, rope, anchor and connector selection with scalar capacity checks. Returns a 2SK label, no citation. | Docstring examples and [explicit integration suite](../../tests/workflows/integration/test_complete_workflow.py) cover taut leg, hardware and capacity. No connector certification or residual rope strength. |
| [Anchor capacity](../../src/digitalmodel/geotechnical/anchors.py) · `drag_anchor_capacity`, `suction_anchor_capacity`, `check_anchor_fos` | PARTIAL | NAVFAC drag curves and lower of two suction uplift mechanisms in clay. Caller-selected factor. No citation. | [Published checks](../../tests/geotechnical/test_anchor_published_checks.py) and [factor tests](../../tests/geotechnical/test_anchor_fos.py). References distinguish DNV-RP-E301 fluke anchors from DNV-OS-E301. No integrated pile, plate or torpedo check in this API. |
| [Synthetic rope](../../src/digitalmodel/orcaflex/synthetic_rope_design.py) · `LoadHistory.from_csv`, `select_rope_material_result`, `axial_stiffness_for_load_history`, `creep_elongation`, `axial_compression_fatigue_check`, `qa_program` | PARTIAL | Validates API RP 2SM citations. [Profiles](../../src/digitalmodel/orcaflex/data/synthetic_rope_profiles.yml) identify local screening defaults. | [Tests](../../tests/orcaflex/test_synthetic_rope_design.py) cover creep, load history, low-tension severity and traceability. No jacket wear, frictional heating, residual MBL or recoil trajectory. |
| [Metallic fatigue](../../src/digitalmodel/mooring_fatigue/workflow.py) · `router` | PARTIAL | Accepts stress/tension bins or uses `rainflow_count`, `stress_histogram` and Miner damage on histories. Curve name and environment only. | [Workflow example](../../examples/workflows/mooring-fatigue/) and registry tests exercise damage output. No qualification for corroded chain or fairlead out-of-plane bending. |
| [CALM buoy fatigue](../../src/digitalmodel/marine_ops/marine_engineering/calm_buoy_fatigue.py) · `ScatterDiagramFatigue.compute`, `compute_fatigue_life` | GAP for damage | API 2SK-labelled curves without citations. Both entry points raise `NonConservativeCountingError`. | [Tests](../../tests/marine_ops/marine_engineering/test_calm_buoy_fatigue.py) document understated cycle ranges. Eight strict expected failures preserve the blocked cases. |
| [Synthetic fatigue](../../src/digitalmodel/synthetic_rope_mooring_fatigue/workflow.py) · `router` | PARTIAL | Binned tension-life, creep and minimum tension margins. E301 comments, no citation. | [Example](../../examples/workflows/synthetic-rope-mooring-fatigue/), [numeric validation](../../tests/workflows/test_synthetic_rope_numeric_validation.py) and polyester curve regression. HMPE requires supplied fatigue and creep models. Nylon needs its own curve. |
| [Chain dimensions](../../src/digitalmodel/asset_integrity/mooring_chain_dimensions.py) and [degradation](../../src/digitalmodel/asset_integrity/mooring_chain_degradation.py) · `screen_dimensions`, `router` | STRONG for triage | Dimensional screening and evidence gaps, no E301/2SK emission. | [Worked screen](../domains/asset-integrity/mooring-chain-degradation-screen.md) and [tests](../../tests/asset_integrity/test_mooring_chain_degradation.py) escalate defects and unknowns. Neither residual MBL nor hydrogen-assisted cracking is calculated. |
| [Line-break risk](../../src/digitalmodel/asset_integrity/safety_case/qra_mooring_failure.py) · `assess_mooring_failure` | PARTIAL | Frequency times consequence with catenary tensions retained as context. No line factor or sidecar. | Synthetic docstring example and [tests](../../tests/asset_integrity/test_qra_mooring_failure.py). Missing inputs leave risk unevaluated. Cannot derive incident frequency, crew exposure or downtime from tension. |

### Berths, dynamics and solver integration

| Module and public API | Rating | Method and citation | Documentation, tests and failure limits |
|---|---|---|---|
| [Berth campaign](../../src/digitalmodel/hydrodynamics/berth_mooring.py) · `build_campaign`, `prepare_history`, `evaluate_results` | STRONG for supplied limits | Passing forces plus wind/current drag, stored peaks vs allowables. Source URLs and criterion provenance, no citation. | [Example](../../examples/domains/mooring/berth_mooring/) and [tests](../../tests/hydrodynamics/berth_mooring/) cover speed scaling, missing criteria, input digest and failures. No dynamic line response or live alarms. |
| [Passing ship response](../../src/digitalmodel/hydrodynamics/passing_ship/mooring_response.py) · `solve_response` | PARTIAL | Surge, sway and yaw with pretensioned springs and unilateral fenders at each force sample. No sidecar. | Docstring gives equations. [Tests](../../tests/hydrodynamics/passing_ship/test_mooring_response.py) check balance, moments, slack rejection and surge period. No inertia or line parting in the equilibrium solve. |
| [DYNMOOR](../../src/digitalmodel/subsea/mooring_analysis/dynmoor.py) · `build_line_table`, `solve_pretension`, `restoring_force`, `fender_forces`, `passing_ship_sweep` | PARTIAL | Legacy static and passage calculations in customary units. No sidecar. | [Port notes](../domains/mooring/dynmoor-legacy-mooring.md) and [tests](../../tests/subsea/mooring_analysis/test_dynmoor.py). Four skips cover regular waves, random seas, drift and broken-line transient. [Router](../../src/digitalmodel/dynmoor_mooring/workflow.py) rejects time-domain requests. |
| [Natural periods](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/natural_periods.py) · `NaturalPeriodAnalyzer.calculate_natural_periods`, `calculate_frequency_response` | PARTIAL | Six-degree-of-freedom mass/stiffness modes and undamped unit-force response. No sidecar. | [Mode tests](../../tests/solvers/orcaflex/test_natural_period_modes.py) include unstable, neutral and filtered modes. A period match alone cannot establish a resonance load. Singular inversion uses a sentinel. |
| [OCIMF references](../../src/digitalmodel/citations/ocimf_meg.py) · `get_ocimf_meg_reference` | STRONG for edition lookup | Validated MEG3/MEG4 reference with caller-supplied section. | [Tests](../../tests/citations/test_ocimf_meg_reference.py) cover unknown edition and missing page. No equipment retirement decision. |
| [Subsea export](../../src/digitalmodel/subsea/mooring_analysis/orcaflex_generator.py), [CLI](../../src/digitalmodel/subsea/mooring_analysis/cli.py) and [model builder](../../src/digitalmodel/orcaflex/model_builder.py) | PARTIAL | `OrcaFlexModelGenerator.generate_model_dict`, `generate_model_yml` and `build_mooring_line` prepare input. 2SK mentioned, no sidecar. | [Export tests](../../tests/subsea/mooring_analysis/test_orcaflex_export_audit_4278.py) and [CLI tests](../../tests/subsea/mooring_analysis/test_mooring_analysis_cli.py) cover units and validation. CLI `generate-model` directs the user to Python. No solved failure case. |
| [Generator schema](../../src/digitalmodel/solvers/orcaflex/modular_generator/schema/mooring.py) and [MooringRouter.route](../../src/digitalmodel/solvers/orcaflex/modular_generator/routers/mooring_router.py) | PARTIAL | Converts `MooringSystem` to model data. Independent chain coefficients with unresolved E302/2SK attribution. None. | [Standards limits](../domains/orcaflex/generator-standards.md) and [router tests](../../tests/solvers/orcaflex/modular_generator/routers/test_mooring_router.py). For nominal R4 84 mm the default formula gives 7,207.51 kN and the pilot uses the tabulated 7,208 kN. Verify the property basis before transferring a limit. |
| [Solver wrapper](../../src/digitalmodel/solvers/orcaflex/mooring.py) and [target iteration](../../src/digitalmodel/solvers/orcaflex/mooring_tension_iteration/tension_iterator.py) | PARTIAL | `Mooring.calculate_mooring_stiffness_3d` projects axial stiffness. `MooringTensionIterator.iterate_to_targets` adjusts lengths. None. | [Stiffness tests](../../tests/solvers/orcaflex/test_mooring_stiffness_audit_4278.py) exercise missing force components and invalid tension. [Three iteration tests](../../tests/solvers/orcaflex/mooring-tension-iteration/mooring_tension_iteration_test.py) skip for missing inputs. Target convergence remains unverified. |
| [Comprehensive analysis](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/comprehensive_analysis/) · `ComprehensiveMooringAnalyzer.analyze_files`, `ComprehensiveSummarizer.summarize_individual` | GAP for compliance | Pretension, stiffness and fender metrics. E301 and 2SK configuration flags supply no assessment or citation. | [Summary tests](../../tests/solvers/orcaflex/mooring_analysis/comprehensive_analysis/test_summarizer.py) require `NotImplementedError` for individual and overall compliance even with populated metrics. |
| [Extractor](../../src/digitalmodel/solvers/orcaflex/reporting/extractors/mooring_extractor.py) and [renderer](../../src/digitalmodel/solvers/orcaflex/reporting/renderers/mooring.py) | PARTIAL | `extract_mooring_report` and `MooringRenderer.get_section_config` present supplied results. No independent check or citation. | [Extractor tests](../../tests/solvers/orcaflex/reporting/test_extractors.py) and [HTML example test](../../tests/solvers/orcaflex/reporting/test_mooring_report.py) verify presentation. A rendered tension is insufficient evidence of standards acceptance. |

## Seed-to-code map

The repository has no `knowledge/seeds/mooring/` directory. The
[issue follow-up](https://github.com/vamseeachanta/digitalmodel/issues/1809#issuecomment-5087695827)
identifies the relocated collection. The map follows the original order of all
40 entries in Git blob `63c48e66831b37c145befd0bd0069cec38c40219`. R2's 40
bibliographic entries form a separate collection.

Each key is the first 12 hex digits of SHA-256 over the original case-sensitive
seed ID in UTF-8 without a newline. This preserves one-to-one lookup without
printing site, vessel or operator identifiers. For example, `MOORING-api-rp-2sk`
maps to row 28. Links point to the modules defining each function or test.

**17 PARTIAL, 23 GAP, 0 STRONG** for the complete seed scenarios.
**Tested** (10) means an existing or new test exercises the stated proxy.
**Possible** (7) means a synthetic proxy could run with the named function.
**Blocked** (15) needs new physics or data. **Context** (8) records a
reference, survey or operational observation without a testable case. No proxy
establishes the reported incident cause.

| Row | ID digest | Topic | Rating | Code path | Reproducibility | Test or missing evidence |
|---|---|---|---|---|---|---|
| 01 | `efe5b7b6d84c` | Repeated failures in small long-period swell | PARTIAL | [`calculate_natural_periods`](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/natural_periods.py) | Tested | Compare the surge mode to a synthetic period band. No calculation of rupture from swell. [`test_added_surge_stiffness_moves_mode_into_long_period_band`](../../tests/solvers/orcaflex/test_natural_period_modes.py) |
| 02 | `ff609e50846a` | Investigation presentation | GAP | — | Context | No numerical case or independent response record. |
| 03 | `66c21c06509d` | Several lines part under weak swell | PARTIAL | [`analyze_damaged_condition`](../../src/digitalmodel/subsea/mooring_analysis/designer.py) | Possible | Remove one line and verify survivor scaling. Multiple sequential ruptures remain unsupported. |
| 04 | `fd625490b6b3` | Yaw drives breast-line peaks | PARTIAL | [`solve_response`](../../src/digitalmodel/hydrodynamics/passing_ship/mooring_response.py) | Possible | Apply opposite yaw moments to symmetric restraints and compare peak line IDs. No swell calibration. |
| 05 | `a8e98ff77e09` | Channel refraction changes wave directions | GAP | — | Blocked | Need bathymetry and a directional wave transformation to the berth. |
| 06 | `1038a609204b` | Bound waves amplify shallow-water drift | GAP | — | Blocked | [`full_qtf_slowly_varying`](../../src/digitalmodel/orcawave/drift_forces.py) integrates a supplied QTF offline. No shallow-water QTF source including bound-wave set-down or coupling to line tension is provided. |
| 07 | `c64bb127e3a4` | Local swell correction using buoy observations | GAP | — | Blocked | Need paired forecasts and observations plus a local correction model. |
| 08 | `1638f6c9d1e9` | HMPE axial compression and recoil | PARTIAL | [`axial_compression_fatigue_check`](../../src/digitalmodel/orcaflex/synthetic_rope_design.py) | Tested | Trigger critical cycling despite low raw MBL utilization. Jacket damage and recoil remain unmodelled. [`test_hmpe_low_tension_screen_below_breaking_load`](../../tests/orcaflex/test_synthetic_rope_design.py) |
| 09 | `5a9400eb3a54` | HMPE failures below nominal MBL | PARTIAL | [`check_mbl`](../../src/digitalmodel/orcaflex/mooring_design.py) | Tested | The raw ratio stays low in the cycling example. No residual-strength or failure-rate estimate. [`test_hmpe_low_tension_screen_below_breaking_load`](../../tests/orcaflex/test_synthetic_rope_design.py) |
| 10 | `dd6c75bd211f` | Nylon heat and fairlead abrasion | GAP | — | Blocked | Need contact friction, temperature history and a wear law. Profile descriptors alone cannot predict loss. |
| 11 | `7c640c4f4c7a` | High-capacity hook layout | GAP | — | Context | Equipment inventory lacks hook demand and an observed failure criterion. |
| 12 | `23452f180166` | Hidden core damage and simultaneous breaks | GAP | — | Blocked | Need a common damage state and correlated loss of several restraints. |
| 13 | `d65a4e1d10a3` | Passing vessel induces breakaway | PARTIAL | [`prepare_history`](../../src/digitalmodel/hydrodynamics/berth_mooring.py) | Tested | Check speed-squared load scaling at equal stagger. No wake-driven rupture calculation. [`test_actual_passing_symmetry_and_scaling`](../../tests/hydrodynamics/berth_mooring/test_workflow.py) |
| 14 | `240946414d3a` | Single-line loss interrupts operations | PARTIAL | [`analyze_damaged_condition`](../../src/digitalmodel/subsea/mooring_analysis/designer.py) | Tested | Verify removal of exactly one line. Outage duration is outside the model. [`test_analyze_damaged_condition`](../../tests/subsea/mooring_analysis/test_mooring_analysis_unit.py) |
| 15 | `0a9cc3d1774d` | HMPE recoil at a roller | GAP | — | Blocked | [`snapback_recoil_energy`](../../src/digitalmodel/tug/towline.py) estimates stored elastic energy for a towline. Roller contact and the release trajectory remain unmodelled. |
| 16 | `fd482f8c80c4` | Spring-line snap-back during shifting | GAP | — | Blocked | [`snapback_recoil_energy`](../../src/digitalmodel/tug/towline.py) supplies a towline energy proxy. Transient release, recoil trajectory and exposure geometry remain unmodelled. |
| 17 | `25847d6983ed` | Wind and reflection after breakwater changes | PARTIAL | [`prepare_history`](../../src/digitalmodel/hydrodynamics/berth_mooring.py) | Tested | Superpose prescribed steady drag and passage. No reflected-wave model. [`test_time_mapping_and_superposition`](../../tests/hydrodynamics/berth_mooring/test_workflow.py) |
| 18 | `78f1469d8b09` | Monitoring intervention and incident reduction | GAP | — | Blocked | Need alarm history and exposure-controlled before/after observations. |
| 19 | `59a7e57bb887` | Regional cyclone disruption | GAP | — | Context | No individual mooring demand or attributable failure record. |
| 20 | `439744f5d538` | Long waves interrupt cargo handling | PARTIAL | [`calculate_natural_periods`](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/natural_periods.py) | Possible | Sweep surge stiffness across a forcing band. Need motion and cargo limits for downtime. |
| 21 | `c3c4dafed45f` | MEG4 equipment and retirement guidance | PARTIAL | [`get_ocimf_meg_reference`](../../src/digitalmodel/citations/ocimf_meg.py) | Tested | Resolve the edition and reject a missing record. No retirement algorithm. [`test_meg_reference_binds_edition`](../../tests/citations/test_ocimf_meg_reference.py) |
| 22 | `e733063bfc74` | Safe line handling and human factors | GAP | — | Context | Training guidance supplies no quantitative performance case. |
| 23 | `8c910ec5c739` | Gas-terminal siting and operation guidance | GAP | — | Context | No site-specific design inputs or executable acceptance rule. |
| 24 | `9f1032e8219a` | Mooring arrangement design and traceable retirement | GAP | — | Blocked | Need linked certificates, inspection history and applicable retirement logic. |
| 25 | `a1af94f247fa` | Injury and fatality statistics | PARTIAL | [`assess_mooring_failure`](../../src/digitalmodel/asset_integrity/safety_case/qra_mooring_failure.py) | Tested | Check supplied frequency times consequence. No calibration to fleet exposure or injury causes. [`test_real_catenary_composition_and_register_round_trip`](../../tests/asset_integrity/test_qra_mooring_failure.py) |
| 26 | `3c1ba881e8a3` | High-strength chain embrittlement | GAP | — | Blocked | Need material and exposure evidence for fracture. Dimensional screening cannot infer it. |
| 27 | `c9b3b147a493` | E301 low-frequency response | PARTIAL | [`calculate_natural_periods`](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/natural_periods.py) | Possible | Compare a supplied excitation band with surge and yaw modes. No E301 load combination or damped response. |
| 28 | `96784eed61bf` | 2SK period sensitivity and damping | PARTIAL | [`generate_case_matrix`](../../src/digitalmodel/orcaflex/batch_parametric.py) | Possible | Sweep period at fixed height and rank supplied tensions. No coupled line damping or 2024 acceptance test. |
| 29 | `d6a36551252f` | Motion limits at a loading point | PARTIAL | [`solve_response`](../../src/digitalmodel/hydrodynamics/passing_ship/mooring_response.py) | Possible | Resolve translations and yaw, then project to an arm location. Need independent motion limits. |
| 30 | `805d4e406870` | National berth design methods | GAP | — | Context | References alone do not supply an implemented clause or design case. |
| 31 | `50131de4095d` | Long-period resonance mechanism | PARTIAL | [`calculate_frequency_response`](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/natural_periods.py) | Possible | Sweep either side of a known mode under unit force. No physical peak at the singular point. |
| 32 | `ac91b22660bc` | Forensic wave-to-mooring reconstruction | GAP | — | Blocked | Need diffraction, crossing seas, vessel forcing and synchronized validation histories. |
| 33 | `0b6f567fffe4` | Shore tension monitoring and alarms | PARTIAL | [`evaluate_results`](../../src/digitalmodel/hydrodynamics/berth_mooring.py) | Tested | Compare stored peaks to supplied limits. No sensor calibration or real-time alarm. [`test_stored_result_reduction`](../../tests/hydrodynamics/berth_mooring/test_workflow.py) |
| 34 | `77a24af1b2d8` | Prediction and rope-life management software | GAP | — | Context | Product survey has no input/output benchmark or implemented connector. |
| 35 | `6badfb045699` | Active vacuum and constant-tension systems | GAP | — | Blocked | Need a controller, actuation limits and a loss-of-power response. |
| 36 | `18cee9cd16ef` | Added restraints shift surge resonance | PARTIAL | [`calculate_natural_periods`](../../src/digitalmodel/solvers/orcaflex/mooring_analysis/natural_periods.py) | Tested | Quadruple stiffness and verify a 120 s mode enters a 55–65 s band. No line slack or active damping. [`test_added_surge_stiffness_moves_mode_into_long_period_band`](../../tests/solvers/orcaflex/test_natural_period_modes.py) |
| 37 | `e299707284e0` | Vessel-specific long-wave forecasts | GAP | — | Blocked | Need a forecast-to-motion transfer model and validation series. |
| 38 | `a965573786de` | Variable shore tension improves availability | GAP | — | Blocked | Need dynamic tension control, operability thresholds and a time series. |
| 39 | `68253a0c2329` | Automated mooring retrofit | GAP | — | Context | No comparable pre/post test case or actuator model. |
| 40 | `1534239b1d0e` | Shallow-water damping benchmark | GAP | — | Blocked | Need measured decay or forced response and a coupled shallow-water validation case. |

## Test coverage and reproduction

### Pilot measurement

**79 passed** on Python 3.11.15, pytest 8.4.2 and coverage.py 7.3.2.
The unit files cover [line design](../../tests/orcaflex/test_mooring_design.py) (22)
and [schema](../../tests/citations/test_schema.py) (18). The other 39 cases cover
[the raw example](../../tests/orcaflex/test_raw_mbl_audit.py) (4),
[registry integration](../../tests/citations/test_registry.py) (13, including two
unrelated F103 cases), [pilot citations](../../tests/orcaflex/test_mooring_design_citations.py)
(19) and [workflow integration](../../tests/workflow_api/test_run_workflow_mooring_mbl.py)
(3, including the reserved route). These are collected cases, including
parameterizations. Combined coverage is the sum of statements and branch exits
hit divided by the sum available in each whole file. The wider runs do not
contribute to these figures.

| Source under `src/digitalmodel/` | Statements hit | Branch exits hit | Combined | Residual evidence gap in these six files |
|---|---:|---:|---:|---|
| `orcaflex/mooring_design.py` | 231/238 | 56/60 | 96.3% | Nonpositive weight and pretension, geometry clamp, private invalid condition, `calculate_pretension` |
| `citations/schema.py` | 83/87 | 39/43 | 93.8% | Path guards, absent frontmatter and missing fields |
| `citations/registry.py` | 34/54 | 2/4 | 62.1% | Foundation getter and other domains outside this selection |
| `citations/resolver.py` | 107/155 | 35/70 | 63.1% | Additional path, configuration and fallback branches |
| `orcaflex/mooring_workflow.py` | 29/32 | 6/10 | 83.3% | Missing configuration, alternate roots and dictionary input |

Run from the repository root in a Python 3.11 test environment with the
`assetutilities.workflow_api` dependency available. The run used cached
`assetutilities` 0.2.0. The [project configuration](../../pyproject.toml)
documents the equivalent source tree for its 0.2.1 pin. Using coverage.py
defaults here avoids repository-wide omissions and parallel data files.

```bash
python -m coverage run --rcfile=/dev/null --branch \
  --include='*/digitalmodel/orcaflex/mooring_design.py,*/digitalmodel/citations/schema.py,*/digitalmodel/citations/registry.py,*/digitalmodel/citations/resolver.py,*/digitalmodel/orcaflex/mooring_workflow.py' \
  -m pytest -q --randomly-seed=1809 \
  tests/orcaflex/test_{mooring_design,raw_mbl_audit}.py \
  tests/citations/test_{schema,registry}.py \
  tests/orcaflex/test_mooring_design_citations.py \
  tests/workflow_api/test_run_workflow_mooring_mbl.py
python -m coverage report --rcfile=/dev/null --precision=1 -m
```

### Wider evidence

The following selections count entire test files unless a class or filter is
specified. They include shared helper tests. The 293 parameterized synthetic
rope validation cases, for instance, do not represent 293 different failure
modes. Skips and expected failures contribute zero passes.

| Selection | Passed | Skipped | Expected failures | What was excluded or unavailable |
|---|---:|---:|---:|---|
| Design, solvers, integrity, fatigue, resolver and procurement | 1,583 | 4 | 9 | One network case deselected. Four DYNMOOR scenarios skipped. Eight CALM damage cases and one wire rigidity scaling case expected to fail. |
| Berth campaign and report | 47 | 0 | 0 | Stored and synthetic loads only |
| References, static run record, simplified solver and iteration | 85 | 3 | 0 | Missing iteration inputs |
| Durable workflow selection | 14 | 1 | 0 | 153 other cases deselected. Standalone chain workflow skipped here and exercised via its CLI in the first selection. |

The first selection includes 264 passing subsea mooring cases, 103 generic
case-review tests, 88 stiffness regressions and six offline procurement
integration cases. The 15 invalid-tension parameterizations count warnings
at emission so prior engine logging setup cannot duplicate captured records.

<details>
<summary>Reproduce the four wider selections in Bash</summary>

```bash
python -m pytest -q --randomly-seed=1809 -m 'not network' \
  tests/orcaflex/test_{code_check_engine,synthetic_rope_design,mooring_design_fowt,fowt_citation_resolution,fowt_mooring_workflow,model_builder,environment,batch_parametric,postprocessor}.py \
  tests/subsea/mooring_analysis tests/subsea/test_generic_mooring_workflow.py \
  tests/solvers/orcaflex/reporting/test_extractors.py::TestMooringExtractor \
  tests/hydrodynamics/passing_ship/test_{mooring_response,force_time_history}.py \
  tests/asset_integrity/test_{mooring_chain*,qra_mooring_failure}.py \
  tests/unit/marine_ops/test_mooring_resilience.py tests/marine_ops/fowt_quasi_static/test_mooring.py \
  tests/marine_ops/marine_engineering/test_{calm_buoy_fatigue,component_database*,catenary_adapter}.py \
  tests/marine_ops/marine_engineering/catenary/test_{catenary_reference,solver_seabed_friction}.py \
  tests/test_catenary_module.py tests/geotechnical/test_anchor*.py tests/test_geotechnical_anchors.py \
  tests/solvers/orcaflex/mooring_analysis tests/solvers/orcaflex/test_{natural_period_modes,mooring_stiffness*}.py \
  tests/solvers/orcaflex/modular_generator/routers/test_mooring*.py \
  tests/solvers/orcaflex/reporting/test_mooring_report.py \
  tests/workflows/test_synthetic_rope_numeric_validation.py \
  tests/citations/test_resolver{,_link_boundaries}.py \
  tests/solvers/smoke/test_prepare_mooring_qualification.py tests/workflows/integration/test_complete_workflow.py
python -m pytest -q --randomly-seed=1809 tests/hydrodynamics/berth_mooring
python -m pytest -q --randomly-seed=1809 tests/citations/test_ocimf_meg_reference.py \
  tests/solvers/orcaflex/mooring-tension-iteration/mooring_tension_iteration_test.py \
  tests/docs/test_mooring_{screening_run_record,academic_references}.py \
  tests/marine_ops/marine_engineering/catenary/test_simplified.py
python -m pytest -q --randomly-seed=1809 tests/workflows/test_durable_workflows.py \
  -k 'mooring or synthetic_rope_tn'
```

</details>
