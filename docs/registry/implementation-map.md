# Repository implementation map

The map lists implementations of method families for module knowledge packs. Its revision records the checkout used for regeneration. Existing paths and exact qualified Python symbols are required in the current checkout; line coordinates, file digests and identical-body digests describe the snapshot and are reported as staleness diagnostics when they drift.

## Add or update a module

Each module owns one YAML file under `docs/registry/implementation-map/`.
Use distinct names even when case is ignored. The directory accepts only
`.yaml` files and the root `manifest.yaml.in`.
Append `.yaml` to the implementation's `module` value, keeping its directories.
For instance, `geotechnical/piles.py` uses `geotechnical/piles.py.yaml`.
Agent packs use the package key. Rejected candidates use the first two
components of their path after removing a leading `src/digitalmodel/`.

In a new file use the family id, `agent_packs` or `rejected_candidates` as the
key. Put the rows in a YAML literal block so that anchors can refer to earlier
modules in the joined document. This example shows the shape of a new pack.

```yaml
agent_packs: |
  example:
    agent_pack: src/digitalmodel/example/docs/agent-pack.md
    qa_family: EC
```

For implementations and rejected candidates the block holds list items
starting with `- path:`. Keep existing numbered keys when editing a file.
The suffix orders consecutive rows from the original snapshot. New keys
need no number. The join appends them in module path order within each
section. Only changes to shared metadata or the set of families need
`manifest.yaml.in`. Stage the module file and run the check from the repository root.

```sh
python scripts/generate_implementation_map.py
python scripts/reusable/implementation_map.py stats
python scripts/reusable/implementation_map.py join > "$TMPDIR/implementation-map.yaml"
```

The reference check, CI test selector and worked examples assemble the map
in memory. Keep the joined output out of Git. Historical evidence at a pinned
commit still uses that commit's original YAML.

## Move an open branch during a merge of main

When Git reports a modify/delete conflict on `docs/registry/implementation-map.yaml`,
leave that file as Git wrote it. Run these commands on the PR branch.

```sh
python scripts/reusable/implementation_map.py migrate --dry
python scripts/reusable/implementation_map.py migrate
python scripts/generate_implementation_map.py
git diff --cached --stat
```

Use this command when the branch still has the old YAML and main has
the module files. The helper compares the branch with the merge base in
Git's index. It accepts CRLF checkouts and refuses local edits or file
names that differ only in case.

Every family must retain a nonempty list of implementations with a
`module` on each row. If main and the branch together remove the last
implementation, both migration commands name the family and stop before
writing or staging anything. Resolve the removals by hand.

After checking the joined YAML, a live migration writes the changed files
and joins them again from disk. It stages the resolution and removes the
old map only if the two joined documents match.

Both commands resolve YAML aliases in the merge base, the branch and
main. If main replaces an alias with a literal and the branch changes
its anchor, migration stops when the edits conflict or the planned join
would lose either edit. Resolve the affected row and its anchor together.

Main keeps the positions of existing module blocks. If the branch changes
the relative order of rows across modules, migration stops for manual
review before writing or staging anything. New modules and extra runs
appended to a module go after numbered blocks in module path order, even
when a new module was inserted in the middle of the old file. Rows in
each new block keep their relative order.

Review competing changes to the same module section, changes to shared
metadata and ambiguous changes to block boundaries by hand. Compare
`git diff :1:docs/registry/implementation-map.yaml :2:docs/registry/implementation-map.yaml`
and transfer those edits before resolving the old path. Other conflicts
stay untouched.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-15 | The initial repository method inventory was recorded. |
| 2 | 2026-10-16 | Regeneration and drift diagnostics were added; missing methods, caller relationships and fixture status were corrected. |
| 3 | 2026-10-16 | Source coordinates and counts were refreshed after source updates; the removed lid fallback, contradictory rejections and visible drift diagnostics were corrected. |
| 4 | 2026-10-23 | Six supplemental engineering families were added with bounded source lists, member roles and explicit qualification limits. |
| 5 | 2026-12-02 | The scour lookup and summary counts were refreshed to include the HEC-18 circular-pier calculation. |
| 6 | 2026-12-21 | Added the pipelay screening family at `1a114c47b` and traced J-lay tension to the sagbend calculation. |
| 7 | 2026-12-24 | Added the riser database family at `8a8a29a81` (#6725) and rejected its buoyancy factor as an on-bottom stability candidate. |

Tracked files were enumerated with `git ls-files`. Independent searches used algorithm signals, vocabulary and characteristic constants or keys. Python bodies were checked with `ast`; non-Python tables were checked at their data lines. Binary files, files over one MiB, lock files and generated output folders were excluded as recorded in `searched`.

| Family id | Title | Implementations | Modules |
| --- | --- | ---: | --- |
| `catenary-mooring-line-statics` | Catenary and mooring line statics | 140 | `docs`, `examples`, `field_development/layout_model.py`, `infrastructure/base_solvers`, `marine_ops/marine_analysis`, `marine_ops/marine_engineering`, `orcaflex/mooring_design.py`, `orcaflex/pipelay_analysis.py`, `orcaflex/riser_config.py`, `riser_configuration_screen/static.py`, `scripts`, `solvers/orcaflex`, `subsea/catenary_riser`, `subsea/mooring_analysis`, `tests` |
| `effective-tension-riser-stack-up` | Effective tension and riser stack-up | 264 | `asset_integrity/custom`, `code_checks/dnv_os_f101.py`, `code_checks/workflow.py`, `docs`, `drilling_riser/assembly.py`, `drilling_riser/campaign.py`, `drilling_riser/envelope.py`, `drilling_riser/global_model`, `drilling_riser/postprocess`, `drilling_riser/schedule_assembly.py`, `drilling_riser/stackup.py`, `drilling_riser/telemetry_inputs.py`, `drilling_riser/tsj_workflow.py`, `drilling_riser/workflow.py`, `examples`, `infrastructure/base_solvers`, `marine_ops/marine_engineering`, `orcaflex/mooring_design.py`, `orcaflex/pipelay_analysis.py`, `orcaflex/riser_config.py`, `orcaflex/riser_input_schema.py`, `orcaflex/viv_screening.py`, `parametric/generate.py`, `pipelay/workflow.py`, `riser_configuration_screen/static.py`, `riser_configuration_screen/workflow.py`, `scripts`, `solvers/orcaflex`, `structural/analysis`, `structural/fatigue_apps`, `structural/parametric_coordinator.py`, `structural/pipe_capacity`, `subsea/catenary_riser`, `subsea/flexible_pipes`, `subsea/pipeline`, `subsea/riser`, `subsea/vertical_riser`, `subsea/viv_analysis`, `tests`, `viv_screening/inputs.py`, `workflows/workflow_automation` |
| `orcaflex-text-model-writers` | OrcaFlex text-model writers | 440 | `asset_integrity/common`, `data_systems/data_procurement`, `docs`, `drilling_riser/campaign.py`, `drilling_riser/global_model`, `drilling_riser/postprocess`, `examples`, `floating_wind/solver_tier.py`, `hydrodynamics/bemrosetta`, `hydrodynamics/diffraction`, `hydrodynamics/hull_library`, `hydrodynamics/rao_analysis`, `infrastructure/base_solvers`, `infrastructure/utils`, `marine_ops/installation`, `marine_ops/marine_analysis`, `orcaflex/model_builder.py`, `orcaflex/reporting`, `orcawave/reporting`, `parametric/query.py`, `parametrics/pilots.py`, `scripts`, `solvers/benchmark`, `solvers/fea_model`, `solvers/orcaflex`, `solvers/orcawave`, `solvers/smoke`, `subsea/catenary_riser`, `subsea/mooring_analysis`, `subsea/vertical_riser`, `tests`, `viv_screening/workflow.py`, `web/digitaltwinfeed`, `workflows/automation`, `workflows/installation_added_mass_bracket.py`, `workflows/installation_added_mass_evidence.py`, `workflows/installation_added_mass_materialize.py`, `workflows/installation_hydrodynamic_sensitivity.py`, `workflows/installation_numerical_compare.py`, `workflows/installation_numerical_prepare.py`, `workflows/installation_seastates.py`, `workflows/installation_variant_study.py`, `workflows/mcp_server`, `workflows/orcaflex_reproduce.py`, `workflows/orcaflex_reproduce_results.py`, `workflows/parametric_run.py`, `workflows/skills`, `workflows/structure_hydrodynamic_candidate.py`, `workflows/structure_installation_prepare.py` |
| `rao-readers-and-orcaflex-converters` | RAO readers and OrcaFlex converters | 295 | `data_systems/data_procurement`, `docs`, `drilling_riser/global_model`, `examples`, `hydrodynamics/aqwa`, `hydrodynamics/bemrosetta`, `hydrodynamics/diffraction`, `hydrodynamics/hull_library`, `hydrodynamics/interpolator.py`, `hydrodynamics/parametric_hull_analysis`, `hydrodynamics/rao_analysis`, `hydrodynamics/rao_tabulation`, `installation/installation_pamphlet`, `marine_ops/installation`, `marine_ops/marine_analysis`, `marine_ops/vessel_db`, `motion_forecast/rao_adapter.py`, `orcawave/reporting`, `parametric/generate.py`, `scripts`, `solvers/benchmark`, `solvers/orcaflex`, `solvers/orcawave`, `solvers/smoke`, `tests`, `workflows/mcp_server` |
| `irregular-frequency-treatment` | Irregular-frequency treatment | 31 | `docs`, `floating_wind/solver_tier.py`, `hydrodynamics/bemrosetta`, `hydrodynamics/capytaine`, `hydrodynamics/diffraction`, `hydrodynamics/hull_library`, `infrastructure/base_solvers`, `scripts`, `solvers/benchmark`, `tests` |
| `wave-spectra` | Wave spectra | 141 | `docs`, `drilling_riser/global_model`, `examples`, `fatigue/fatg.py`, `fatigue/scf_library.py`, `hydrodynamics/cli.py`, `hydrodynamics/seakeeping.py`, `hydrodynamics/wave_spectra.py`, `hydrodynamics/wave_spectrum`, `infrastructure/base_solvers`, `marine_ops/installation`, `marine_ops/marine_analysis`, `marine_ops/marine_engineering`, `marine_ops/operation_envelope.py`, `motion_forecast/wave_forecast.py`, `motion_forecast/wave_source.py`, `orcaflex/environment.py`, `orcawave/motion_statistics.py`, `orcawave/wave_spectrum.py`, `parametric/generate.py`, `rao_spectral_fatigue/workflow.py`, `scripts`, `solvers/benchmark`, `solvers/fea_model`, `solvers/orcaflex`, `spectral_fatigue/workflow.py`, `structural/fatigue`, `subsea/catenary_riser`, `subsea/pipeline`, `tests`, `vessel_seakeeping/workflow.py`, `workflows/installation_full_report.py`, `workflows/installation_report_sections.py`, `workflows/installation_seastates.py`, `workflows/workflow_automation` |
| `wind-and-current-force-routes` | Wind and current force routes | 135 | `ansys/pressure_vessel.py`, `data_systems/data_procurement`, `data_systems/data_scraping`, `drilling_riser/drift_off.py`, `drilling_riser/envelope.py`, `drilling_riser/global_model`, `dynmoor_mooring/workflow.py`, `engine.py`, `examples`, `hydrodynamics/cli.py`, `infrastructure/base_solvers`, `infrastructure/utils`, `installation/installation_pamphlet`, `installation/jumper_installation`, `marine_ops/marine_analysis`, `marine_ops/marine_engineering`, `naval_architecture/maneuvering_envelope.py`, `naval_architecture/maneuvering_envelope_workflow.py`, `orcaflex/installation_analysis.py`, `orcawave/drift_forces.py`, `scripts`, `solvers/orcaflex`, `structural/parachute`, `subsea/mooring_analysis`, `subsea/on_bottom_stability`, `subsea/pipeline`, `subsea/viv_analysis`, `tests`, `workflows/workflow_automation` |
| `sn-curves-and-miner-damage` | S-N curves and Miner damage | 392 | `ansys/fatigue_postprocessor.py`, `benchmarks/inventory.py`, `docs`, `drilling_riser/global_model`, `engine.py`, `examples`, `fatg_spectral_fatigue/workflow.py`, `fatigue/assessment.py`, `fatigue/counting_contract.py`, `fatigue/damage.py`, `fatigue/environmental_correction.py`, `fatigue/fatg.py`, `fatigue/fatigue_reporting.py`, `fatigue/rainflow.py`, `fatigue/sn_curves.py`, `fatigue/sn_library.py`, `fatigue/sn_library_api.py`, `fatigue/spectral_fatigue.py`, `fatigue/weld_fatigue_quickcheck.py`, `fatigue/woehler_fitting.py`, `fatigue/workflow.py`, `infrastructure/base_solvers`, `marine_ops/marine_engineering`, `marine_ops/reservoir`, `mooring_fatigue/workflow.py`, `parametric/generate.py`, `parametric/refresh.py`, `rao_spectral_fatigue/workflow.py`, `riser_fatigue/touchdown.py`, `riser_fatigue/workflow.py`, `scripts`, `signal_processing/signal_analysis`, `signal_processing/time_series`, `solvers/orcaflex`, `spectral_fatigue/workflow.py`, `structural/fatigue`, `structural/fatigue_apps`, `structural/spectral_fatigue.py`, `subsea/connectors`, `subsea/pipeline`, `subsea/viv_analysis`, `tests`, `viv_screening/inputs.py`, `viv_screening/workflow.py`, `web/digitaltwinfeed` |
| `cathodic-protection-calculations` | Cathodic protection calculations | 282 | `cathodic_protection/_kernels.py`, `cathodic_protection/abs_ships.py`, `cathodic_protection/abs_ships_layout.py`, `cathodic_protection/abs_ships_result.py`, `cathodic_protection/anode_depletion.py`, `cathodic_protection/anode_sizing.py`, `cathodic_protection/api_rp_1632.py`, `cathodic_protection/b401_anode_families.py`, `cathodic_protection/b401_component_allocations.py`, `cathodic_protection/b401_component_connectivity.py`, `cathodic_protection/b401_component_report.py`, `cathodic_protection/b401_component_route.py`, `cathodic_protection/b401_component_zones.py`, `cathodic_protection/b401_family_report.py`, `cathodic_protection/b401_family_route.py`, `cathodic_protection/b401_structures_phases.py`, `cathodic_protection/b401_structures_phases_report.py`, `cathodic_protection/b401_structures_phases_retrofit.py`, `cathodic_protection/b401_tables.py`, `cathodic_protection/coating.py`, `cathodic_protection/corrosion_rate.py`, `cathodic_protection/cp_survey.py`, `cathodic_protection/dnv_rp_b401.py`, `cathodic_protection/dnv_rp_f103.py`, `cathodic_protection/engine_adapter.py`, `cathodic_protection/f103_tables.py`, `cathodic_protection/fuel_system_cp.py`, `cathodic_protection/iccp_design.py`, `cathodic_protection/iso_15589_2.py`, `cathodic_protection/marine_cp.py`, `cathodic_protection/marine_structure_cp.py`, `cathodic_protection/pipeline_anode_bank.py`, `cathodic_protection/pipeline_cp.py`, `cathodic_protection/report_recommendations.py`, `cathodic_protection/report_reference.py`, `cathodic_protection/report_verification.py`, `cathodic_protection/stray_current.py`, `examples`, `infrastructure/base_solvers`, `scripts`, `tests` |
| `api-5ct-5l-grade-tables` | API 5CT and API 5L grade tables | 39 | `base_configs/modules`, `data_systems/data`, `data_systems/data_procurement`, `docs`, `examples`, `infrastructure/templates`, `materials/grades.py`, `orcaflex/mooring_design.py`, `orcaflex/riser_config.py`, `scripts`, `solvers/orcaflex`, `structural/analysis`, `subsea/catenary_riser`, `subsea/pipeline`, `tests`, `well/tubulars` |
| `external-solver-batch-run-stacks` | External solver batch-run stacks | 137 | `ansys/runner.py`, `docs`, `engine.py`, `hydrodynamics/aqwa`, `hydrodynamics/diffraction`, `scripts`, `solvers/benchmark`, `solvers/openfoam`, `solvers/orcaflex`, `solvers/orcawave`, `tests`, `workflows/installation_added_mass_evidence.py`, `workflows/installation_campaign.py`, `workflows/installation_instability_diagnostic.py`, `workflows/installation_trace_extract.py`, `workflows/openfoam_batch_config.py`, `workflows/openfoam_batch_execution.py`, `workflows/openfoam_batch_results.py`, `workflows/openfoam_run_batch.py`, `workflows/orcaflex_reproduce.py`, `workflows/orcaflex_run_batch.py` |
| `dnv-rp-e305-on-bottom-stability` | DNV-RP-E305 on-bottom stability | 30 | `subsea/on_bottom_stability`, `subsea/pipeline`, `tests` |
| `linear-wave-kinematics` | Linear wave dispersion and kinematics | 21 | `hydrodynamics/diffraction`, `hydrodynamics/parametric_hull_analysis`, `hydrodynamics/planing_hull`, `hydrodynamics/sloshing.py`, `motion_forecast/reconstruct.py`, `solvers/openfoam`, `subsea/pipeline`, `tests` |

The original snapshot has 13 families and 2348 entries; 2228 entries lie outside the first module recorded for each family. Seed verification: 19 confirmed, 1 different, 1 absent and 2 moved. Search found 1959 entries outside the original seed paths.

Eight [supplemental engineering families](implementation-map-families.md) identify 82 members. The 31 December 2026 snapshot contains 21 families and 2,397 entries, counting a function in each family where it appears. Each supplemental `inventory_scope` records the source revision and files inspected. The original snapshot counts above remain historical. Coverage is partial. The 31 other matching names that were read in the supplemental scopes, and one name awaiting review (`gumbel_mpm`), are excluded from member counts.

| Supplemental family id | Members | Scope |
| --- | ---: | --- |
| `second-order-slow-drift-response` | 5 | Mean and difference-frequency forces and QTF diagonal accessors |
| `extreme-statistics` | 14 | Response and current distribution fits, tails and return levels |
| `design-waves` | 5 | Prescribed regular-wave representations and input builders |
| `sloshing` | 8 | Analytical periods and resonance screening |
| `geotechnics` | 22 | Foundations, soil-response screens and delegates |
| `scour` | 7 | Thresholds, scour and protection screens including HEC-18, post-scour stress and configuration routing |
| `pipelay-screening` | 9 | J-lay sagbend, reel-lay residual curvature, lay rate, stinger radius and their callers |
| `riser-database-tables-and-lookups` | 12 | Riser table loading, catalogue extraction, cited factor lookups and wiki-side criteria |

Byte-identical file groups:
- `file-001`: `scripts/python/digitalmodel/legacy/analyze_marine_excel.py`, `src/digitalmodel/marine_ops/marine_analysis/analysis/excel_analyzer.py`.
- `file-002`: `tests/marine_ops/marine_engineering/legacy/test_wave_spectra.py`, `tests/marine_ops/marine_engineering/test_wave_spectra.py`.

There are 58 identical-body groups. Digests retain definition names and remove docstrings and AST location attributes; identical text or bodies do not establish engineering correctness.

| Known issue | Affected | Not affected | Not checked | Not applicable |
| --- | ---: | ---: | ---: | ---: |
| 2050: Catenary reference fixture: both published answers are inconsistent with their own stated geometry | 0 | 1 | 0 | 139 |
| 2107: bug(diffraction): AQWA .LIS frequency table is bounded by a fixed byte window and silently truncates the grid | 2 | 4 | 289 | 0 |
| 2543: fix(installation): JONSWAP spectrum divided by its normalising factor in crane tip motion | 2 | 4 | 133 | 2 |

Issue 2050 describes a catenary reference-fixture inconsistency. The fixture now enables the corrected reference and disables the superseded answers. Implementations that do not read it are marked `not_applicable`. Issue closure remains unestablished. Evidence ranges and unresolved assessments are in the YAML.

A module knowledge pack takes the rows for its family into section 9, including implementations outside its own folder. A path absent at the pack revision is reported as absent at that revision. Relations distinguish independent methods, copies, callers, examples and test helpers.

For a deliberate repository-wide refresh of derived metadata, run `python scripts/generate_implementation_map.py --write` with Python 3.11 and the declared PyYAML and ruamel.yaml dependencies to reproduce the recorded AST digests. Without `--write`, the command validates live references and prints individual staleness diagnostics. The generator retains curated implementation classifications, removes vanished rejection references and rejection memberships that are already mapped, enumerates tracked files, reruns each recorded search independently, confirms Python definitions with AST, refreshes coordinates and digests, and rebuilds identical-file and identical-body groups. The module files, manifest and this summary are excluded from their own searches. Routine module edits need only the read-only check.

Every searched non-test Python definition whose name matches a recorded pattern is reconciled by path and qualified symbol. A whole-file rejection does not dispose of a named definition. Unclassified matches are retained individually in `rejected_candidates` with `disposition: needs_review`, and the affected family is marked `partial` with an unresolved count. These rows are excluded from implementation counts pending engineering inspection. Recorded search escapes are normalized before matching. A name match does not establish an implementation, and resolved name coverage does not establish semantic completeness or discover dynamic code.

The CI harness runs the reference test and prints the generator’s staleness diagnostics independently of the domain selected by the change. Coordinate or digest drift remains a warning; missing paths, missing qualified symbols, missing required families and missing known defects and mapped/rejected overlaps within a family remain failures. No source history is required for that check. Defect entries marked `not_checked` require further inspection.

The original snapshot's name reconciliation records 2469 unresolved family matches involving 2270 distinct definitions; its 13 families are marked partial. The supplement's bounded name searches are recorded separately in each new family. Regeneration does not revalidate curated engineering classifications or defect assessments and issue states when their source changes; those judgments require inspection.

AST reconciliation excludes 8 searched Python files that cannot be parsed with Python 3.11. Definition coverage for those files remains unestablished.

Tracked links that resolve outside the checkout are excluded from search inventory. Escaping map references remain validation failures. The former lid fallback is recorded as resolved by issue 2466; requested lids now fail explicitly on invalid geometry or missing attachment.

## Continual improvement

Review unresolved name matches and inspect the families whose coverage remains partial.
