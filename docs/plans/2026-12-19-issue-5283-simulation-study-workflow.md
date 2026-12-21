# Issue 5283: solver-neutral simulation study workflow

- Issue: [#5283](https://github.com/vamseeachanta/digitalmodel/issues/5283)
- Tier: T3 (cross-repo: digitalmodel, deckhand, workspace-hub; systemic)
- Status: plan draft. No implementation is authorized before owner approval.
- Date: 2026-12-19

## 1. Problem

Each simulation campaign (CFD, OrcaFlex, OrcaWave/AQWA diffraction, ANSYS FE, hand-calculation
workflows) rebuilds the same stages per project and per solver: case matrix, regime triage,
dispatch, monitoring, continuation, provenance, reduction, review and issue filing.
One recent CFD resistance campaign spent an estimated 70-80 % of its effort on operations and
governance. It used a steady-state method in a regime the physics made unsteady; a triage step
before launch would have routed the case to a time-accurate method.

## 2. Survey of existing components

Read-only survey of this checkout, 2026-12-19. Paths are under `src/digitalmodel/`.

| Stage | Existing implementations | Gap |
|---|---|---|
| Case matrix / sweep | `solvers/openfoam/parametric.py`, `orcaflex/batch_parametric.py`, `solvers/orcaflex/modular_generator/schema/campaign.py` (`CampaignSpec`, `CampaignMatrix`), `ansys/batch_runner.py`, `parametrics/sweep.py` (`run_sweep`) | Five parallel matrix definitions; no solver-neutral study schema |
| Case authoring | `solvers/openfoam/case_definition.py` (`parse_case_request`) | OpenFOAM only |
| Provenance | `workflow_api/provenance.py` (`stamp_provenance`, `ResultEnvelope`), `workflows/openfoam_batch_identity.py` (`RunIdentity`), project-local case provenance files | Three mechanisms; no common run-record schema |
| Convergence / stopping | none shared | No monitor across solvers; the AQWA `.LIS` parser exists in several copies (`marine_ops/*/hydrodynamic_coefficients/aqwa_parser.py`, `hydrodynamics/diffraction/aqwa_converter.py`) |
| Continuation, whole-cycle reduction | project scripts only | Not in the library |
| Dispatch | deckhand licensed-run lane (tested); `workflow_api/runner.py` | Retry is manual; standing approval undecided (deckhand#551); allowlisted workflows missing from `docs/registry/workflows.yaml` |
| Review, acceptance | one-off decision-board scripts | Addressed by workspace-hub#3891 (rule) and #3892 (review pack); out of scope here except as the consumer of the reduce artifact |

## 3. Goal and design principles

One solver-neutral pipeline:

`study spec -> triage -> generate -> preflight -> dispatch -> monitor/stop -> continue -> provenance -> reduce -> render -> human review -> issue`

Principles:

1. Build from the existing components. Each new schema wraps or generalizes one of the
   implementations in section 2, and the old entry points keep working through adapters.
2. Each stage emits exactly one canonical artifact (section 4), JSON-serializable, versioned with a
   `schema_version` field and hashed in the run record.
3. Solver specifics live only in adapters (section 5). Core code imports no solver library.
4. Triage is a gate, not advice: a regime flag that contradicts the chosen method blocks dispatch
   unless a recorded override names the person and reason.
5. An unestablished result is reported as such with the missing evidence named. The reducer never
   substitutes a default for an absent quantity.
6. Dispatch of licensed or paid resources keeps its existing approval gate. This plan does not
   decide deckhand#551.

## 4. Canonical artifacts

| Stage | Artifact | Content (minimum) |
|---|---|---|
| Study spec | `StudySpec` | study id, objective, solver-neutral parameter axes with units, sampling rule (full factorial, list, or explicit), per-case acceptance criteria, reduction targets |
| Triage | `TriageReport` | per-case regime indicators (for example Reynolds, Froude, Keulegan-Carpenter, KC/Re window), chosen method class (steady, time-accurate, frequency-domain), rule id and threshold for each flag, override record |
| Generate | `CaseManifest` | case id to input-file list with sha256; generator version |
| Preflight | `PreflightResult` | per-case checks (input parse, mesh/model sanity, license and host availability) with pass/fail and evidence |
| Dispatch | `DispatchRecord` | case id, host class, solver and version, submit time, approval reference, retry count |
| Monitor/stop | `ConvergenceVerdict` | per-case metric series summary, criterion, comparator value, verdict in {converged, running, stalled, diverged, not-established} |
| Continue | `ContinuationRecord` | parent run id, restart source, reason |
| Provenance | `RunRecord` | common superset of `ResultEnvelope` and `RunIdentity` fields: code and solver identity, input hashes, host class, timestamps, exit status |
| Reduce | `StudyResult` | tables and scalars with units, native per-metric status, coverage fraction of valid cases |
| Render | `ReviewPack` | static HTML/Markdown built only from `StudyResult` and `RunRecord`; consumed by the workspace-hub review rule (#3891/#3892) |
| Issue | `IssueDraft` | text for the tracking issue; created as a file, posted by a person or an approved lane |

## 5. Architecture

New package `src/digitalmodel/study/`:

- `schema.py`: pydantic models for the artifacts above.
- `triage.py`: rule table (YAML data, one clause or reference per rule) plus evaluator.
- `matrix.py`: expands `StudySpec` to cases; `parametrics.sweep` and `CampaignMatrix` become
  thin consumers or producers of this form.
- `monitor.py`: generic stopping logic on a metric series (window, tolerance, divergence guard),
  independent of solver.
- `adapters/`: `Protocol` `SolverAdapter` with `generate`, `preflight`, `submit`, `read_series`,
  `restart_inputs`, `extract_results`. First adapters: OpenFOAM (over `case_definition`,
  `RunIdentity`), OrcaFlex (over `batch_parametric`, `campaign`), one diffraction adapter
  that deduplicates the AQWA `.LIS` parser.
- `record.py`: `RunRecord` builder; `ResultEnvelope` and `RunIdentity` map into it (read both,
  write the new one, no removal in this epic).
- `cli.py`: `digitalmodel study <stage>`; each stage reads the previous artifact, so any stage can
  be rerun alone.

Cross-repo split:

| Repo | Owns |
|---|---|
| digitalmodel | schemas, triage rules, matrix, monitor, adapters, reducer, renderer |
| deckhand | dispatch lane consuming `CaseManifest` and writing `DispatchRecord`; retry policy; approval decision (#551) |
| workspace-hub | review rule and review pack (#3891, #3892), issue filing, registry-drift check |

## 6. Waves (child issues filed after approval)

| Wave | Content | Exit evidence |
|---|---|---|
| 0 | Schemas and `RunRecord` with mappings from `ResultEnvelope` and `RunIdentity`; round-trip tests | Each of the two existing records maps in and out with no field loss, asserted by value |
| 1 | `StudySpec` and matrix expansion; reproduce the case lists of the existing OpenFOAM, OrcaFlex and parametrics sweeps from one spec | Case-id sets equal for a pinned fixture per solver |
| 2 | Triage rule engine with the steady/unsteady regime rule and a pinned counterexample (a case the physics makes unsteady is routed to time-accurate) | Rule table cites its source per row; override requires recorded reason |
| 3 | Monitor and `ConvergenceVerdict`; AQWA `.LIS` parser consolidated to one copy | Synthetic series for each verdict; the three copies reduced to one with existing tests passing |
| 4 | OpenFOAM and OrcaFlex adapters for generate, preflight, extract; continuation | End-to-end dry run without a solver, using recorded outputs |
| 5 | Reducer, renderer, `IssueDraft`; deckhand dispatch hook (deckhand repo child issue) | `ReviewPack` built from fixtures; dispatch exercised in deckhand tests |
| 6 | Registry-drift check for allowlisted workflows against `docs/registry/workflows.yaml` | Check fails on a seeded missing entry |

Each wave is one pull request or a small set; each child issue states its own acceptance items.

## 7. Verification and non-goals

- Every wave adds value-asserting tests. Solver-licensed paths run only through recorded outputs
  in CI; native runs stay under existing licensed-lane approval.
- Evidence for geometry or numerical claims follows `.claude/rules/geometry-validation.md`:
  topological validity, fidelity, convergence and physical validation are reported separately.
- Non-goals: replacing a solver, deciding deckhand#551, building a scheduler, changing the review
  rule content of workspace-hub#3891/#3892, and removing `ResultEnvelope` or `RunIdentity`.
- The 70-80 % operations-effort figure is an estimate from one campaign; this plan does not
  establish the saving. The Wave 4 dry run records the stage count and manual steps as a first
  measurement.

## 8. Risks

| Risk | Handling |
|---|---|
| A schema too generic to carry solver detail | `extras` mapping per artifact, namespaced by adapter; promoted to a field only after two adapters use it |
| Triage thresholds contested | Rules are data with a cited source; changes go through a reviewed PR, not a script edit (13 changes to one publication rule in the motivating campaign) |
| Cross-repo drift | Schema version pinned in deckhand; contract test in each repo |
| Public repo | Fixtures contain synthetic data only; no client names, hosts or private paths |

## 9. Decisions requested from the owner

1. Approve the artifact set (section 4) and the package location `digitalmodel/study/`.
2. Approve the wave order; recommendation: Waves 0-2 first, since they alone would have caught the
   steady-state mis-selection.
3. Confirm that deckhand#551 (standing approval) stays a separate decision.

Related: workspace-hub#3891, #3892, #3839, #3844; deckhand#551; digitalmodel#1565, #2051;
`docs/plans/parametrics-preparedness.md` (#943, epic workspace-hub#938).
