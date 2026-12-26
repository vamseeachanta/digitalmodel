# Unused workflow inputs · 20 December 2026

**After the third part (PRO-107), no offline registry workflow of that sweep has an open engineering input without effect (`ship-design-seasam`, added later, has four; see #6532 below), and the engine refuses a misspelled top-level or `default` key before it merges the input; 43 workflows still accept a misspelled key inside their own block without a message (79 before `mooring-fatigue` and `synthetic-rope-mooring-fatigue` declared their keys on 22 December 2026, 77 before the 22 atlas and library queries did on 25 December 2026, 55 before five geotechnical workflows did on 26 December 2026, 50 before `weather-window`, `lifting-lug-design` and `passing-ship` did the same day, 47 before `api579-pitting-screen` and `api579-dent-screen` did, and 45 before `ffs-metal-loss` and `api579-part9-crack-fad` did).**
The 76 open rows of 21 workflows are now used, named beside the result in `inputs_not_used`, or marked harmless with the reason; the sample FFT of `time-series` read built-in defaults instead of its `fft` block and now reads it. A nightly test runs the sweep so that a new workflow cannot add a silent input.
The 13 pass or fail workflows left open by PRO-91 now refuse a misspelled key in their block and name, beside the result, each supplied input their method does not read; the inputs that are used but had no effect in the example are marked harmless with the reason. The list is in [unused-inputs-2026-12-20.csv](unused-inputs-2026-12-20.csv), with one row per changed or added input (issue #5415, jobs PRO-91 and PRO-99).

## Method

`scripts/audits/unused_inputs.py` runs each offline row of `docs/registry/workflows.yaml` with its example input through the in-process engine. Writes go only to a temporary directory. The script then makes one change per run:

- it adds `zz_misspelled_key` at the top level and inside each top-level section;
- it changes each numeric or Boolean leaf (an integer by +1, a float to 1.37 x + 0.1, a Boolean to its opposite).

The result is everything the engine derives: the leaves of the returned configuration that the input did not hold, plus the files it writes. Input echoes, temporary paths and run clocks are removed before comparison. Two baseline runs must agree before any change is judged.

Since PRO-99 an echo is also removed when a result file holds a block below another name, for example `PileCapacityWorkflow` writing `{**cfg["pile_capacity"], ...}` at the top of its summary (review note on #5419). A value is removed only where it equals the input value, so a computed result that shares an input's name is kept. This turned 26 rows of 11 workflows from `used` into `no effect` (16) or `accepted silently` (10); `span-rectification` has 9 of them.

The `effect` column is from the PRO-99 branch, after the corrections below; `status` records the disposition.

```bash
uv run --python 3.12 --no-sources --extra test python scripts/audits/unused_inputs.py --workers 4
```

## Limits

- "No effect" holds for the example input only. A leaf can matter elsewhere: the pile wall thickness is used, but the plugged tip governs in the example.
- A message beside the result is not detected by the comparison. The DNV-OS-F201 pressures, for example, are already listed as not evaluated (#3280 C03). Each "no effect" row therefore needs a reading of the code before it is corrected or marked harmless.
- Misspelled keys were added at the top level and one level down, not deeper.
- 22 workflows did not produce a reproducible baseline in this container (missing data files, a citation fixture, licensed tools); they are listed as `not run`.
- Standalone workflows and those that need a licence (8 rows) are not covered.

## Status

| Status | Rows |
|---|---:|
| used (the change altered the result) | 1,102 |
| refused with a message by the workflow | 244 |
| refused by the engine before the merge (top-level and `default` keys, PRO-107) | 212 |
| harmless, with the reason | 93 |
| reported beside the result (`inputs_not_used` or not evaluated) | 88 |
| fixed (PRO-91, PRO-107) | 11 |
| open: a misspelled key inside a workflow block, accepted silently | 60 |
| not run | 22 |

Counts are from the PRO-107 rerun on 20 December 2026 (1,832 rows, the same rows as before).

**Added 24 December 2026 (#6532).** `ship-design-seasam` (#5913) merged without rows, and the nightly sweep then failed on main. Its 13 rows are now recorded and are not included in the counts above. Eight of them are silent and stay `open`, each with its reason: three misspelled block keys are accepted, the two location flags and `wave_damage` are not read on the `fast_optimum` path, `thickness` reaches an S-N damage that applies no thickness correction, and `cfg_sensitivities` is a framework setting. A fast test (`tests/workflows/test_unused_inputs_list_covers_registry.py`) now fails in the pull request when an offline registry workflow has no row here.

**Engine key check (PRO-107).** `digitalmodel.common.input_keys.check_input_keys` runs in `engine()` before the input is merged with the module base configuration. A top-level key is known when it is a key of the base configuration, a key that checked-in inputs of that basename use beyond it, any key that the code reads from a configuration by name, such as `citation_repo_root` (`base_configs/workflow_keys.yml`, written by `scripts/audits/workflow_keys.py`), an engine key (`basename`, `meta`, `default`, `Analysis`, `file_management`, the config paths, `quiet`, `verbose`) or a free field (names, notes, titles, references and the like). A `default` key is known when it is a framework setting of the base configurations (`log_level`, `config`, `Constants`, units and a few legacy settings). Any other key is refused with a `ValueError` that names it, the nearest known key and the known keys. A basename without a base configuration is not checked, nor is a call with `config_flag=False`, which hands the input to the router without a merge. `parametric_run` keeps a variant column without a mapping in the case file but leaves it out of the run when it is not a known key, with a warning that names it.

**Corrected:** `mooring-design-mbl`. An unknown key in `mooring_mbl_design`, in its `design` block or in a segment is refused with the allowed names. The design inputs the MBL check does not read (water depth, fairlead depth, target pretension and segment lengths) are named in `inputs_not_used` beside the result.

**Corrected by PRO-99, the 13 pass or fail workflows:**

| Workflow | Refused when misspelled | Named in `inputs_not_used` | Harmless, used elsewhere |
|---|---|---|---|
| `dnv-os-f201-riser` | `code_check` block | — | SMTS: fk = min(SMYS, SMTS/1.15) x fab, SMYS governs |
| `free-span-f105` | `free_span` block | submerged weight: validated, no reported quantity uses it | seabed gap (Ca = 1 for e/D >= 0.8), KC (current-dominated, alpha > 0.8) |
| `jacket-member-joint-checks` | block, members, joints | gap and brace wall of a joint without K-joint gap factor | — |
| `riser-fatigue` | block, segments | outer diameter: stress ranges are supplied | — |
| `viv-parametric-screening` | block | — | effective tension: the 0 to 0.1 N step is below rounding |
| `naval-arch-maneuvering-envelope` | `naval_arch`, envelope, rudder, loading conditions | rudder aspect ratio (Söding/Brix), lateral underwater area | — |
| `propeller-rudder-interaction` | block, rudder | rudder area and aspect ratio under `soding` | — |
| `pipeline-lateral-buckling` | `calculation`, `inputs`, `pipeline` | seawater density, weld factor, manufacturing, external reference depth | route curve radius: the pipe term governs |
| `pipeline-upheaval-buckling` | `calculation`, `inputs`, `pipeline` | as lateral, plus tension start and end and the friction mobilisation displacement | trench angle: selects a burial branch |
| `elastic-buckling` | block | density, Poisson ratio, element area, nodal load magnitude | Euler tolerance |
| `von-mises` | block | density: no gravity load | — |
| `ffs-campaign-demo` | block, components | a repair context of a component whose verdict is not REPAIR | nominal wall and pitch of GML components, repair-context steps that cross no limit |
| `artificial-lift-field-health` | block | stroke length and gearbox rating; rod and pump depth of synthetic cards | worst-wells limit |

Each correction has a test in `tests/workflows/test_unused_inputs_5415_part2.py` that fails on main c22bac1b.

**Shared function.** `digitalmodel.common.workflow_inputs.refuse_unknown_keys(where, block, allowed)` raises `ValueError` naming the unknown keys and the allowed ones; `inputs_not_used(where, block, reasons)` builds the entries listed beside a result. The 13 workflows and `mooring-design-mbl` use it. Four modules keep a private copy that could call it, but each would change the exception type or message: `pipelay.validation.check_keys`, `hydrodynamics.roll_damping_screening._check_keys` (`ScreeningInputError`), `solvers.openfoam._case_definition_validation.check_keys` (`ValidationError`, first key only) and `naval_architecture.tanker_size_classes._validate_keys` (refuses a non-mapping). The other 79 workflows that accept a misspelled key in their block need a declared key set first; the sweep cannot derive which keys a router reads, so none of them is listed as a change without behaviour change.

**Corrected by PRO-107, the 21 workflows left open by PRO-99:**

| Workflow | Named in `inputs_not_used` | Harmless, used elsewhere | Other |
|---|---|---|---|
| `pipe-capacity` | water depth, design life, service life, weld factors, temperatures, torsion, de-rating (set to 1 before evaluation, #4349), bending moment and axial force without an API RP 16Q condition, external-pressure Fd, `k` of API 5CT and ASME (the 2RD burst check uses API 5L) | coupling mass ratio and fluids: they set `Design[0].mass`, which the sweep does not compare inside input lists | — |
| `fatigue-analysis` | S-N thickness: no thickness correction in the S-N row | — | — |
| `viv-analysis` | seawater density, pipeline length, weld factor, manufacturing, pressure reference depth, clamped eigenvalues when clamped modes are off | corrosion allowance: multiplied by a metal loss of 0 % | names added by the engine arm; the atlas basis files are unchanged |
| `span-rectification` | sag, structural and hydrodynamic damping, gamma_k, submerged weight, span length when an actual span is given | seabed gap (e/D = 1.83 >= 0.8), gamma_on_CF (the in-line screen governs) | as `viv-analysis` |
| `scour-assessment` | burial ratio: validated only, no burial model | — | names added by the engine arm |
| `time-series` | window and peak settings when only the sample FFT runs | — | fixed: the sample FFT passed the whole configuration and used built-in defaults; it now reads its `fft` block (the example values equal the defaults) |
| `rao-tabulation` | — | the changed points lie off the queried grid lines and get zero weight | — |
| `rigging` | element WLL and length: elements are resolved by part number only | — | — |
| `riser-fatigue-atlas-query` | — | — | used: the earlier rows were recorded while the atlas was stale |
| `rop-analysis` | — | a7 (bit wear 0), depth (a2 = a3 = 0) | — |
| `nodal-analysis`, `nodal-analysis-ipr-vlp` | bubble point: the Vogel IPR is built from PI alone | test quality score (both values in the same band) | — |
| `esp-pump-hydraulics` | — | minimum rate: both values below the design rate | — |
| `rudder-stock-torque` | LBP, beam, draft and design speed: the torque is evaluated at the sweep speeds from the rudder force and stock arm | charts flag: the example writes no chart format | — |
| `naval-arch-yaw-moment` | — | charts flag, as above | — |
| `hull-resistance` | Cm: computed from the midship area | — | — |
| `platform-stability` | waterplane area: BM uses the waterplane inertia | — | — |
| `lifting-lug-design` | — | number of slings: the minimum skew factor is 1.1 for 2 and 3 legs | — |
| `pile-capacity` | — | wall thickness: the plugged tip governs | — |
| `capex-estimate` | — | water depth: the depth scale is 1.0 below 1,500 m | — |
| `ffs-campaign-demo` | — | PIPE-02 pitch: tc = tmin gives Rt = 1 and RSF = 1 for any Folias factor | the tc basis of the Level 2 engine is listed for separate review |

Each correction has a test in `tests/workflows/test_unused_inputs_5415_part3_{a,b,c}.py` that fails on main 0c3b4e26.

**Nightly.** `tests/workflows/test_unused_inputs_sweep_nightly.py` (marked `slow`, so the nightly full run keeps it and the PR gate leaves it out) runs the sweep for every offline workflow. A misspelled top-level or `default` key must be refused; any other silent input must already be in the CSV with a disposition other than `used`.

**Corrected on 22 December 2026:** `mooring-fatigue` (versions 1 and 2) and `synthetic-rope-mooring-fatigue` refuse an unknown key in their block with `refuse_unknown_keys`; three rows move from open to refused. Tests: `tests/fatigue/test_mooring_fatigue_fail_closed.py::test_misspelled_block_key_is_refused` and `tests/workflows/test_synthetic_rope_numeric_validation.py::test_misspelled_block_key_is_refused`.

**Corrected on 25 December 2026:** the 22 atlas and library queries (`*-atlas-query`, `*-library-query`, `drilling-riser-operability-query`) share `digitalmodel.parametric.query.router`. It now refuses an unknown key in `parametric_query` (allowed: `atlas`, `point`, `policy`, `atlas_root`, `output_dir`) and in `parametric_query.policy` (allowed: `on_out_of_range`, `confidence`), and refuses a `confidence` other than `required`, the only setting it honours: every answer carries a confidence band or withholds its verdict. 22 rows move from open to refused. The keys inside `point` are read by each atlas handler and are not checked here. Tests: `tests/parametric/test_query_unknown_keys_5415.py`.

**Corrected on 26 December 2026:** `anchor-capacity`, `pile-capacity`, `scour-assessment`, `mudmat-bearing-capacity` and `liquefaction-triggering` run through the routers of `geotechnical/cfg_workflows.py`, which is pinned by the scour implementation-map family. The engine route checks each block first against the keys its router reads (`digitalmodel.geotechnical.cfg_inputs.BLOCK_KEYS`), with the nested blocks read with `.get` (`design`, `soil`, `caisson`, `foundation`, `loads`, `seismic`, `outputs`, each `soil_layers` entry), so a misspelled optional input no longer falls back to its default. `case` holds names and notes and is not checked. 5 rows move from open to refused. Tests: `tests/workflows/test_geotechnical_unknown_keys_5415.py`.

**Corrected on 26 December 2026:** `api579-pitting-screen` and `api579-dent-screen` accepted a misspelled key in `pitting_assessment` and `dent_assessment`; a misspelled optional input fell back to its default (`fca_in` to 0.0, no future corrosion allowance; `rsf_a` to 0.9; a tighter `plain_dent_depth_limit` to the engine limit). The engine route checks each block first against the keys its router reads (`common/block_keys.py`). 2 rows move from open to refused. Tests: `tests/workflows/test_unknown_keys_5415_api579_screens.py`.

**Corrected on 26 December 2026:** `ffs-metal-loss` accepted a misspelled key in `ffs_assessment` and in its `repair_context`; a misspelled `row_spacing_in` ran with no stated pitch, and a misspelled `active_leak: true` kept an ACCEPT verdict where the stated leak gives REPAIR. `api579-part9-crack-fad` accepted a misspelled key in `part9_inspection` (each nested group, with `growth.parameters.values` left to the caller's names) and in `part9_report`, so a misspelled optional field such as `flaw.ligament_mm` was dropped without a message. The engine route checks each block first against the keys its router reads (`common/block_keys.py`). 3 rows move from open to refused. Tests: `tests/workflows/test_unknown_keys_5415_ffs_part9.py`.

**Still open:** 60 rows in 43 workflows: a misspelled key inside a workflow block is accepted silently. Each needs a declared key set in its router (`refuse_unknown_keys`).
