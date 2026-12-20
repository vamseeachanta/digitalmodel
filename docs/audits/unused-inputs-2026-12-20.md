# Unused workflow inputs · 20 December 2026

**After the second part (PRO-99), 21 offline registry workflows still have an engineering input whose change leaves the result unchanged, and 79 accept a misspelled key inside their own block without a message.**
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
| used (the change altered the result) | 1,098 |
| refused with a message | 206 |
| harmless, with the reason | 72 |
| reported beside the result (`inputs_not_used` or not evaluated) | 40 |
| fixed by PRO-91 | 7 |
| open | 387 |
| not run | 22 |

Of the 387 open rows, 212 are a misspelled key at the top level or in `default`. The engine merges these blocks with the module base configuration before any router reads them, so no router can refuse them; that needs an engine change.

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

**Still open:** the 21 workflows with an input without effect are `capex-estimate`, `esp-pump-hydraulics`, `fatigue-analysis`, `ffs-campaign-demo`, `hull-resistance`, `lifting-lug-design`, `naval-arch-yaw-moment`, `nodal-analysis`, `nodal-analysis-ipr-vlp`, `pile-capacity`, `pipe-capacity` (19 rows), `platform-stability`, `rao-tabulation`, `rigging`, `riser-fatigue-atlas-query`, `rop-analysis`, `rudder-stock-torque`, `scour-assessment`, `span-rectification`, `time-series` and `viv-analysis`. In `ffs-campaign-demo` the open row is the pitch of the LML component PIPE-02: a pitch of 0.25 to 4 in changes no reported value, and that LML path needs reading. In `pile-capacity` the pile wall thickness was found by the echo correction.
