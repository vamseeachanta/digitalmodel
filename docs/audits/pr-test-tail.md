# Selected PR tests on the slowest changes

The same 13 test files took **89.87 s before and 25.89 s after** on Python 3.12.15.
This is a local comparison. A new hosted p95 needs another sample after merge.

On the 1,846-file first group selected by #5445, four workers took **202.75 s
before and 169.72 s after**. This is a single paired run. The first group
alone still exceeds the two-minute target. The source import audit
took about 13 s in both runs.

| First group | Passed | Skipped | Expected failures | Failed |
| --- | ---: | ---: | ---: | ---: |
| Before | 53,080 | 585 | 90 | 5 |
| After | 53,066 | 585 | 90 | 5 |

Table 1. Outcomes for the same first group on four workers.

Both runs failed three forkserver cases in test_pack_gates.py because the
sandbox denied the socket bind. Both also timed out on two cases in
test_file_monitor.py. The restart case timed out both times, the observer
case only before and the startup case only after. These tests were unchanged.

The 13 focused files had 429 passes and 11 skips before the change.
Afterwards, 415 passed and 11 skipped on the PR path. The 21 cases marked
slow all passed in 31.57 s in a separate run. Comparing the combined JUnit
names, outcomes and skip reasons accounted for all 440 original cases and
seven new passes. No gate selection rule or timeout changed.

## Hosted runs

The [100 consecutive PR fast gate runs](pr-fast-runs.csv) from
[958](https://github.com/vamseeachanta/digitalmodel/actions/runs/50615196080) through
[1057](https://github.com/vamseeachanta/digitalmodel/actions/runs/50719656651)
on 20–21 December 2026 include 60 successes and 14 failures with a final gate time.
The median was 117.2 s and the nearest-rank p95 was 370.1 s (rank 71 of 74).
The 22 skipped jobs had no steps. Four cancellations had no final time.
The earlier 127 s median and 543 s p95 cover a different sample and the whole selected-test step.

The GitHub Actions job logs give elapsed time per group, without individual pytest timings.
For each run ID, the last `fast gate: pass` or `fast gate: fail` line gives total seconds.
The first two timestamped `fast gate:` messages bound the first group, including startup.
Blank cells mean the corresponding measurement was unavailable.

| Run | PR | Gate (s) | First group (s) | Files in group | Broadest source folder | Merged commit |
| --- | --- | ---: | ---: | ---: | --- | --- |
| 965 | #5445 | 490.9 | 402.5 | 1,825 | reporting | `fff78c3b3` |
| 984 | #5456 | 475.1 | 396.0 | 1,202 | hydrodynamics | `5751a9c1a` |
| 961 | #5442 | 418.7 | 342.9 | 1,232 | solvers/openfoam | `34395b3ad` |
| 958 | #5437 | 370.1 | 311.6 | 2,012 | common | `d5d09b207` |

Table 2. At or above p95, the first pytest group took 82–84% of gate time.
The broadest folder is the source unit with the most mapped tests before filtering.

## Paired replay

Both versions used checkout `70d517225` and the same changes from each merged
commit's first parent. Selection used the current mapping. For #5445 that produced
1,846 first-group files, compared with 1,825 on the original runner.
The historical jobs identify the expensive selections. Local pytest durations
identify which tests and fixtures are still expensive on this checkout.

| Test file | Before (s) | After (s) | Source of the reduction |
| --- | ---: | ---: | --- |
| test_wave_period_4954.py | 19.303 | 4.027 | Existing fast YAML reader for the committed models |
| test_licensed_import_boundary.py | 16.452 | 6.210 | One interpreter for the offline group, individual clean interpreters nightly |
| test_database_register.py | 11.745 | 1.870 | Reuse parsed YAML and Python literals by content |
| test_extract_property_inventory.py | 7.981 | 0.002 | Count properties in two small files, scan the full library nightly |
| test_rigid_jumper.py | 5.388 | 2.069 | Read stored tables, reconstruct exports and generate the deep case nightly |
| test_ci_triggers.py | 5.286 | 2.547 | Copy parsed workflows, checking edits and isolation |
| test_monopile_checks.py | 5.189 | 0.460 | Check the stored pile, repeat the sizing run nightly |
| test_platform_screen.py | 5.049 | 2.313 | Keep the live base case, run the sensitivity sweep nightly |
| test_spec_conversions.py | 4.347 | 2.244 | One output and report per conversion for read-only checks |
| test_cylinder_canary.py | 2.888 | 1.650 | Reuse immutable deck bytes with fresh bundles and ledgers |
| test_resource_basis.py | 2.371 | 0.368 | Check stored years and spread, rerun both wind cases nightly |
| test_spec_upgrader.py | 1.520 | 0.088 | Parse each read-only model once per module |
| test_cylinder_canary_boundaries.py | 0.090 | 0.042 | Shares the canary fixture |

Table 3. Summed JUnit case times in the serial comparison, including setup.
The same focused run contributed 12 files for #5437 (75.86 to 22.02 s),
11 for #5442 (59.41 to 15.81 s), 13 for #5445 (87.61 to 23.89 s) and
six for #5456 (32.04 to 11.04 s). These overlapping sums exclude collection.

The largest fixture costs came from the monopile `result` (4.66 s) and wind
`pair` (1.79 s), now exercised nightly. Platform `result` fell from 3.12 to
0.51 s and jumper `tables` from 1.02 to 0.01 s. The cached canary decks reduced
summed `protocol` setup from 1.30 to 0.13 s in test_cylinder_canary.py.
The 28 model reads used by the wave and upgrade checks matched the previous parser.

## Reproduction

Freeze the selection before applying the patch. Repeat the pytest commands
on the same checkout with and without the patch. Use a warm Python 3.12 test
environment with one BLAS thread per worker. The measurements also used a
local pytest hook to time fixture setup and collection in both runs. For the focused comparison,
use the files from Table 3 in path order and omit the worker flags. Run them
again with `-m slow` to exercise the deferred checks.

```sh
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
export LLM_WIKI_PATH="$PWD"
python scripts/ci/fast_gate.py select --pr --base fff78c3b3^ --head fff78c3b3 \
  --out "$TMPDIR/selection.json"
python -c 'import json,sys; print(*json.load(sys.stdin)["groups"][0]["tests"], sep="\n")' \
  < "$TMPDIR/selection.json" > "$TMPDIR/group.txt"
python -m pytest -q -p no:randomly -p no:sugar -m 'not slow' --timeout=60 \
  --durations=50 -n 4 --dist loadfile --junitxml="$TMPDIR/results.xml" \
  $(cat "$TMPDIR/group.txt")
```
