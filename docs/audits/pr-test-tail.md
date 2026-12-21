# Selected PR tests on the slowest changes

The 13 focused files took **1,722.22 s on main and 908.85 s on the branch**.
All 21 checks moved to the nightly suite passed separately in 110.11 s.
A repeatable speedup is **not established**. Disk contention varied during
the replay. On main, two isolated imports and three Git fixture cases hit
the 60 s limit. On the branch, the combined import check, offline test
collection and full-history Git fixture reached that limit. The two
import cases passed on retry. The Git fixture timed out again.

The four-worker replay took **2,364.73 s on main and 3,877.03 s on the branch**.
Both exceeded the 120 s target. The source import audit timed out in both.
Of the 50 distinct cases affected by timeouts, 19 timed out on both revisions,
six only on main and 25 only on the branch. A separate run of those 50 on
the final branch passed 15 and timed out on 35. The failures and setup
errors in Table 1 were all timeouts.

| Selection | pytest (s) | Passed | Skipped | Expected failures | Failed | Setup errors |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 13 files on main | 1,722.22 | 437 | 11 | 0 | 5 | 0 |
| 13 files on the branch | 908.85 | 425 | 11 | 0 | 3 | 0 |
| Nightly checks | 110.11 | 21 | 0 | 0 | 0 | 0 |
| 1,846 files on main | 2,364.73 | 53,079 | 593 | 90 | 25 | 0 |
| 1,846 files on the branch | 3,877.03 | 53,046 | 593 | 90 | 43 | 1 |

Table 1. Local Python 3.12.16 runs. The four-worker comparison uses
`194058488` and `9473e9b33`. The final 13-file comparison uses `24d653026`
and `0c0403068`, including the later workflow and pipe register changes.
The nightly checks ran at `b4a125498`, before the converter fixture fix.
Sharing the spec path across a module hid a missing file in the converter
suite. After limiting sharing to the read-only conversion tests, all 177
converter tests passed, including the required-file check.

The combined focused and nightly JUnit records account for all 453 cases
on main. Both comparisons moved the same 21 cases to nightly and added
seven checks. Skip reasons stayed the same.
The hosted p95 after this change is not established. It needs a new sample.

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

The file lists were frozen at `f07a8de6e`, before #5527 changed selection
and ordering. Each historical change uses its first parent as the base.
For #5445 this selected 1,846 files in the first group, compared with
1,825 on the hosted runner. The focused runs use path order.

| Test file | Main (s) | Branch (s) | What the PR checks |
| --- | ---: | ---: | --- |
| test_cylinder_canary.py | 596.251 | 272.292 | Reuse immutable deck bytes with fresh bundles and ledgers |
| test_ci_triggers.py | 288.046 | 166.017 | Copy parsed workflows, checking edits and isolation |
| test_licensed_import_boundary.py | 262.368 | 136.604 | One interpreter for the offline group, individual clean interpreters nightly |
| test_database_register.py | 157.631 | 52.607 | Reuse parsed YAML and Python literals by content |
| test_wave_period_4954.py | 42.236 | 8.286 | Existing fast YAML reader for the committed models |
| test_extract_property_inventory.py | 36.124 | 0.006 | Count properties in two small files, scan the full library nightly |
| test_rigid_jumper.py | 33.732 | 16.125 | Read stored tables, reconstruct exports and generate the deep case nightly |
| test_platform_screen.py | 25.998 | 8.242 | Keep the live base case, run the sensitivity sweep nightly |
| test_monopile_checks.py | 21.403 | 2.475 | Check the stored pile, repeat the sizing run nightly |
| test_spec_conversions.py | 12.739 | 6.822 | One output and report per conversion for read-only checks |
| test_resource_basis.py | 8.686 | 2.608 | Check stored years and spread, rerun both wind cases nightly |
| test_cylinder_canary_boundaries.py | 4.728 | 3.477 | Shares the canary fixture |
| test_spec_upgrader.py | 4.365 | 0.255 | Parse each read-only model once per module |

Table 3. Summed JUnit case durations include setup, teardown and time spent
in cases that timed out. Collection added 198.38 s on main and 228.06 s
on the branch and is excluded from these sums.

| Historical change | Focused files in first group | Main (s) | Branch (s) |
| --- | ---: | ---: | ---: |
| #5437 | 12 | 1,336.68 | 623.21 |
| #5442 | 11 | 1,074.31 | 486.60 |
| #5445 | 13 | 1,494.31 | 675.82 |
| #5456 | 6 | 919.43 | 425.70 |

Table 4. Overlapping subsets of the serial run. The four rows cannot be added.

Platform `result` setup took 11.52 s on main and 1.98 s on the branch.
Jumper `tables` setup took 3.77 s on main and 0.03 s on the branch.
In test_cylinder_canary.py, `protocol` setup took 14.32 s on main and 6.05 s on the branch.
The monopile `result` and wind `pair` took 17.76 s and 7.04 s respectively
on main. The nightly checks now run these fixtures.
The wave and upgrade checks gave identical results with both YAML readers
for all 28 model reads.

## Reproduction

Generate the saved lists at `f07a8de6e`. For the other rows of Table 4,
substitute the merged commit from Table 2. Keep the list unchanged across
each pair. Use an existing Python 3.12 test environment with the project
CLI entry points available. The local runs used a temporary launcher
for the `mooring-analysis` entry point declared in `pyproject.toml`.
Write a separate JUnit file for each run.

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

For the focused run, supply the 13 files in Table 3 in path order and omit
`-n 4 --dist loadfile`. Change the marker to `-m slow` for the nightly run.
A local pytest hook timed fixture setup and collection on both revisions.
The direct pytest replay uses the slow marker alone. The final PR gate
also applies the nightly budget to individual cases.
