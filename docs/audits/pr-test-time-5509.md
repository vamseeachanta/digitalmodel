# PR test timing for #5509

Selection plus testing took **185.5 s before and 120.8 s after** on one machine.
The same 192 files took 177.4 s before and 112.9 s after to run.
All 7,041 original JUnit cases kept their outcomes. No tests moved to nightly
or to another group. The slow lists, timeouts and smoke set are unchanged.

## Comparison

| Measurement | Before | After |
| --- | ---: | ---: |
| Selection plus tests | 185.5 s | 120.8 s |
| Selection | 8.13 s | 7.89 s |
| PR test wall time | 177.4 s | 112.9 s |
| Regular group | 98.2 s | 68.4 s |
| Contracts | 19.5 s | 11.7 s |
| Serial workflows | 50.5 s | 24.7 s |
| CFD group | 9.1 s | 8.0 s |
| Warm collection | 13.51 s | 12.92 s |
| Import self time | 11.36 s | 10.94 s |
| Summed setup | 43.76 s | 25.17 s |
| Platform fixture | 27.33 s | 10.64 s |
| Platform workflow | 25.99 s | 9.48 s |
| Unit audit | 20.85 s | 10.51 s |
| Pass / skip / expected failure | 6,822 / 214 / 5 | 6,825 / 214 / 5 |
| Failures / errors | 0 / 0 | 0 / 0 |

Table 1. The group times are wall times rounded separately. The fixture,
workflow and audit times are individual pytest phases. Setup sums across workers. The collection
and import probes overlap and are measured separately from the timed run.

The baseline was `d28bf0239`. The last three main commits changed 35 paths.
Both test runs used the baseline selection. Repeating the selection on the
same commit pair returned identical files, groups and routing decisions.

```sh
python scripts/ci/fast_gate.py select --pr --base d4c2f491e --head d28bf0239 \
  --out "$TMPDIR/selection.json"
python scripts/ci/fast_gate.py run --enforce --workers 4 \
  --selection "$TMPDIR/selection.json" --junit "$TMPDIR/junit.xml" \
  --out "$TMPDIR/result.json"
```

The local runs used the existing Python 3.12.16 test environment, four
pytest-xdist workers where enabled and one BLAS thread per process.
The totals add the separately measured selection and test times.
They exclude environment provisioning and queueing.
Hosted runner time is not established. Each pytest command also received
`--durations=50`. A local timing hook summed the setup reports and timed
`pytest_collection`. For each group one fresh interpreter ran
`python -X importtime -m pytest --collect-only -s` with the same files and
markers. The import totals sum self times including pytest startup.
The first cold collection took 26.81 s. The paired probes used warm caches.

## What changed

- The platform fixture spent 88% of profiled time on mooring. The vertical
  root search repeatedly built full segment states. It now integrates rise
  in the original order using the validated segments and reuses scalar
  force solutions. Each call still builds its own result and profile.
- One publication check read the registry 28 times. Atlas lookups now reuse
  the parse but return independent copies. Gate cases share the implementation
  map lookup. Both caches use the file contents so edits invalidate them.
  Two provenance tests share the verified records for the checkout. The
  negative control changes only the registry digest. Summed JUnit times
  for the gate tests in `test_fast_gate.py` fell from 20.30 to 5.44 s,
  `test_refresh.py` from 10.02 to 2.37 s and the publication checks in
  `test_hf_republish_5444.py` from 13.32 to 0.71 s.
- The unit audit now walks each syntax tree once and retains only the names
  and locations needed to match calls to definitions. The standalone scan
  went from 21.86 to 10.58 s and peak memory from 1,070,364 to 52,752 KiB.
- One file took 15.91 s in the contract group. Scheduling independent
  contract tests individually took 12.2 s against 20.2 s by file in a
  separate trial. Both ran all 383 checks. Other module groups still
  distribute whole files and serial workflows stay serial.

## Additional branch check

The branch also selected the drilling-riser operability grid, outside the
fixed sample. In an isolated run the test spent 11.33 s loading the atlas
and 11.33 s loading configurations. It read each 2,706 times. Reusing the
real inputs within this test reduced those calls to one atlas load and two
configuration loads. The sweep fell from 26.07 to 3.14 s. The sorted JSON
for all 2,706 screening results matched byte for byte. All 138 cases in the
drilling-riser module and smoke set passed.

## Evidence

The comparison matched JUnit case names, outcomes and skip messages.
The fixed selection gained three passing checks for contract scheduling,
registry edits and unit resolution. The additional catenary regression runs
when its module is selected. The separate touched-module and smoke run
passed all 398 cases.

Sorted JSON matched byte for byte for the platform fixture including all
sensitivities, the example spread mooring including each line loss, and
18 atlas fingerprints. The comparison also covered all result fields and
profiles of the three-segment chain and polyester example at 31 profile
points per suspended segment. The 27 cases paired spans of 150, 650, 950,
1,100, 1,300, 1,480, 1,550, 1,650 and 1,750 m with rises of 100, 980 and
1,410 m, allowing slack. The unit audit returned the same four findings.

Separate coverage.py 7.3.2 runs used the same selection and the repository
branch settings for `src`. Instrumentation pushed the original fixture past
60 s, so only the coverage probes omitted the per-test timeout. Both timed
gates enforced it. The combined percentage counts executed statements and
branch exits divided by their total.

| Scope | Before | After |
| --- | ---: | ---: |
| Catenary solver | 86.01% | 87.55% |
| Atlas refresh | 88.14% | 88.48% |
| Both changed source modules | 87.06% | 88.00% |
| Statements in both modules | 304 / 337 | 322 / 354 |
| Branches in both modules | 113 / 142 | 118 / 146 |
| Statements across source | 69,133 / 306,396 | 69,151 / 306,413 |
| Branches across source | 17,195 / 114,732 | 17,200 / 114,736 |
| Combined across source | 20.499% | 20.504% |

Table 2. Coverage of the fixed PR sample across 2,921 measured files.
The other 1,277 source files reached by the sample retained their statement
and branch counts. Coverage excludes the audit and gate scripts outside `src`.

## Follow-up: record reader search

`git_pinned_domains` in `scripts/ci/detect_touched_domains.py` ran one
`git grep` over `tests/` for each of the 53 records at HEAD. The shard
detector calls it for up to three revisions per pull request, and
`tests/scripts/test_detect_touched_domains.py` calls it as well. It now runs
one `git grep` for all record folders and reads the matching test modules
with one `git cat-file --batch`. A module reads a folder when its bytes contain
the folder string, which is the match a per-folder `git grep -F` makes.

| Measurement | Before | After |
| --- | ---: | ---: |
| `git_pinned_domains("HEAD")` | 12.37 s | 1.36 s |
| `test_replay_pr_2481_changed_paths` | 12.23 s | 1.86 s |
| `test_real_manifest_pins_exist_and_select_contracts` | 15.40 s | 3.71 s |
| `test_detect_touched_domains.py`, one process | 39.55 s | 17.72 s |

Table 3. Single-run wall times on one machine. The routes returned for HEAD,
HEAD~20, HEAD~100 and `70d517225` matched the previous code exactly (871, 871,
870 and 639 paths). The contract test now reads its 3,798 test modules from
one `git archive` instead of one `git show` each. The file set matched, and
40 sampled modules matched `git show` byte for byte.
