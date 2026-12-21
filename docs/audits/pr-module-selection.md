# Pull request test selection

The estimated median across 1,436 pull request heads falls from 305 s to
301 s. The 120 s target remains out of reach in this replay. The live
median after deployment is not established.

Even an instantaneous fast gate would leave 744 heads over 120 s.
Taking only the longest other workflow on each head gives a median
of (147 + 148) / 2 = 147.5 s. The historical window includes the
former domain matrix on pull requests. This floor applies to that
window alone.

## Where the time goes

GitHub Actions returned 7,262 pull request runs created from 7 December
04:54:20 to 21 December 04:54:20 UTC in 2026. Count successes, failures
and timeouts. Measure creation to update, using the latest attempt's start
for reruns. Keep the longest workflow per head SHA, including runner waits.
The PR fast gate finished last on 832 heads. Earlier runs include workflows
that no longer run on pull requests.

For the 100 latest completed fast gates with these outcomes, median test
time was 99.5 s. Median checkout took 26 s, Python and uv setup 20 s,
selection 10 s and the initial wait 7 s. These medians cannot be added.
The job already restores the main cache keyed by uv.lock and uses four
logical workers on the sampled runners. Another job would repeat setup
and queue separately.

## Replay on main

Use the changed paths printed by each selection step with the tree at
`4b244f982a`. Compare `fast_gate.py select --pr` before and after the
change on the same files. A precise match keeps the module's direct and
indirect readers, including folder audits. Missing matches and package
initializers retain the whole source unit. Dynamic imports can escape
static analysis. Main and the nightly full matrix still cover every domain.

In the latest 100 runs, 49 selections changed. The median fell from 69 to
47 files or test IDs. All 1,289 distinct files left out of one or more
selections belong to nightly shards. The replay retained changed tests,
smoke tests, contracts, explicit workflow cases and page checks.

## Calculation

To estimate the effect near the 14-day median, replay all 59 fast gates
that took 275 to 335 s. Hold every other run fixed. This 30 s window on
either side exceeds the largest modeled saving in the sample, 23.28 s.
The estimate gives no credit for faster collection, setup or shorter queues.

1. Use the file times from nightly JUnit in `scripts/ci/test_durations.json`.
   Sum times for serial groups and groups of up to eight files. For larger
   groups assign each file in selection order to the first available one
   of four workers. Use the last worker's finish time. Give no credit for
   files with unknown times. Hold contracts and explicit node groups fixed.
2. Subtract the difference in group times from the recorded workflow
   duration. For example, [run 50447120685](https://github.com/vamseeachanta/digitalmodel/actions/runs/50447120685)
   falls from 305 s to 290.41 s after subtracting 14.59 s.
3. Take the longest workflow again for each head and sort all heads.
   Ranks 718 and 719 change from 305 and 305 s to 299 and 303 s.
   The projected median is (299 + 303) / 2 = 301 s.

On the latest 100 heads alone the same calculation gives
(211.76 + 213) / 2 = 212.38 s, down from (213 + 217) / 2 = 215 s.
The two samples overlap. Neither isolates the effect of concurrent changes
to the runner queue or to other workflows.

## Local verification

For the two heads at the middle of the latest 100, run the ordinary
`test` group from each selection with Python 3.12 and four workers.
Compare JUnit case names and outcomes, including skips and expected
failures. These times include process startup. The runs shared the
machine with other work and do not supply the hosted estimates above.

| Source run | Files before → after | Wall time before → after | Matching retained cases |
| --- | ---: | ---: | ---: |
| [50628198156](https://github.com/vamseeachanta/digitalmodel/actions/runs/50628198156) | 227 → 160 | 87.26 → 60.65 s | 4,357 |
| [50627309331](https://github.com/vamseeachanta/digitalmodel/actions/runs/50627309331) | 155 → 101 | 82.11 → 97.02 s | 2,302 |

Table 1. Every retained case kept its outcome. The second run spent
more time in shard and reporting checks shared by both selections.
The cause of that variation is not established.
