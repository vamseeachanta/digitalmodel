# Parallel speedup benchmark diagnostics

The parallel benchmark retains its existing performance gate and records the
observations needed to investigate intermittent failures. Timing sensitivity is
established by the failed attempt described in
[issue #2103](https://github.com/vamseeachanta/digitalmodel/issues/2103) and the
successful [unchanged retry](https://github.com/vamseeachanta/digitalmodel/issues/2103#issuecomment-5641302552).
The precise cause remains unestablished.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-10-19 | Add timing and CPU observations and independent result checks to support investigation. |
| 1 | 2026-10-25 | Link the issue and unchanged retry so the timing evidence and retained limit can be audited. |
| 2 | 2026-12-17 | Record the larger batch: 32 tasks of 200,000 terms each, with each path warmed by one untimed full batch just before it is timed. |

## Test contract

`tests/infrastructure/performance/test_benchmarks.py` continues to require the
sequential mean divided by the parallel mean to exceed the existing limit.
[Issue #2103](https://github.com/vamseeachanta/digitalmodel/issues/2103) (2026)
records that limit. Each sample now runs 32 tasks of 200,000 terms each.
The larger queue lets either worker take more tasks when the other is delayed.
Each path is warmed with one untimed full batch just before it is timed, and the
warm-up checks that both paths return the same results. The benchmark retains
two workers and all five timed samples per path.
Means use the sum of samples divided by their count, as defined in the
[Python statistics documentation, edition 3.11](https://docs.python.org/3.11/library/statistics.html#statistics.mean)
(retrieved 2026-10-19).

Each observation contains both raw elapsed-time sample lists, both means, their
ratio, worker count, logical CPU count, affinity CPU count and load averages.
The JSON observation appears on captured standard output and in a failing
assertion, so a failed test retains its timing evidence without an output file.
These are raw measurements, with precision retained for further analysis.

The CPU fields follow the [Python OS documentation, edition 3.11](https://docs.python.org/3.11/library/os.html)
(retrieved 2026-10-19). Logical count describes the system; affinity describes
where the calling process may execute. Neither establishes available CPU time.
Missing platform APIs or OS errors leave affinity and load unknown. CPU quota
is explicitly `NOT_EVALUATED`. Context is sampled after timing and is an
observation, not a time series or an attribution of the failure's cause.

An additional untimed test checks sequential and process-pool outputs against
independently expanded sums in its docstring. Distinct inputs also check result
ordering. Unused engineering imports are removed so unavailable optional modules
cannot skip these infrastructure tests.

## Deterministic coverage

The helper tests use synthetic elapsed times with hand-calculated means and
ratios. They also cover empty, nonpositive and nonfinite timings, invalid worker
counts, unavailable platform information and preservation of recorded samples.
The benchmark contract tests supply controlled timings while executing the
workload, checking success, failure and the original strict boundary. These
timings are test inputs, not measured performance or proposed limits.

## Controlled affinity and load, 21 December 2026

The same test failed on one allowed CPU and passed on two. Adding a CPU-bound
competitor on the second CPU brought the result close to the existing limit.
The [raw wall times](parallel-speedup-samples.json) record five samples per
path on Linux with Python 3.12.15 at revision `a52f0ca2f`.

| Allowed CPUs | Added competitors | Sequential mean (s) | Pool mean (s) | Speedup | Gate |
|---|---|---|---|---|---|
| 1 | 0 | 0.3669 | 0.3781 | 0.9704 | Fail |
| 2 | 0 | 0.3695 | 0.1900 | 1.9443 | Pass |
| 2 | 1 | 0.3659 | 0.2955 | 1.2381 | Pass |

Table 1. Speedup is the ratio of the unrounded means. The existing gate
requires a ratio strictly above 1.2.

To reproduce, select two CPUs allowed by the current affinity mask. Here the
first two were 0 and 1. Run each command from the checkout with the test
environment active. Expect the single-CPU run to fail the timing assertion.

```bash
test_id=tests/infrastructure/performance/test_benchmarks.py::TestConcurrencyBenchmarks::test_parallel_processing_speedup
taskset -c 0 python -m pytest -o addopts= -q -s "$test_id"
taskset -c 0,1 python -m pytest -o addopts= -q -s "$test_id"
```

For the third run, repeat the two-CPU command with one additional Python
process spinning on CPU 1 for the duration of the run. The competitor was
still running when pytest finished. Host background load was uncontrolled.
CPU quota and the cause of the original hosted failure remain unestablished.

## Proposed CI contract for review

Keep the deterministic result and ordering checks on every runner. Run the
unchanged timing assertion on a worker reserved for the benchmark with at
least two dedicated CPUs and a verified quota of at least two CPU equivalents
or no quota. Record the actual allocation, samples and contention alongside
each result. Treat unverifiable capacity as an infrastructure failure requiring
a new measurement on a qualified worker. Keep the first result for review.
This proposal leaves the current CI job and threshold in force.
