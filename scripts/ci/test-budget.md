# Pull request test budgets

The pull request gate defers individual tests that exceed 2 s for unit tests or 20 s for integration tests.
The nightly full sweep still runs them. The gate summary lists each deferred pytest ID, elapsed time and limit.

The scheduled sweep on main publishes `test-budget` from one JUnit report per shard.
The gate uses the latest completed scheduled run only if it passed.
Missing results leave the original selection in place.
Repository contracts, smoke tests and explicit reference cases retain their existing coverage.

## Refresh the local marker

Run from the repository root with reports from one complete sweep.

```sh
python3.12 scripts/ci/measure_test_budget.py --config scripts/ci/test_budget.toml reports/junit-*.xml
```

The command replaces `tests/.slow-tests.txt`. Faster tests return to the gate.
Use `--out` to write a separate file. Pass that file to `fast_gate.py run --budget-marker`.
The default local file holds a sample from the fast test set. Hosted runs use the nightly artifact.

JUnit records the pytest integration mark through the `test_budget_kind` property.
The script also recognizes integration directories and modules named `test_integration*.py` or `*_integration.py`.
For text logs from `pytest --durations=0 --durations-min=0 --color=no`, set additional integration patterns in the configuration.
The script adds setup, call and teardown times.

## Local replay

The same 56 files took 135.163 s before and 84.874 s after applying the marker.
The replay used `816b48759` to `cae258767` on `f07a8de6e` with the proposed gate, Python 3.12 and four workers.
The [timing procedure](README.md#pull-request-timing-on-the-same-changes) used all duration rows and a missing marker for the first run.
The second run used the marker generated from the first run's three JUnit files.
The times cover selection and test execution. They exclude hosted setup, queueing and artifact transfer.

| Stage | Before | After |
| --- | ---: | ---: |
| Selection | 9.559 s | 9.176 s |
| Test command | 125.604 s | 75.698 s |
| Ordinary tests | 83.6 s | 46.8 s |
| Contracts | 15.1 s | 14.0 s |
| Isolated workflows | 26.7 s | 14.6 s |

Table 1. The last three rows are groups within the test command.

The first gate passed 1,974 cases. The second passed 1,949.
Both skipped 202 cases and recorded two expected failures.
All 25 deferred cases passed in 45.253 s when run separately without the filter.
Combining the two sets reproduced every original ID and outcome.
