# PR #9451 verification

All seven preparation tests passed with Git. The separate tank check in
#9194 rejects waves that reach either the bed or the tank top at revision
`b948ac7fea`. This PR leaves the tank code in #9194.

## Git integration

Run `python -m pytest -v tests/scripts/test_pr_prepare.py`. Each case creates
a repository with real commits and a local `origin/main` ref. The fixture
uses a synthetic fast gate to avoid recursion. Git and the legal scans run
as subprocesses.

With Git 2.43.0 and Python 3.12.16, the same test file gave these results
when only `scripts/reusable/pr_prepare.py` varied.

| Case | Main `322728970a` | Merged branch `490f5971ca` |
|---|---|---|
| Preview, build and repeat | Pass | Pass |
| Missing, unsafe or conflicting inputs | Pass | Pass |
| Numeric change declaration on the tip | Pass | Pass |
| Nested fragment alone | Failed, exit 0 | Pass, fragment required |
| Tracked edit during the gate | Failed, printed a pass | Pass, change detected before printing a pass |
| New commit during the gate | Failed, printed a pass | Pass, change detected before printing a pass |
| Unchanged checkout | Pass | Pass |

## Tank clearance in #9194

The [implementation at `b948ac7fea`](https://github.com/vamseeachanta/digitalmodel/blob/b948ac7feae178b58b336954ae17ad83f9992196/scripts/reusable/load_case_matrix.py#L332-L357)
requires `0 < trough and crest < top`. It evaluates the minimum of the
quadratic in the cosine of phase as well as the crest. The earlier
half-height check cannot distinguish the cases below.

Both [boundary tests](https://github.com/vamseeachanta/digitalmodel/blob/b948ac7feae178b58b336954ae17ad83f9992196/tests/scripts/test_load_case_matrix.py#L244-L283)
passed using the script, tests and tank fixture from that commit with this
branch's library. The water depth was 0.4 m and the period was 10 s.

- `test_openfoam_refuses_stokes_ii_overflow` rejected both waves. The 0.05 m
  wave isolates the top check. Half-height gives 0.4 + 0.025 = 0.425 m,
  but the computed crest is 0.568956 m above the bed, beyond the 0.55 m top.
  Its trough is 0.255501 m above the bed.
- `test_openfoam_trough_between_phase_endpoints` used a 1 m top, clear of
  both crests. Increasing wave height from 0.0832894 m to 0.0832895 m moved
  the minimum from 0.000000891 m above the bed to 0.000000068 m below it.
  The first case produced a deck and the second was refused.

These checks cover deck generation. No solver ran.

## Continual improvement

Pin cross-PR claims to the revision that introduced the behavior so
reviewers can distinguish it from earlier drafts.
