# Evaluating an open-source library against in-house code

Purpose: decide, function by function, whether the ecosystem calls an external
open-source library, keeps its own code, or retires its own code; then do it
the same way every time. First applied to MET Norway metocean-stats
([evaluation](../domains/metocean/metocean-stats-evaluation.md),
[adoption](../domains/metocean/metocean-stats-adoption.md)).

## 1. Inventory

- Search every ecosystem repo for the domain (function names, method names,
  imports of the library). List each public function with its path.
- Map the library's coverage by area: entry points, methods, defaults
  (thresholds, inclusive or strict limits, block definitions, return-period
  conversion).
- Result: a coverage map with one status per item: have and agrees, have and
  differs, have and wrong, lack.

## 2. Benchmark cases

- At least one public record the library itself ships or tests with, and one
  public record from a different source (for metocean: the NORA10 test file and
  an NDBC buoy).
- For each overlapping function: run both on the same input, report
  `(ours - theirs) / theirs`, and an independent comparator (closed form, a
  standard's worked example, or a brute-force replay) where one exists.
- Flag every difference over 5 %. Explain each as method choice, convention
  (for example `<` against `<=`), or defect, on one side or the other.
- Run the library in a throwaway environment first; do not add a dependency to
  find out whether it works.

## 3. Licence and maintenance

| Check | Pass |
| --- | --- |
| Licence | OSI permissive (MIT, BSD, Apache-2.0). Copyleft needs a maintainer decision. |
| Releases | A release in the last 12 months; versions on PyPI |
| Tests | A test suite and CI badge; tests cover the functions adopted |
| Issues | Maintainers respond; open-issue count is not growing unchecked |
| Dependencies | Weight and pins compatible with ours (numpy, pandas majors) |

Table 1. Licence and maintenance checks.

## 4. Decision rules

| Decision | When |
| --- | --- |
| Adopt (call theirs) | Theirs is correct on the benchmarks and ours is wrong, missing, or a duplicate that adds no value; licence and maintenance pass; the dependency fits the pin set or is optional. |
| Keep ours | Ours equals theirs and theirs would add heavy dependencies to a core path; or ours implements a named standard method theirs does not (state the standard); or ours covers a different contract (inputs, units, domain); or theirs has a defect on the case. Record the reason and keep a cross-check test that fails if the two diverge. |
| Retire ours | Ours is wrong or unused and theirs, or another kept function, already covers the use. Deprecate first; delete after one release with no caller. |

Table 2. Decision rules.

A decision is per function, not per library. "Adopt" never means "trust
blindly": the adapter guards known upstream defects.

## 5. Adapter pattern

- Keep the in-house function name and parameters; callers do not change.
- Validate inputs before the call, including every case where the library
  fails silently or late (record these from Step 2).
- Import the library inside the function; a missing optional extra raises
  `ImportError` naming the extra.
- Return plain Python types, not the library's objects.
- Pin the exact library version in an optional extra; the comment names the
  reason for the pin and what a later version would unlock.
- Keep the replaced body under a new name with a `DeprecationWarning` that
  says what was wrong and points to the adoption note.
- Tests: an independent comparator (not the library itself) where one exists;
  a direct-call equality test otherwise; input-guard tests; the missing-extra
  message.

## 6. Upstream contribution

- Every library defect found becomes an issue text: title, what is wrong, the
  code line, a minimal reproducer with printed output, the expected value with
  its derivation, and a suggested fix.
- Check the defect on the library's default branch before writing it up.
- Filing is a maintainer's step. After filing, offer the fix as a PR upstream and
  remove the local guard once a fixed version is pinned.

## 7. Outputs

1. Evaluation report: coverage, benchmark tables, differences over 5 %.
2. Adoption note: the decision table (function, decision, reason, action).
3. Adapters and tests; the pinned optional extra.
4. Issue texts for in-house and upstream defects.
5. Optionally an article built from 1 to 4.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-12-16 | Written from the metocean-stats adoption as the template for later libraries. |

Table 3. Revision history.
