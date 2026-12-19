- CI (#5109): the pull request gate selects the test files that read a changed file by
  path, which no import shows: a changed file outside `src/` that at most five test files
  name (a demo loaded by path, a case table), and a changed path that a committed
  `manifest.json` pins (a report's source digests). The repository contract tests run
  with their tests marked slow, so the live test-selection audit runs on every pull
  request, and the capability report inventory joins the contract list. On the merges
  behind the 13 deterministic failures of 19 Dec 2026, each failing test is now selected.
