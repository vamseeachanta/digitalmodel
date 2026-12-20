- tests: the full suite (`make full-check FULL_ARGS=--all`, 4 processes) runs in less time with the
  same 93,432 tests and the same assertions (PRO-133, #5108). Repeated builds of the same
  column-and-pontoon mesh, OC4 and IEA 15 MW run packages and HEAD record routes are shared
  within their modules; the coverage-gate and provenance tests clone this repository once per
  module instead of once per test (368 MB and about 10 s per clone from a shallow checkout); the
  solver benchmarks freeze earlier objects before their per-iteration `gc.collect()`; the detached
  OpenFOAM budget test reaps its child so the poller's two 5 s grace waits end at once. Timings
  and the cause of each of the 50 slowest tests are in `docs/audits/slowest-tests-2026-12-20.md`.
