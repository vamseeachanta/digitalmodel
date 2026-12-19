- reporting: `scripts/reporting/generate_calc_report.py` renders a YAML calculation as HTML or Markdown; it made the
  report pairs in `examples/reporting/`. Moved from workspace-hub with its schema and tests.
- reporting.result_precision: pass, fail or indeterminate from an unrounded value and its error bound, with the bound
  propagated through a linear combination.
- solver: `scripts/solver/dispatch-run.ps1` starts a long job on a Windows host through Task Scheduler, with a guide.
- citations: the version 1 contract for citations in calculation output is now in `docs/standards/calc-output-citation-v1.md`; the
  resolver error message points to it.
