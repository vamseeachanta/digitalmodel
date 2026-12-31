- reporting (#8157): a module-report pull request no longer edits `.gitignore`,
  `docs/README.md` or `docs/audits/capability-report-inventory.*`. One pattern set
  keeps every report's standard files; the inventory stores no discovery counts
  (schema 2), which the `Main after merge` workflow builds and publishes and a
  pull-request test checks against the tree. A report still adds its builder to
  `scripts/generated_html_ownership.py`, and an unselected test file to
  `scripts/ci/orphan_exceptions.toml`.
  The shared report kit's `check_delivery` no longer requires a `docs/README.md`
  row, so a kit report passes its own test without one.
