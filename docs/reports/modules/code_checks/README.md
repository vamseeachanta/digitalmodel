# code_checks module report: storage-tank one-foot shell sizing

The [module report](index.html) reviews `src/digitalmodel/code_checks/storage_tanks`,
the core of `code_checks`. It sizes the shell courses of one synthetic 30 m tank
by the API 650 one-foot method by hand and through the public API, and sweeps
specific gravity and diameter. Revision B corrects the bottom-course floor
in the diameter sweep. Five open findings are recorded. Other code_checks
modules are outside the scope of this report.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_checks_module_report.py --output-dir docs/reports/modules/code_checks
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_checks_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
