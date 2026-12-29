# Mooring analysis module report

The [module report](index.html) covers the grounded catenary, its stiffness,
the scalar line-strength screen and the command line in
`src/digitalmodel/subsea/mooring_analysis`, with a synthetic worked example and
hand derivations. The DYNMOOR port and the export workflows are inventoried
only. Standards conformance remains `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
uv run python scripts/reports/build_mooring_analysis_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/mooring_analysis
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five delivery files are written to the output
directory.

The [results](results.json) hold unrounded inputs and public API outputs.
The [manifest](manifest.json) binds the other delivery files and the exact
source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

`tests/reporting/test_mooring_analysis_module_report.py` holds the independent
hand calculation, numerical cross-checks, rebuild and manifest checks.

## Continual improvement

Compare damaged-line equilibrium with measured vessel offsets after line loss.
