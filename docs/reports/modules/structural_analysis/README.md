# Wall-thickness code-check module analysis

The [module report](index.html) inventories the public wall-thickness check API
of `structural/analysis` and works one synthetic pipe through the DNV-ST-F101
and API RP 1111 strategies against independent hand arithmetic. Formulas and
factors are reported as implemented; standards conformance is `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
PYTHONPATH=src uv run --no-project --with pytest python scripts/reports/build_structural_analysis_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/structural_analysis
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five small delivery files are written to the
output directory. The builder needs the standard library and the existing
public package, without a solver.

The [results](results.json) keep unrounded inputs and public API outputs.
The [manifest](manifest.json) binds the other delivery files and the exact
source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

Run `tests/reporting/test_structural_analysis_module_report.py` with source
imports. Its independent hand calculation is separate from the API replay and
byte-rebuild checks, so coherently regenerated wrong values fail the oracle.
