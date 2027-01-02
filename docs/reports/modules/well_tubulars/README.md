# Well tubulars module analysis

The [module report](index.html) inventories the public API of `well/tubulars`
and works one synthetic production-casing case (5.5 in 23 lb/ft P110, 10,000 ft)
through the casing ratings and `check_production_casing` against independent
hand arithmetic. Revision F closes finding F1 by checking both triaxial load cases. Finding F2 (`IsotropicVmeEnvelope` selected one
root per half of its axial sweep) is closed in revision C. Formulas and constants are reported as implemented;
standards conformance is `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
uv run --no-project --python 3.12 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' python scripts/reports/build_well_tubulars_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/well_tubulars
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five small delivery files are written to the
output directory. The builder needs the standard library and the existing
public package, without a solver.

The [results](results.json) keep unrounded inputs and public API outputs.
The [manifest](manifest.json) binds the other delivery files and the exact
source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

Run `tests/reporting/test_well_tubulars_module_report.py`. Its independent
hand calculation is separate from the API replay and byte-rebuild checks, so
coherently regenerated wrong values fail the oracle.
