# River-currents module analysis

The [module report](index.html) inventories the public API of
`src/digitalmodel/hydrodynamics/river_currents` and checks velocity profiles,
bank and bend corrections, extreme fits and steady vessel loads against hand
calculations with synthetic inputs. Physical and operational qualification
remain `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
PYTHONPATH=src uv run --no-project --with numpy python scripts/reports/build_river_currents_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/river_currents
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required; only the five delivery files are written to the
output directory.

The [results](results.json) hold inputs and public API outputs at twelve
significant digits. The [manifest](manifest.json) binds the other deliverable
bytes and the exact source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

Run `tests/reporting/test_river_currents_module_report.py`. Its hand
calculation is independent of the API replay and byte-rebuild checks.
