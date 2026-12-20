# River currents module analysis

[index.html](index.html) inventories the public API of
`src/digitalmodel/hydrodynamics/river_currents`, checks every reported number
against an independent hand calculation and records review findings F1 to F3,
which are corrected. All inputs are synthetic; physical validation is
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_river_currents_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/river_currents
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder and every source file by SHA-256; it excludes itself.
[changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_river_currents_module_report.py`. Its expected values
are hand calculations, not builder output, so a coherently regenerated wrong
value fails even when every digest matches. A change to a bound source file
requires a rebuild.
