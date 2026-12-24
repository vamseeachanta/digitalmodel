# Fatigue applications module analysis

[index.html](index.html) inventories the load-scaling, conversion, counting and damage API of
`src/digitalmodel/structural/fatigue_apps`, works one synthetic chain from
reference tensions to Miner damage against hand calculations and records
review finding F1 (corrected) and open findings F2 and F3. All inputs are
synthetic; physical validation is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_fatigue_apps_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/fatigue_apps
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_fatigue_apps_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
