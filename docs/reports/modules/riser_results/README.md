# Riser results exchange module analysis

[index.html](index.html) inventories the public API of `src/digitalmodel/riser_results`,
checks the strength and fatigue exchange documents built from a synthetic
snapshot against hand calculations and records fixes F1 and F2 and open
findings F3 and F4. All inputs are synthetic; native solver results and
physical validation are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_riser_results_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/riser_results
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_riser_results_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
