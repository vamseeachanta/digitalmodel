# Hull library module analysis

[index.html](index.html) inventories the public lookup, mesh-scaling, RAO-database and
motion-screening API of `src/digitalmodel/hydrodynamics/hull_library`, checks
them against hand calculations on synthetic inputs and records finding F2
(#6747, open) and findings F1 and F3 (#6746, #6748), fixed on main by #6847
and #6848. Diffraction results, mesh convergence and physical validation are
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_hull_library_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/hull_library
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_hull_library_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
