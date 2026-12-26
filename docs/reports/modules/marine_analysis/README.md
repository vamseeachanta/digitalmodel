# Marine analysis module analysis

[index.html](index.html) inventories the closed-form simplified catenary of
`src/digitalmodel/marine_ops/marine_analysis` (`catenary/simplified.py`), works a
synthetic line by hand through the angle route, the force route and the fairlead
forces, and records open findings F1 to F3. The RAO readers, the BVP and
lazy-wave solvers and the rest of the package are outside this revision. Code
conformance is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_marine_analysis_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/marine_analysis
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_marine_analysis_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
