# Drilling module analysis

[index.html](index.html) inventories the static MASP screens of
`src/digitalmodel/well/drilling/masp.py` (pore pressure, shut-in and mudline
pressures, partial and full evacuation, the shoe-limited case and annular
volumes), works a synthetic vertical well against hand calculations and records
findings F1 and F2, fixed in revision B, and F3, open. The other modules of the package are outside this
revision. Well-control approval and code conformance are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_drilling_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/drilling
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_drilling_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
