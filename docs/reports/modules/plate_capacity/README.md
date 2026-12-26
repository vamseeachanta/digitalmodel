# Plate capacity module analysis

[index.html](index.html) inventories the closed-form core of
`src/digitalmodel/structural/plate_capacity` (square and rectangular elastic plate
buckling and the Perry-Robertson first-yield strut), works a synthetic steel plate
and strut against hand calculations, records finding F1 as fixed in revision B
and open finding F2. Revision C adds the small-deflection square-plate bending
coefficients of `elastic_bending` (H4, H5) and checks the simply supported ones
against a Navier double series. Revision D checks the clamped
ones against a Ritz-Galerkin solution and records open finding F3.
Revision E covers the `PlateBuckling_212` stress curves and strip loads
(H6, H7). The linear ordinate exceeds yield. The empirical constants
are assumed. Design capacity and clause conformance
are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_plate_capacity_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/plate_capacity
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_plate_capacity_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
