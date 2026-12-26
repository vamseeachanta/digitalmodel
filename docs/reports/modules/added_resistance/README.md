# Added resistance module analysis

[index.html](index.html) inventories the screening core of
`src/digitalmodel/hydrodynamics/added_resistance` (STAWAVE-1 reflection with its
gates, the spectral mean, added shaft power and constant-power speed loss), works a
synthetic ship against hand calculations and records finding F1 (booleans
accepted as numbers, fixed in revision B) and open finding F2. The
Gerritsma-Beukelman radiated-energy route is outside this revision. Physical
validation is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_added_resistance_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/added_resistance
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_added_resistance_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
