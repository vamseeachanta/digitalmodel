# Pipe ovality module analysis

[index.html](index.html) inventories the public API of `src/digitalmodel/structural/ovality`,
checks the workflow router, the harmonic radial profile and the capped roundness
allowance against hand calculations on one synthetic pipe and records fix F1 and
open findings F2 to F4. Code acceptance limits, collapse and physical validation are
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_ovality_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/ovality
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_ovality_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
