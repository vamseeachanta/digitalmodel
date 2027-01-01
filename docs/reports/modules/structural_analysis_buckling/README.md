# Structural analysis buckling and capacity module analysis

[index.html](index.html) inventories the stress, buckling and capacity API of
`src/digitalmodel/structural/structural_analysis` (the `structural/analysis`
wall-thickness report is in `../structural_analysis/`), works a synthetic S355
plate, column and member against hand calculations and records fixes F1 and F2
and the limits of F3 (#6739) and F4 (#6740), including the optional Annex B interaction. Clause conformance is `NOT_EVALUATED`.
The manifest records the reviewed baseline under `reviewed_sources`, the files used
for revision F under `sources` and their differences under `changed_since_review`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_structural_analysis_buckling_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/structural_analysis_buckling
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_structural_analysis_buckling_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
