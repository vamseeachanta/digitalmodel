# Umbilicals module analysis: cross-section build-up and pressure screen

[index.html](index.html) reviews the cross-section and pressure core of
`src/digitalmodel/subsea/umbilicals` (`umbilical_sizing`), works one synthetic
section and one pressure case by hand, sweeps water depth and sheath
thickness, and records fix F1 and open findings F2 to F5. `chemical_flow`
and `lay_analysis` are inventoried only. All inputs are synthetic; API 17E
conformance is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_umbilicals_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/umbilicals
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_umbilicals_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
