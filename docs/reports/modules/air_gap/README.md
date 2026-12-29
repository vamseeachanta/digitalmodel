# Fixed-platform air gap under subsidence: capability page

[index.html](index.html) is the capability page of the fixed-platform air-gap engine
(`src/digitalmodel/asset_integrity/air_gap.py`, issue #3443). It runs the public
functions on the synthetic case of the method document and on the invented example
platform and checks every value against hand calculations. API RP 2A-WSD conformance,
metocean criteria and the go/no-go between the remediation options are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_air_gap_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/air_gap
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_air_gap_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
