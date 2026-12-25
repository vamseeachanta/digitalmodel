# On-bottom stability module analysis: absolute static check

[index.html](index.html) reviews the absolute static check of
`src/digitalmodel/subsea/on_bottom_stability` (`dnv_rp_f109`), works one
synthetic concrete-coated pipe by hand, sweeps the concrete thickness and
records fix F1 and open findings F2 to F5. `simplified` is inventoried; the
`e305_*` modules are listed for follow-up. Every factor and coefficient is a
synthetic input; no DNV-RP-F109 table value is used.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_on_bottom_stability_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/on_bottom_stability
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_on_bottom_stability_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
