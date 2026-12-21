# HIPPS module analysis

[index.html](index.html) inventories the public API of
`src/digitalmodel/subsea/hipps`, checks every reported number against an
independent hand calculation (PFD and SIL band, closure envelope, liquid surge
and valve sizing) and records review findings F1 and F2, which are corrected,
and F3 to F6, which are open. All inputs are synthetic; API 17O, IEC 61508 and
IEC 61511 qualification is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_hipps_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/hipps
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. Figures are inline SVG inside `index.html`.
[results.json](results.json) holds computed values at 13 significant digits.
[manifest.json](manifest.json) binds the delivered files, the builder and every
source file by SHA-256; it excludes itself. [changes.json](changes.json)
matches the revision table.

Run `tests/reporting/test_hipps_module_report.py`. Its expected values are
hand calculations, not builder output, so a coherently regenerated wrong value
fails even when every digest matches. A change to a bound source file requires
a rebuild.
