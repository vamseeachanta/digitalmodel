# Jacket and topside module analysis

[index.html](index.html) inventories the public API of
`src/digitalmodel/structural/jacket_topside`, works one synthetic tubular
member (API RP 2A-WSD Sec. 3.2 and 3.3) and one synthetic T/Y joint (Sec. 4.3,
Supplement 3) by hand against the public functions, and records the two open
findings F1 and F2 and the correction to F3. All inputs are synthetic; clause verification against the
licensed API RP 2A-WSD copy is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_jacket_topside_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/jacket_topside
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. Figures are inline SVG inside `index.html`.
[results.json](results.json) holds computed values at 13 significant digits.
[manifest.json](manifest.json) binds the delivered files, the builder and every
source file by SHA-256; it excludes itself. [changes.json](changes.json)
matches the revision table.

Run `tests/reporting/test_jacket_topside_module_report.py`. Its expected values
are hand calculations, not builder output, so a coherently regenerated wrong
value fails even when every digest matches. A change to a bound source file
requires a rebuild.
