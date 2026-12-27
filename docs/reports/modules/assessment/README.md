# Asset integrity assessment module analysis

[index.html](index.html) inventories `fe_crack_growth` (exact Paris-law integration of a
supplied piecewise-linear ΔK(a) table, with threshold arrest),
`level1_screener` (Level 1 minimum measured thickness against the B31.8, B31.4
or ASME VIII Div 1 minimum) and `level2_engine` (general and local metal loss)
in `src/digitalmodel/asset_integrity/assessment`. Hand checks H1 to H12 include
the public synthetic example from PR #5453. Fourteen modules remain outside
this revision (F1). The Part 4 local minimum check, material data,
independent published-case qualification and code acceptance are
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_assessment_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/assessment
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_assessment_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
