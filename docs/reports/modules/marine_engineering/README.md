# Marine engineering module analysis

[index.html](index.html) inventories the spread-mooring screen of
`src/digitalmodel/marine_ops/marine_engineering` (quasi-static offset and line
tensions, intact and one line lost), works a synthetic four-line chain spread
against an independent closed-form catenary, records F1 (fixed in revision B)
and open finding F2. Revision D adds `calm_buoy_fatigue`: a synthetic
constant-amplitude tension history worked by hand and the F3 to F5 refusals.
Revision L adds `environmental_loading` with two hand checks against the public
synthetic moored-vessel benchmark. H7 sums loads at different headings and
H8 checks the current reference area. Both supply wind areas explicitly.
The other sub-packages are outside this revision. Code conformance and dynamic
response are `NOT_EVALUATED`. The table and JSON each round the original
solver results once. Spread-mooring solver results are stored at 10
significant digits, so a rebuild is byte-identical across platforms; the
CALM results keep 13. Section 6 gives the tolerances for comparison with
the hand calculations.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_marine_engineering_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/marine_engineering
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_marine_engineering_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
