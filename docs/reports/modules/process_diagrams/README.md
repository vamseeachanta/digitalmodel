# Process diagrams (P&ID) module report

[index.html](index.html) inventories the public tag, line-number, geometry, check and sheet API of
`src/digitalmodel/process_diagrams`, works one synthetic example against
hand derivations and records fixes F1, F2, F4 and F5, the refusal of non-text tags (#8459)
and open finding F3. All inputs
are synthetic; agreement of the letter tables and symbols with ISA-5.1-2009 is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_process_diagrams_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/process_diagrams
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_process_diagrams_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.

## Built at read time

Only this README and `history/*.json`, one revision row per file, are
committed here. Build `index.html`, `results.json`, `changes.json` and
`manifest.json` into this folder with
`PYTHONPATH=src python scripts/reports/build_module_reports.py --slug process_diagrams`;
Git ignores them. To record a revision, add one file `history/<date>-<topic>.json`
holding `date` and `change`, and `reviewed_source_revision` when the review
moves to another commit. Leave out `revision`: the build gives the next letter.
