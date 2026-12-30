# Structural analysis beam cases and sections module analysis

[index.html](index.html) inventories the elastic beam-case and section-property API of
`src/digitalmodel/structural/structural_analysis` (`beam_cases`, `beam_sections`),
works six synthetic beam cases and four sections against closed-form hand
calculations, records F1 (booleans refused) and F2 (detached plate refused).
The reviewed revision is the baseline for revision A. The manifest lists
current digests under `sources` and baseline digests under `reviewed_sources`.
Design-code checks are `NOT_EVALUATED`; the buckling report is in
`../structural_analysis_buckling/`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_structural_analysis_beams_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/structural_analysis_beams
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_structural_analysis_beams_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
