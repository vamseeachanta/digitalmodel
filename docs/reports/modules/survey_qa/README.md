# Survey QA (MBES patch test) module analysis

[index.html](index.html) inventories the public functions of `src/digitalmodel/subsea/survey_qa`,
checks the reciprocal-line roll fit and correction and the pitch, yaw and latency
inverses of `patch_test` against hand calculations on one synthetic example, and
records the F1 refusals and open findings F2 and F3. Real-survey calibration and IHO S-44 acceptance are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_survey_qa_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/survey_qa
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_survey_qa_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
