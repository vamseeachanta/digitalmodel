# AQWA module analysis

[index.html](index.html) reviews the readers and damping utilities of
`digitalmodel.hydrodynamics.aqwa`: module inventory, code-review findings F1 to
F4 (F1 and F4 fixed), five worked examples from synthetic inputs and their limits
(issue #3314). Agreement of the readers with a licensed AQWA run is not
established; no solver output or measured data is used.

## Rebuild

From the repository root, with the package dependencies installed:

```sh
PYTHONPATH=src python scripts/reports/build_aqwa_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/aqwa
```

Scratch must be outside the checkout; the synthetic DAT file is written there.
[results.json](results.json) holds every reported number at 12 significant digits.
[changes.json](changes.json) matches the revision history.
[manifest.json](manifest.json) records SHA-256 digests of the delivered files, the
builder and the module sources at build time. A change to the module that alters a
reported number makes `tests/reporting/test_aqwa_module_report.py` fail until
the report is rebuilt.
