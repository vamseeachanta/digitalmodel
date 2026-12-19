# BEMRosetta module analysis

[index.html](index.html) reviews `digitalmodel.hydrodynamics.bemrosetta`: module
inventory, code-review findings, four worked examples from synthetic inputs and
their limits (issue #3315). Physical accuracy of parsed coefficients is not
established; no solver output or measured data is used.

## Rebuild

From the repository root, with the package dependencies installed:

```sh
PYTHONPATH=src python scripts/reports/build_bemrosetta_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/bemrosetta
```

Scratch must be outside the checkout; the synthetic GDF files are written there.
[results.json](results.json) holds every reported number at 12 significant digits.
[changes.json](changes.json) matches the revision history.
[manifest.json](manifest.json) records SHA-256 digests of the delivered files, the
builder and the module sources at build time. A change to the module that alters a
reported number makes `tests/reporting/test_bemrosetta_module_report.py` fail until
the report is rebuilt.
