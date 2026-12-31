# Vessel database module report: mass properties

The [module report](index.html) reviews the diffraction mass-properties path of
`src/digitalmodel/marine_ops/vessel_db` (`gyradii.py`, `mass_properties.py`).
It works one synthetic monohull by hand, with cited radii, the LOA fallback and
a beam sweep. It records three fixed defects (LOA fallback mislabelled, KeyError
on a radius gap, non-finite dimensions accepted) and four open findings,
including the unestablished source of the default coefficients.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_vessel_db_module_report.py --output-dir docs/reports/modules/vessel_db
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_vessel_db_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
