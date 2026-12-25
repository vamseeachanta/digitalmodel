# Geotechnical module report: alpha-method axial pile capacity in clay

The [module report](index.html) reviews `pile_capacity` in `src/digitalmodel/geotechnical`,
works a single-layer and a three-layer clay pile by hand and sweeps the ratio
Su/sigma_v'. It records two fixed defects (a negative diameter and a negative
layer thickness were accepted) and four open findings. The other geotechnical
modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_geotechnical_module_report.py --output-dir docs/reports/modules/geotechnical
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_geotechnical_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
