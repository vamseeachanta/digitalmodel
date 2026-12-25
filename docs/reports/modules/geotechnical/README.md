# Geotechnical module report: axial pile capacity in clay and sand

The [module report](index.html) reviews `pile_capacity` and `piles` in
`src/digitalmodel/geotechnical`. It works a single-layer and a three-layer clay pile and a clay
over sand profile by hand, and sweeps Su/sigma_v' in clay and sigma_v' in dense
sand. It records three fixed defects (a negative diameter and a negative layer
thickness were accepted, and `tip_resistance` accepted a negative diameter or
bearing and a NaN shaft friction) and seven open findings. The other
geotechnical modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_geotechnical_module_report.py --output-dir docs/reports/modules/geotechnical
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_geotechnical_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
