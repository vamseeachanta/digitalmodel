# Geotechnical module report: pile capacity and resistance components

The [module report](index.html) reviews `pile_capacity`, `piles` and
`pile_resistance` in `src/digitalmodel/geotechnical`. It works a single-layer and a three-layer
clay pile, a clay over sand profile and the rigid-pile resistance components
by hand, and sweeps Su/sigma_v' in clay and sigma_v' in dense sand. It records
six fixed defects (a negative diameter and a negative layer thickness were
accepted; `tip_resistance` accepted a negative diameter or bearing and a NaN
shaft friction; `pile_resistance` raised OverflowError for a huge integer and
AttributeError for plain tuples, and returned inf for overflowing inputs) and
nine open findings. The other geotechnical modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_geotechnical_module_report.py --output-dir docs/reports/modules/geotechnical
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_geotechnical_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
