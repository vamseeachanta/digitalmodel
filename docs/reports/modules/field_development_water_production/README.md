# field_development module report: conditional water and liquid rates

The [module report](index.html) reviews
`src/digitalmodel/field_development/water_production.py`: water and liquid
rates and water volumes from a scheduled oil profile and a watercut table
supplied by the caller. It works one synthetic well and watercut curve by hand
and through the public API (watercut 0.15, water 176.471 and liquid 1,176.471
bbl/day at 300 days; 386,294.361 bbl of water over 1 MMbbl of oil). No defect
was found and no code changed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_water_production_module_report.py --output-dir docs/reports/modules/field_development_water_production
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_water_production_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
