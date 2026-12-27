# field_development module report: HP-MODU supply and the demand crossover

The [module report](index.html) reviews
`src/digitalmodel/field_development/hp_modu_supply.py`: intervention rig-days
from the high-pressure MODU fleet by pressure class, supply and demand at or
above each class, and the first year demand exceeds supply. It works a
synthetic three-class scenario by hand and through the public API. No code
change; three open findings are recorded. No fleet data is bundled.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_hp_modu_supply_module_report.py --output-dir docs/reports/modules/field_development_hp_modu_supply
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_hp_modu_supply_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
