# Pump-down conveyance module report

The [module report](index.html) reviews `src/digitalmodel/well/completion/pump_down`,
the only sub-package of `well/completion`. It works one synthetic plug-and-perf
stage by hand (bypass geometry, lateral resistance, solved line speed, cable
tension and stretch), tabulates three rates against four lateral positions and
checks the nominal drift screen. It records five open findings and no change in
method. It is a steady screen, not a job qualification.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_pump_down_module_report.py --output-dir docs/reports/modules/pump_down
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_pump_down_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
