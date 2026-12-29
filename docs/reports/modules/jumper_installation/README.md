# Jumper installation module report

The [module report](index.html) reviews the load screen of
`src/digitalmodel/installation/jumper_installation` (`calculations.py`),
works one synthetic 20 m jumper by hand through the five installation phases,
and sweeps Hs and water depth. It records three corrections and five open findings. It is a closed-form screen, not
a dynamic lift analysis or a code acceptance.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_jumper_installation_module_report.py --output-dir docs/reports/modules/jumper_installation
```

The builder reads the offline public incident snapshot. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_jumper_installation_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare the lowering screen with measured wire tension during splash-zone crossings.
