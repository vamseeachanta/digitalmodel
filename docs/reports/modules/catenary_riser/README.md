# Catenary riser module report: static catenary and effective weight

The [module report](index.html) reviews the static path of
`src/digitalmodel/subsea/catenary_riser` (`simple_catenary.py`,
`effective_weight.py`, `models.py`). It works the engineering-basis unit riser
by hand, compares the three catenary solution routes, sweeps the horizontal
tension and checks the buoyancy-module balance. Section 8 records the limits
on design verdicts and tension distributions. The report covers weight and static geometry only.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_catenary_riser_module_report.py --output-dir docs/reports/modules/catenary_riser
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_catenary_riser_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
