# Offshore container module report

The [module report](index.html) reviews `src/digitalmodel/structural/offshore_container`,
works one synthetic offshore-lift case by hand and sweeps rating, pad-eye count
and sling angle. It records one fixed defect (single pad eye load) and six open
findings. It is a screening report, not a certification calculation.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_offshore_container_module_report.py --output-dir docs/reports/modules/offshore_container
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_offshore_container_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
