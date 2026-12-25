# Drilling riser module report: API RP 16Q tension chain

The [module report](index.html) reviews `stackup` and `assembly` in
`src/digitalmodel/drilling_riser`, works the minimum slip-ring tension, the minimum top tension
with one tensioner lost and the rig capacity check by hand, and sweeps the mud
weight. It records two fixed defects (a negative failure count read PASS; a
fractional failure count was truncated) and four open findings. The other
drilling_riser modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_drilling_riser_module_report.py --output-dir docs/reports/modules/drilling_riser
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_drilling_riser_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
