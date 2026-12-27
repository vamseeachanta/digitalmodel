# Riser fatigue module report

The [module report](index.html) reviews the touchdown-zone core of
`src/digitalmodel/riser_fatigue`, works a synthetic two-bin histogram by hand
on both DNV-RP-C203 S-N segments, and sweeps wall thickness and SCF. It
records the DFF and SCF limits, the typed input checks and the remaining
limits of the evidence.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_fatigue_module_report.py --output-dir docs/reports/modules/riser_fatigue
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_fatigue_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
