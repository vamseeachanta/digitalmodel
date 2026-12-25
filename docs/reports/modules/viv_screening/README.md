# VIV screening module report

The [module report](index.html) reviews `src/digitalmodel/viv_screening`, works a cross-flow
screen that fails (60 m pinned pipe, 0.22 m/s), a DNV-RP-F105 in-line screen
that passes (0.05 m/s) and the long-riser unit modal stress by hand, and sweeps
the current speed. It records two fixed defects and five open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_viv_screening_module_report.py --output-dir docs/reports/modules/viv_screening
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_viv_screening_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
