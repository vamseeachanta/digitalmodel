# Installation pamphlet module report: splash-zone limit

The [module report](index.html) reviews the splash-zone core of
`src/digitalmodel/installation/installation_pamphlet`: the closed-form
slack-sling Hs limit for lowering a structure through the wave zone and its
combination with the vessel heavy-lift envelope. It works one synthetic
structure by hand, sweeps period and submerged weight, records three fixed
defects (impossible inputs accepted, duplicate period keys, zero-area limit),
a docstring fix and three open findings. The package's other public functions are listed for
follow-up reports.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_installation_pamphlet_module_report.py --output-dir docs/reports/modules/installation_pamphlet
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_installation_pamphlet_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
