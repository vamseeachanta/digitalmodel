# Installation pamphlet splash-zone module report

The [module report](index.html) reviews the closed-form splash-zone core of
`src/digitalmodel/installation/installation_pamphlet`. It works one synthetic
structure by hand, sweeps Tp and submerged weight, and shows the combined
vessel and splash-zone limit. It records two fixed defects (linear case
returned 0 m; non-physical inputs accepted) and three open findings, one of
them the rest of the package, which is not covered here.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_installation_pamphlet_module_report.py --output-dir docs/reports/modules/installation_pamphlet
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_installation_pamphlet_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
