# Well intervention module report

The [module report](index.html) reviews `src/digitalmodel/well/intervention`.
It works one synthetic harmonic decline with a persistent 20 % shortfall by
hand, through the candidate screen, gap uplift and undiscounted economics, plus
the coiled-tubing reference duration cited in the module; vendor prices are
not reproduced. It records one fixed
defect (a boolean or text net price) and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_intervention_module_report.py --output-dir docs/reports/modules/intervention
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_intervention_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
