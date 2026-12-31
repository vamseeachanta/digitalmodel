# Subsea manifolds module report

The [module report](index.html) reviews `src/digitalmodel/subsea/manifolds`
and works one synthetic four-well gathering manifold by hand through flow
gathering, the commingling pressure balance, the mudmat, header and load-case
screens, the catalogue filter and chemical distribution. It records one fixed
defect (non-finite rates and capacity accepted by `aggregate_flow`) and four
open findings. No API 17P clause is implemented.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_manifolds_module_report.py --output-dir docs/reports/modules/manifolds
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_manifolds_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
