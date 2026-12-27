# Asset integrity custom pipe-sizing module report

The [module report](index.html) reviews the core of `src/digitalmodel/asset_integrity/custom`,
the `PipeSizing` class. It works a synthetic single pipe, a pipe-in-pipe and a
coated legacy pipe by hand and sweeps wall thickness. Revision B checks the section dimensions, recalculates derived G and includes
strakes on buoyant sections. The buoyancy-factor stub remains open.
It computes section, mass and stiffness properties only, not code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_custom_module_report.py --output-dir docs/reports/modules/custom
```

The builder uses the standard library and the public class only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_custom_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
