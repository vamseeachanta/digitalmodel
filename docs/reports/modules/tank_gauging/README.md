# Tank gauging module report

The [module report](index.html) reviews `src/digitalmodel/naval_architecture/tank_gauging`,
works one synthetic box tank by hand from sounding to volume, mass and
free-surface GM loss, sweeps tank breadth and lists the refused inputs. It
separates the level reference from the offset gauge at 0.5° trim and 1° list.
Numeric strings remain an open finding. It computes geometry and mass only, not a stability verdict.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_tank_gauging_module_report.py --output-dir docs/reports/modules/tank_gauging
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_tank_gauging_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
