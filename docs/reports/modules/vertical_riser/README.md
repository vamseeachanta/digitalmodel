# Vertical riser module report

The [module report](index.html) reviews `src/digitalmodel/subsea/vertical_riser`
and works the joint properties of a synthetic riser joint, a buoyancy joint and
two auxiliary lines by hand. It records two fixed defects (auxiliary-line bore
area, unknown Weight Method) and six open findings. The stack-up tensions and
the solver model builders are not evaluated.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_vertical_riser_module_report.py --output-dir docs/reports/modules/vertical_riser
```

The builder uses the standard library, pandas and the public package; no solver.
It writes `index.html`, `results.json`, `changes.json`, `README.md` and
`manifest.json`. `tests/reporting/test_vertical_riser_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the
manifest.
