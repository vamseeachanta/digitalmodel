# Riser BOM module report

The [module report](index.html) reviews `src/digitalmodel/riser_bom`, works the
synthetic five-line roll-up by hand, sweeps riser length across whole-joint
steps and passes a solved lazy-wave length through the adapter. It records one
fixed defect (values outside the float range were costed, and huge exponents
stalled the joint ceiling) and two open findings. Every number is synthetic;
no price is shown.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_bom_module_report.py --output-dir docs/reports/modules/riser_bom
```

The builder uses the standard library, the public package and the synthetic
fixture in `examples/riser_bom/`. It writes `index.html`, `results.json`,
`changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_bom_module_report.py` checks the hand sums against
`results.json`, a byte-identical rebuild and the manifest.
