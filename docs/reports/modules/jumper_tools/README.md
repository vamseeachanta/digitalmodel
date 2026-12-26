# Subsea jumper tools module report

The [module report](index.html) reviews `src/digitalmodel/subsea/jumper_tools`
and works one synthetic coated jumper section by hand into a flexible
catenary, a catenary mesh, an inverted-U polyline mesh and tangent-arc bends.
It records one fixed defect (non-finite and mixed-dimension vertices accepted
by `bend_geometry`), one gap since closed and three open findings. It computes geometry, weight and
tension only, not stress or code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_jumper_tools_module_report.py --output-dir docs/reports/modules/jumper_tools
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_jumper_tools_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
