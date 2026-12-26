# Subsea cross-sections module report

The [module report](index.html) reviews `src/digitalmodel/subsea/cross_sections`,
works one synthetic three-layer bonded section by hand (area, dry mass, axial
rigidity) and validates the five bundled fixtures. It records three fixed
schema defects (negative derived bore, mixed units, boolean values) and three
open findings. It computes geometry, mass and axial rigidity only.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_cross_sections_module_report.py --output-dir docs/reports/modules/cross_sections
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_cross_sections_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
