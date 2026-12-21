# Pipe cross-section module report

The [module report](index.html) reviews `src/digitalmodel/structural/pipe_cross_section`,
works one synthetic coated pipe by hand, including steel section properties,
and sweeps wall thickness and concrete thickness. It records two fixed defects
(impossible geometry accepted; section properties missing) and four open
findings. It computes geometry and mass only, not code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_pipe_cross_section_module_report.py --output-dir docs/reports/modules/pipe_cross_section
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_pipe_cross_section_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
