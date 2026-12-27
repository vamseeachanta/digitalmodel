# field_development module report: host type by water depth workability

The [module report](index.html) reviews
`src/digitalmodel/field_development/depth_workability.py`: whether a water
depth lies in a host type's optimal band, its hard band only (marginal) or
outside it, the depth gaps a host set leaves, and the screening CAPEX and
schedule per in-band row. It works synthetic cases for the dry-tree hosts by
hand and through the public API. No code change; three open findings are
recorded. The depth bands are screening defaults, not sourced.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_depth_workability_module_report.py --output-dir docs/reports/modules/field_development_depth_workability
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_depth_workability_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
