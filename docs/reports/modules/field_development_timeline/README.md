# field_development module report: schedule-benchmark timeline

The [module report](index.html) reviews
`src/digitalmodel/field_development/timeline.py`: phase durations between
concept, FEED, FID and first oil, with P10, P50 and P90 across projects and by
concept type. It works six synthetic project timelines by hand and through the
public API. No correctness defect was found; four open findings are recorded.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_timeline_module_report.py --output-dir docs/reports/modules/field_development_timeline
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_timeline_module_report.py` checks the
hand calculation against `results.json`, a byte-identical rebuild and the manifest.
