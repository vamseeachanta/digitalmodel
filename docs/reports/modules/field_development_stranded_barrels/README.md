# field_development module report: stranded and deferred barrels

The [module report](index.html) reviews
`src/digitalmodel/field_development/stranded_barrels.py`: stranded oil across a
set of fields as a low and high range, its gross value at a price range and its
share of a basin resource. It works two synthetic fields by hand and through
the public API (25 to 85 MMbbl stranded, 1.25 to 6.8 billion USD, 0.027778 to
0.2125 of a 400 to 900 MMboe resource). It fixes F1 (a stranded volume, value
or share that overflowed a float returned inf).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_stranded_barrels_module_report.py --output-dir docs/reports/modules/field_development_stranded_barrels
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_stranded_barrels_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
