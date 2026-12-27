# Marine analysis module analysis

[index.html](index.html) — Closed-form simplified catenary: angle route, force route and fairlead forces

Rebuild from the repository root in the test environment. Save the input YAML at the path shown below.

```sh
python scripts/reusable/report_from_config.py examples/reporting/modules/marine_analysis.yaml --output-dir docs/reports/modules/marine_analysis
```

Use `--dry` to run the calculations and checks without writing files. Run `tests/reporting/test_marine_analysis_module_report.py` for the independent hand checks. The manifest binds the input YAML, sources and delivered files.
