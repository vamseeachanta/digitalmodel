# Drilling module analysis

[index.html](index.html) — Casing seats, static kick tolerance, maximum anticipated surface pressure (MASP), annular hydraulics, pump output and bottoms-up, swab and surge, primary cementing

Rebuild from the repository root in the test environment. Save the input YAML at the path shown below.

```sh
python scripts/reusable/report_from_config.py examples/reporting/modules/drilling.yaml --output-dir docs/reports/modules/drilling
```

Use `--dry` to run the calculations and checks without writing files. Run `tests/reporting/test_drilling_module_report.py` for the independent hand checks. The manifest binds the input YAML, sources and delivered files.
