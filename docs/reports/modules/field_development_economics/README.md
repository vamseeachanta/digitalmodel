# Field development economics

The [module report](index.html) reviews `economics.py` and `_money_year.py`.
It compares one and two producing years, checks capital recovery at shutdown
and reproduces the NumPy Financial 1.0.0 NPV and IRR examples.
Inputs are synthetic and assumed. Tax and actual escalation are NOT_EVALUATED.

Rebuild from the repository root with the project environment.

```sh
uv run --frozen python scripts/reports/build_field_development_economics_module_report.py
```

Run `tests/reporting/test_field_development_economics_module_report.py` to
check the [numbers](results.json), revision history, manifest and byte reproduction.
See the [module index](../README.md) for related reports.
