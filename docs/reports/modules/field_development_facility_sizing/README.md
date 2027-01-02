# field_development module report: water-injection pump power

The [module report](index.html) reviews
`src/digitalmodel/field_development/facility_sizing.py`: hydraulic power
delta_p x Q and shaft power hydraulic / efficiency for a caller-supplied
water-injection duty. It works a synthetic duty by hand and through the public
API (3000 kW hydraulic, 4000 kW shaft at efficiency 0.75). It fixes F1 (an
overflowing power returned inf kW) and F2 (a flow of -0.0 returned -0.0 kW),
and revision B fixes F3 (the docstring did not name the TypeError).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_facility_sizing_module_report.py --output-dir docs/reports/modules/field_development_facility_sizing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_facility_sizing_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.

Use a nonblank directory path. If any target exists, all five files must form
an intact earlier report. The builder checks the exact manifest bytes against
the four files and the source hashes recorded in the HTML before writing.
Keep review notes separately. To preserve edits, rebuild in a new directory.

## Continual improvement

Compare the synthetic duty with a documented pump curve when one is available.
