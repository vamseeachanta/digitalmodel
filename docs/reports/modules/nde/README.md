# NDE module report

The [module report](index.html) reviews `src/digitalmodel/nde`, works one
synthetic pulse travel time by hand, sweeps the sampling interval to show the
sample-resolution error of `pulse_peak_time`, and lists the dataset keywords
of the acoustic-scattering loader. It records two fixed input defects
(integer overflow; booleans accepted) and two open findings. It computes no
inspection result or acceptance check.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_nde_module_report.py --output-dir docs/reports/modules/nde
```

The builder uses the standard library and the public package only; it does
not need the optional `the_well` package. It writes `index.html`,
`results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_nde_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
