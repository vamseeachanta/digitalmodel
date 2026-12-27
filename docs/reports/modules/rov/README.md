# ROV intervention module report

The [module report](index.html) reviews `src/digitalmodel/subsea/rov` and works
one synthetic example by hand through every public function: the single
sea-state and scatter launch-and-recovery screens, the interface check, tool
selection and serial campaign planning, with an alpha sweep. It records three
fixed defects (infinite Hs limit accepted; NaN scatter weight accepted; tie
rule differed between the two screens) and three open findings. All limits and
ratings are caller inputs.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_rov_module_report.py --output-dir docs/reports/modules/rov
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_rov_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
