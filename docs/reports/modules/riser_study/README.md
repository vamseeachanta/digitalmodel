# Riser study export post-processing module report

The [module report](index.html) reviews `results_exchange` and
`riser_strength_runs` in `src/digitalmodel/subsea/riser_study`. It works a twelve-case synthetic export
batch by hand (governing U1 0.880, wall delta -25.000 %, excursion ratio 0.300,
SLWR/SCR touchdown delta -25.000 %) and records two fixed input defects (F1,
F2) and two open findings. The two reviewed modules post-process exports
without solving for riser response or establishing code acceptance.
The inventory also lists `plotting` and `riser_configuration_plot`.
The schematic uses internal static solvers at zero offset to draw the
profiles without a licensed solver run.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_study_module_report.py --output-dir docs/reports/modules/riser_study
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_study_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
Use a fresh directory or an intact copy of this report. The builder refuses
linked files, unrelated reports and locally edited artifacts.

## Continual improvement

Trace the remaining plotted quantities to their source exports and verify
the schematic against a reference geometry.
