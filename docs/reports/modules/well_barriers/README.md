# Well barriers module report

The [module report](index.html) reviews the pressure-test and cement-bond
acceptance checks of `src/digitalmodel/well/barriers`, works one synthetic
pressure record and one synthetic bond log by hand, and sweeps hold duration,
allowed decline, bond-index threshold and minimum bonded length. Revision B
works the plug-placement intervals of two synthetic rules by hand. Revision C
works the permanent-barrier screen for four synthetic envelopes by hand.
Revision D works the barrier-envelope count of six synthetic well states by
hand. Revision E works the leak-path ranking of one synthetic well graph by
hand. It records no defect needing a code change and seven open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_well_barriers_module_report.py --output-dir docs/reports/modules/well_barriers
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_well_barriers_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

A rebuild checks the four existing files and the exact manifest bytes before
writing. For an incomplete or edited report, choose a fresh output directory.

## Continual improvement

Compare synchronized and independent proof-test intervals for series events.
