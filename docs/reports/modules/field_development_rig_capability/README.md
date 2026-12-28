# field_development module report: onshore rig capability screen and scoring

The [module report](index.html) reviews
`src/digitalmodel/field_development/rig_capability.py`: the required rig
capability from a well programme, the hard-gate screen of candidate rigs and
the weighted fit score of the rigs that pass. It works two synthetic well
programmes with the four bundled rig classes by hand and through the public
API. Three input defects are fixed (F1 to F3); revision B fixes F4 (an
unknown rig class key is refused); revision C fixes F5 (the fit is taken
from unrounded scores) and F7 (the rank is its own field); F6 is open. The
rig-class values are marketing-grade and are not checked here.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_rig_capability_module_report.py --output-dir docs/reports/modules/field_development_rig_capability
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_rig_capability_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
