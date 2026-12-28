# field_development module report: LNG train energy and mass balance

The [module report](index.html) reviews
`src/digitalmodel/field_development/lng_train_energy.py`: refrigeration shaft
power, driver fuel, storage cover and cargoes a year of an LNG train from cited
inputs. It works the synthetic docstring case and the repository's cited
two-train input set by hand and through the public API (175 MW per train,
350 MW plant, 126.144 h of storage, 128.452 cargoes a year). It fixes F1 (an
overflowing result returned inf or nan) and F2 (a non-text source was accepted
as a citation).

Revision B fixes F3: `run_inputs` raised a bare KeyError for a missing input;
it now names every missing input in a ValueError before any work is done.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_lng_train_energy_module_report.py --output-dir docs/reports/modules/field_development_lng_train_energy
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_lng_train_energy_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
