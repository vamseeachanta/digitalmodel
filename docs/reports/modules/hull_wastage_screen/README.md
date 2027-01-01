# Hull wastage screen module report

The [module report](index.html) reviews the core of `src/digitalmodel/hull_wastage_screen`
(`screen.py`): the CSR BC&OT and IACS UR Z7 local thickness screens worked by
hand, the governing decision and a measured-thickness sweep. Revision B adds the
pitting-intensity screen (`pitting.py`) worked by hand on four 20-cell grids.
Revision C adds the unstiffened plate buckling path of `buckling.py` worked by
hand. Revision D adds the CSV reader (`tm_csv.py`) and fixes finding F6 (IDs
with surrounding whitespace). Revision E works the hull-girder global check
(`global_screen`) by hand on a three-member section. Revision F adds the
offline workflow (`workflow.py`). Revision G adds the stiffened-panel path of
`buckling.py` (column and tripping) worked by hand. Revision H fixes finding
F9 (a fully consumed section member). Revision `I` fixes finding F8 (the workflow
HTML revision row now comes from the configuration). Revision J documents the limits of the overwrite check.
The report records six open
findings and three fixed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_hull_wastage_screen_module_report.py --output-dir docs/reports/modules/hull_wastage_screen
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_hull_wastage_screen_module_report.py` checks the hand
calculations against `results.json`, a byte-identical rebuild and the manifest.
