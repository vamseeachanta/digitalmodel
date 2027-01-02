# Foam system sizing module report

[index.html](index.html) inventories the public API of `src/digitalmodel/foam_system`, works the
`sizing` core on a synthetic two-area deck against hand calculations and
works `pump_redundancy` on a synthetic four-system set and
`criteria_library` on a synthetic library. Revision L runs `workflow.router`
and checks the demand, run and terminal CSVs against H8 and H9. Four hoses
exceed the pump and proportioner flow ratings. F1 to F13 are recorded.
Revision M binds the report to main commit 7d4f22b0 (#8673).
All rates are synthetic (assumed) and
values from NFPA 11, the FSS Code or class rules are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_foam_system_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/foam_system
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_foam_system_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
