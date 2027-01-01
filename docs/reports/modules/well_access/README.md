# Well access module analysis

[index.html](index.html) inventories the lifecycle core of
`src/digitalmodel/well_access` (age-banded intervention demand, resource-pool
loading and lifecycle uptime). The report compares a synthetic 10-well field
with hand calculations for dry-tree and subsea access. Revisions B to D fix
F1 to F4. Revision E names the revision D merge as the reviewed source.
Revisions F to H check `project_rig_days`, `compare_recovery`, `field_ooip` and
`recovery_table` (H5 to H7). The ninth revision checks `scenario_rig_days` (H8).
Revision J checks `wed_calibration` (H9) and fixes F6 and F7. Revision K checks
`router` on the shipped example (H10), fixes F8 and F9 and closes F5.
Revision L applies the after-merge review of #8669. Revision M updates H8
for the 870-well yearly inventory. Revision N names the revision M merge
as the reviewed source. Calibration against field history is
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_well_access_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/well_access
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_well_access_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
