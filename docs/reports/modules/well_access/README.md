# Well access module analysis

[index.html](index.html) inventories the lifecycle core of
`src/digitalmodel/well_access` (age-banded intervention demand, resource-pool
loading and lifecycle uptime), works a synthetic 10-well field for dry-tree and
subsea access against hand calculations and records findings F1 to F5 (F1
fixed in revision B, F2 and F3 fixed in C, F4 fixed in D, F5 closed in K;
revision E names the revision D merge on main as the reviewed source;
revision F checks `project_rig_days` of the demand projection, H5;
revision G checks `compare_recovery` of the recovery comparison, H6;
revision H checks `field_ooip` and `recovery_table`, H7;
the ninth revision checks `scenario_rig_days` on the shipped scenario YAML, H8;
revision J checks `wed_calibration` on the shipped snapshot, H9, and fixes F6
and F7; revision K checks `router` on the shipped example, H10, and fixes F8
and F9. Revision L applies the after-merge read of #8669. Revision M names
the revision L merge as the reviewed source and clarifies H8). Calibration
against field history is `NOT_EVALUATED`.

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
