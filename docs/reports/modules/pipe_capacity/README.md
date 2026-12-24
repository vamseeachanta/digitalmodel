# Pipe capacity module analysis

[index.html](index.html) inventories the public pressure-capacity API of
`src/digitalmodel/structural/pipe_capacity`, works a synthetic pipe through the
API RP 1111 and modified Barlow burst routes and the collapse-wall inverse
against hand calculations and records fix F1 and open findings F2 and F3.
All inputs are synthetic; standard conformance is `NOT_EVALUATED`.

The earlier geometry example, `build_worked_example.py` in this folder,
writes `worked_example.html` (section area and moments of a 4 m by 2 m
probe) to a caller-selected directory and is tested by
`tests/structural/pipe_capacity/test_worked_example.py`. From the repository root:

```sh
PYTHONPATH=src python docs/reports/modules/pipe_capacity/build_worked_example.py --output-dir <external-dir>
```

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_pipe_capacity_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/pipe_capacity
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_pipe_capacity_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
