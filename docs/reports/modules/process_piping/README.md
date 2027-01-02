# Process piping module analysis

[index.html](index.html) inventories the hydraulics and pump-suction API of
`src/digitalmodel/process_piping`, works one synthetic example against
independent hand calculations and records fix F1. Revision B adds the
pressure wall thickness and hydrostatic test target; revision C adds
line sizing and fix F2; revision D adds the reverse-osmosis stage
screen and fixes F3 and F4; revision E adds the four-code B31
wall comparison and fixes F5 and F6; revision F adds flange
rating and bolting and fixes F7 to F9; revision G checks the
network solver against EPANET on the Net1 loops; revision H
completes the F1 guard; the following revision fixes F10 in the
network system curve; revision J fixes F11 in the pump-suction
and TDH overflow checks; revision L fixes F12 in the bolt-up
overflow checks; revision N fixes F13 in the line-sizing
overflow checks; revision P fixes F14 in the pressure-design
overflow checks; revision R adds the pipe flexibility
screen and records findings F15 to F17; revision S fixes
them in the leg-length checks; revision U clears a
network-solver contradiction in `NOT_EVALUATED`; revision V
re-exports the flexibility screen from the package. Revision W checks
NumPy scalar arithmetic and numerical limits. Revision X adds
`flexibility_screen.py` with a symmetric loop (H19). Revision Y adds
`line_pressure_drop` of `floater_screen.py` (H20). Revision Z adds
`ballast_time` (H21). Revision AA adds `fire_water_demand` (H22).
Revision AB withholds the H19 exemption without an edition-confirmed
factor. Revision AD uses fixed-anchor movement in H18 and rejects
anchor distances shorter than the longest leg minus the remaining pipe.
Revision AE corrects the H18 force units and leg-length grouping.
Revision AF records the floater input checks and the report test changes.
Rebuilding requires Git history for the reviewed revision. The manifest
compares `reviewed_sources` at that revision with `sources` in this build
and lists the differing files in `changed_since_review`.
All inputs are synthetic. Code values and physical validation are
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_process_piping_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/process_piping
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_process_piping_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.

## Built at read time

Only this README and `history/*.json`, one revision row per file, are
committed here. Build `index.html`, `results.json`, `changes.json` and
`manifest.json` into this folder with
`PYTHONPATH=src python scripts/reports/build_module_reports.py --slug process_piping`;
Git ignores them. To record a revision, add one file `history/<date>-<topic>.json`
holding `date` and `change`, and `reviewed_source_revision` when the review
moves to another commit. Leave out `revision`: the build gives the next letter.
