# Wind-assisted propulsion module analysis

[index.html](index.html) inventories the public API of `src/digitalmodel/wind_propulsion`,
checks the apparent-wind, height-correction, sail-force, rotor and heel functions of
`aero` and `performance` (speed, route saving, Circ.896 available power) against hand
calculations on synthetic polars and a synthetic resistance curve, and records fixes
F1, F4, F5 and F6. F2 is settled at the source. F3 remains open. The Appendix 2
matrix gives 554.537 kW in either input order. For equal forces the assumed module order is
ascending wind speed, angle, probability and drive power. Real rig polars and physical validation are `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_wind_propulsion_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/wind_propulsion
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_wind_propulsion_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
