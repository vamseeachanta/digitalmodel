# Wind-assisted propulsion module analysis

[index.html](index.html) inventories the public API of `src/digitalmodel/wind_propulsion`,
checks the apparent-wind, height-correction, sail-force, rotor and heel functions of
`aero` against hand calculations on synthetic polars and records fixes F1 and F4
and open findings F2 and F3. `performance` (speed, route saving, Circ.896 available power)
is inventoried only. Real rig polars and physical validation are `NOT_EVALUATED`.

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
