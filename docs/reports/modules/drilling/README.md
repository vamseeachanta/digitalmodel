# Drilling module analysis

[index.html](index.html) compares bottom-up casing seats with the conventional top-down grid and checks static kick tolerance against [#3842](https://github.com/vamseeachanta/digitalmodel/issues/3842). The deeper section has no tolerance for the assumed design kick. A separate example checks the static MASP cases. Revision C covers `casing_seats` and `masp`. Ten modules remain under F3. Well-control approval is `NOT_EVALUATED`.

Screening result. Verify with a qualified engineer before use.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_drilling_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/drilling
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_drilling_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
