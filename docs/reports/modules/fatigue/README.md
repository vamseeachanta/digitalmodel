# Structural fatigue module analysis

[index.html](index.html) inventories the public S-N, rainflow, damage and spectral API of
`src/digitalmodel/structural/fatigue`, works one synthetic example against
independent hand calculations and records finding F1, fixed for issue #6738. All inputs are
synthetic; standard curve values and physical validation are `NOT_EVALUATED`.

The ninth revision updated damage accumulation. Revisions J through M cover
S-N stress range checks, numeric sequences and large integer coefficients.
Revision N covers slope and mean stress checks. Revision O checks spectral
bins and modal inputs and gives zero cyclic range for static spectra.
Revision Q covers rainflow gaps, masks, gates and range counts.
The worked example gives the same results.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_fatigue_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/fatigue
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_fatigue_module_report.py`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
