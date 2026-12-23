# FOWT quasi-static module report

The [module report](index.html) covers `src/digitalmodel/marine_ops/fowt_quasi_static`:
rigid-body aggregation, submerged volume, the grounded catenary, the MoorPy three-chain
system under rated thrust (intact and with line 1 removed), the JONSWAP spectrum and the
narrow-band statistics, on the public VolturnUS-S basis. The panel (BEM) solution, natural
periods, RAOs and design-code checks are `NOT_EVALUATED` here; the case report
`docs/reports/fowt-volturnus-mooring-analysis.html` runs the panel solution.

Rebuild from the repository root with the `fowt` extra installed:

```sh
PYTHONPATH=src python docs/reports/modules/fowt_quasi_static/build_report.py
```

The [results](results.json) hold the inputs with their sources and the module outputs at
six significant figures. The [manifest](manifest.json) binds the delivery files, the module
source, the basis, the builder and the tests; it excludes itself. The
[change history](changes.json) matches the report revision table.

`tests/marine_ops/fowt_quasi_static/test_module_report.py` holds the hand calculations, the
published comparators, the rebuild and the manifest checks.
