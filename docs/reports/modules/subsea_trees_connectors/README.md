# Subsea trees and connectors module analysis

Open [index.html](index.html) for the self-contained analysis. The example uses
synthetic inputs and normal public package imports. It establishes static
arithmetic only. Fatigue assessment, dynamic response, network coupling and
standards compliance remain NOT_EVALUATED.

From the repository root, run the builder and the independent hand checks
in the project Python environment.

```sh
PYTHONPATH=src python scripts/reports/build_subsea_trees_connectors_module_report.py
PYTHONPATH=src python -m pytest tests/reporting/test_subsea_trees_connectors_module_report.py
```

Use `--output-dir` to write a separate copy. The builder writes five files
in UTF-8 with LF endings. Inputs and unrounded
API outputs are retained in [results.json](results.json), revision history in
[changes.json](changes.json), and source/delivery digests in
[manifest.json](manifest.json). The manifest hashes every other delivered file.
Its own bytes are covered by the exact rebuild test.

Two independent rebuild directories are compared byte for byte with each other
and this delivery. Separate hand-integrated annulus, linear-strain and flow
balance oracles check numerical meaning. Negative controls reject consistently
regenerated wrong values and sign reversals. Rebuild equality alone establishes
freshness. Physical validation requires separate evidence.

All methods and assumptions are traced in the report. A changed package source
requires renewed source review and a revised source pin. Regeneration alone
does not qualify a changed engineering method.
