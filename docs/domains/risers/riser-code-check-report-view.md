# Supplied-result riser code-check view

`render_code_check_view` renders one in-memory `code_check` result mapping from the code-check router for API RP 2RD or DNV-OS-F201 riser rows. The original `code_check` settings mapping is passed separately because the router overwrites it. Values remain observations: no utilisation or other engineering quantity is calculated.

```python
from digitalmodel.reporting import Provenance
from digitalmodel.riser_reporting import canonical_digest, render_code_check_view

row = {"arc_length": 25.0, "tension_kN": 1200.5, "bending_moment_kNm": 85.25,
       "pressure_diff_MPa": 0.5, "utilisation": 0.82, "pass": True}  # synthetic example only
results = {"code": "API_RP_2RD", "points": 1, "governing_utilisation": 0.82, "pass": True,
           "governing_result": dict(row), "results": [row], "results_csv": "results.csv"}
inputs = {"code": "API_RP_2RD", "inputs": {"arc_lengths": [25.0]}}
metadata = dict(method="Synthetic supplied-result method", assumptions=None, utilisation_limit=1.0,
                references=[dict(identifier="Synthetic reference", title="Synthetic code method",
                                 edition="test", locator="test clause", qualification="unverified")],
                workflow_version="synthetic-v1")
provenance = Provenance(code_edition="synthetic-v1", validated_path="screening")
for kind, identifier, payload in (("spec", "input-record", inputs),
                                 ("workflow_results", "result-record", results),
                                 ("metadata", "method-record", metadata)):
    provenance.add(kind, identifier, digest=canonical_digest(payload))
html = render_code_check_view(results, inputs, provenance=provenance, **metadata)
```

Digests follow the fatigue view recipe; the metadata object has five keys: `method`, `references`, `assumptions`, `workflow_version` and `utilisation_limit`. `validated_path` accepts `screening` or `unvalidated`.

The limit is tracked, not free: both producers in `src/digitalmodel/orcaflex/code_check_engine.py` set each row verdict from rounded utilisation `<= 1.0`, so any `utilisation_limit` other than 1.0 raises.
Rows must carry exactly the producer fields (API RP 2RD adds `pressure_diff_MPa`), finite real numbers and nonnegative utilisation.
Each row verdict must equal utilisation at or below the limit; overall `pass` must equal all row verdicts; `points` must be a non-boolean integer equal to the row count; `governing_result` and `governing_utilisation` must match the first maximum-utilisation row.
API RP 2SK mooring results and any other code raise. Every defect raises before any output is written.
`results_csv` stays complete in the digest-bound result; the page shows only its final path component, and the file is never opened.

Limits: the view is table only. The utilisation-versus-arc-length plot, sensitivities, revision history, router opt-in and riser stack-up shapes remain outstanding under #814. Engineering adequacy is not established by rendering.

Generated with Claude Code
