# demo_06 Runbook — Sacrificial-Anode Cathodic Protection Screening

Operator runbook for the demo_06 parametric screening of offshore structures.
All engineering comes from `digitalmodel.cathodic_protection.marine_structure_cp`.
The demo is a presentation layer.

All commands run from the `digitalmodel` repository root.

## 1. Fresh sweep

Runs 144 cases: 3 structures × 4 climate regions × 3 design lives × 4 coating
profiles. It writes `output/demo_06_marine_structure_cp_report.html` and
`results/demo_06_marine_structure_cp_results.json`.

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_06_marine_structure_cp.py
```

The results metadata records `generated_utc`, the module's `standard` string
and the `screening_status_counts` rollup.

## 2. Rebuild the report from cache

Reloads the results JSON and rebuilds the charts and report. The sweep is not
re-run and the JSON is not rewritten. The report's provenance section states
the run mode and the cache's `generated_utc`.

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_06_marine_structure_cp.py --from-cache
```

## 3. Reading the verdict

`screening_status` is `SIZED` when the anode mass is above zero, the anode
count is at least one, and every exposure zone of the structure has a zone
detail and an anode-distribution entry that is a whole count of zero or more,
the counts totalling the anode count. A missing or null count, or a zone the
structure does not have, is `ERROR`; a real zero (the jacket splash zone) is not. Otherwise it is `ERROR`, with the
reasons in `screening_reasons`. The charts and summary show `SIZED` cases only;
any other case is a gap, named below each chart that would plot it. A
`--from-cache` run rebuilds the summary from the screened cached results at the
saved reference, and names the reference cases it leaves out. Design
lives are shown as given (15.75 stays 15.75). `SIZED` is a calculation-integrity check. The
backing module defines no engineering acceptance limit, so none is applied.
All numbers are screening estimates for review by a qualified CP engineer.

## 4. Citations

The DNV-RP-B401 edition in the report, the metadata `codes` list and the
assumptions is read from the results' `standard` field. No edition year is
hardcoded in the demo. The current-density references are also read from the
backing module for that edition: for May 2021, Table 8-1 (initial and final),
Table 8-2 (mean) and Sec. [3.3.8] (buried surfaces). `b401_references` refuses
a zone citation that is not one of these.

A `--from-cache` build echoes the axes and anode constants saved in the cache
metadata, not the script's. Any difference from the script is listed under
"Input check" with an input-mismatch warning.

## 5. Checks

```bash
PYTHONPATH=examples/demos/gtm:src .venv/bin/python -m pytest \
    examples/demos/gtm/tests/test_demo_06_smoke.py \
    examples/demos/gtm/tests/test_gtm_demos.py -q
```

## 6. Overclaim review

The committed report was searched, outside the plotly.js bundle, for wording
that presents screening numbers as a design: "CP design", "certified",
"production-ready", "approved for" and "fit for purpose". The subtitle and the
summary-table heading said "CP-design cases" and "CP Design at"; both now say
"CP screening". No other match remains. The nine-item assumptions ledger, the
qualified-CP-engineer statement and the "not a design acceptance" banner are
unchanged. `test_committed_report_makes_no_design_overclaim` in
`tests/test_demo_06_smoke.py` keeps these checks on the committed report.
