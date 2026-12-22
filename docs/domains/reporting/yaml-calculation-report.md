# Calculation report from a YAML file

`scripts/reporting/generate_calc_report.py` checks a calculation written as YAML and renders one HTML page or a
Markdown file. The examples group fields under `metadata`, `inputs` and `outputs`. The Python model expects
a top-level title, objective and design data.

If a draft includes `design_basis`, supply both `codes` and `design_life`. Six example drafts omit the design life.
The generator rejects those inputs. Check the design basis before regenerating them.

```bash
python3 scripts/reporting/generate_calc_report.py \
  examples/reporting/fatigue-scr-touchdown.yaml --output report.html
```

| Section | Required | Content |
| --- | --- | --- |
| `metadata` | yes | title, doc_id, revision, date, status (draft, reviewed, approved) |
| `inputs` | yes | name, symbol, value, unit; optional source |
| `methodology` | yes | description, standard, equations in LaTeX |
| `outputs` | yes | name, symbol, value, unit; optional limit and pass_fail |
| `assumptions`, `references` | yes | lists of text |
| `charts`, `data_tables`, `sensitivity`, `validation` and others | no | see the [schema](../../../config/reporting/calculation-report-schema.yaml) |

The generator displays supplied values. A report without `metadata.computed_by` says that its values
are typed inputs. The HTML page loads KaTeX and Chart.js from a public address, so equations and charts need a network
connection.

For a report built from Python objects, with a confidence level on each result and no external files, use
`digitalmodel.reporting.CalcReport`.

Run the tests in `tests/reporting/calc_report_yaml/`.

For standalone interval decisions that keep display rounding separate, see
[result precision](result-precision.md). Existing reports keep their recorded results.
