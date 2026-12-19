# Calculation report from a YAML file

`scripts/reporting/generate_calc_report.py` checks a calculation written as YAML and renders one HTML page or a
Markdown file. It rendered the YAML and HTML pairs in `examples/reporting/`.

```bash
uv run --no-project --with PyYAML python scripts/reporting/generate_calc_report.py \
  examples/reporting/fatigue-scr-touchdown.yaml --output /tmp/report.html
```

| Section | Required | Content |
| --- | --- | --- |
| `metadata` | yes | title, doc_id, revision, date, status (draft, reviewed, approved) |
| `inputs` | yes | name, symbol, value, unit; optional source |
| `methodology` | yes | description, standard, equations in LaTeX |
| `outputs` | yes | name, symbol, value, unit; optional limit and pass_fail |
| `assumptions`, `references` | yes | lists of text |
| `charts`, `data_tables`, `sensitivity`, `validation` and others | no | see the [schema](../../../config/reporting/calculation-report-schema.yaml) |

The generator prints values; it does not calculate them. A report without `metadata.computed_by` says that its values
are typed inputs. The HTML page loads KaTeX and Chart.js from a public address, so equations and charts need a network
connection.

For a report built from Python objects, with a confidence level on each result and no external files, use
`digitalmodel.reporting.CalcReport`.

Tests: `tests/reporting/calc_report_yaml/`.
