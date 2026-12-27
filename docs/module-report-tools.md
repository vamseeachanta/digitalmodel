# Maintaining module reports

Run `python scripts/reusable/module_report_tools.py COMMAND INPUT` from the
repository root in the project test environment. Use a trusted checkout.
The tool executes existing Python builders in a temporary copy. This isolates
their files but does not sandbox Python. The tool neither fetches history nor
updates the checkout's refs. Use a current local `origin/main` for revision work.

Use `--dry` to review a unified diff before editing files. Review the input
and the resulting diff. No command approves a finding, waiver or value.
Builder edits require a module report with the standard five files, a
SHA-256 manifest and a builder accepting `--output-dir`. Existing scratch
arguments are supplied separately. Any change to the calculation file
stops the rebuild. Handle changed calculations under separate review.

## Append a revision

`append-revision revision.yml` supports builders with top-level `CHANGES`
and `SOURCES` lists. Supply the approved text verbatim, including each
finding identifier. This example illustrates the format only.

```yaml
module: thermal
date: 2026-12-27
change: "F1 evidence reference checked against the package README."
findings: [F1]
sources: [src/digitalmodel/thermal/README.md]
```

The next letter follows the merged history, including Z to AA. A divergent
local history stops the command. The rebuilt history must agree with the
visible table and embedded JSON.

## Generate regression tests

`revision-tests report_revisions.yaml` writes Python to stdout. Save it as
a new test module and run pytest on it. Each function must exist in a bound
reporting test and accept the full result mapping. Dotted paths can include
zero-based list indices. Only the negative test uses the replacement.

```yaml
module: floating_wind
revisions:
  - revision: U
    assertion: assert_revision_u
    path: natural.periods_s.pitch
    replacement: -1
    markers: ["[H28]", "<td>U</td>"]
```

## Draw a chart

`svg chart.yaml` prints inline SVG. Each series selects a list of result rows.
The axis fields select values within each row. Supply the units as recorded.
The tool does no unit conversion or extrapolation. Use `linear` or `log`.

```yaml
module: thermal
title: Rack air load
x: {limits: [0, 1], scale: linear, label: Liquid fraction, unit: "1"}
y: {limits: [0, 100], scale: linear, label: Air load, unit: kW}
series:
  - {path: liquid_sweep, x: liquid_fraction, y: rack_air_kw, label: Rack}
references:
  - {axis: y, value: 0, label: Zero load}
```

## Insert refusal tables

`refusal-tables refusal_tables.yaml` inserts each table before a unique
HTML anchor in a builder with a `page` f-string and `esc = html.escape`.
Use a fresh table id. The rows come from the named refusal mapping on
every rebuild. Captions and recorded messages are escaped.

```yaml
module: geotechnical
tables:
  - id: slope-evidence
    path: slope_profile.refusals
    findings: [F49, F50, F51]
    caption: Slope profile refusals
    before: '<h2 id="s6">'
```

## Verify HTML ownership

```sh
python scripts/reusable/module_report_tools.py ownership docs/reports/modules/thermal/manifest.json --dry
```

The same command takes `report.yaml` for a scanner candidate with explicit
evidence. The builder must assign `outputs` once, as a dictionary literal
naming `index.html`, `results.json`, `changes.json` and `README.md`. It may
only read that mapping afterwards. Any item assignment, `update`,
`setdefault`, `|=` or alias stops the command. A successful check with no diff preserves an existing entry.
The command runs the repository registry validator before writing.

```yaml
builder: scripts/reports/build_power_module_report.py
output_dir: docs/reports/modules/power
test: tests/reporting/test_power_module_report.py
```

## Rebind a reviewed commit

`rebind docs/reports/modules/ovality/manifest.json --dry` searches the
ancestors of `origin/main` newest first in topological order. The candidate
must contain all recorded package bytes together. Kit reports also check
bound package tests. A missing match stops the edit. A bound reporting test
may check the reviewed commit only through the kit's
`check_reviewed_revision`. A test that pins the old SHA or makes its own
reviewed-source statement stops the edit. The ovality report stops here:
its test expects the two F1 files to differ from the reviewed commit.

## Review a digest patch

`refresh-digests changed-files.json` always writes a patch to stdout.
Use a JSON list such as `["src/digitalmodel/thermal/natick.py"]`. Each entry
must be text naming an existing repository file with forward slashes.
Numbers, booleans, null and backslash paths stop the command. The tool
checks each affected report before emitting any patch. It accepts only
matching source hashes, register entries and their corresponding artifact
hashes. Paths and manifest keys use forward slashes on every platform. For a
report with a reviewed commit, each changed bound source must have the same
bytes at that commit. Otherwise use `rebind` or a separate review. A changed reviewed commit, calculation, history or prose requires
separate review. An empty patch means no updates were needed.
